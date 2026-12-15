#!/usr/bin/env python3
"""Real localhost tests using the Lean suite's TOML fixtures. Python 3.11+; no LLM."""
import contextlib
import hashlib
import http.client
import json
import os
from pathlib import Path
import socket
import subprocess
import sys
import tempfile
import time
import tomllib

SERVER = Path(sys.argv[1]).resolve()
PRODUCER = Path(sys.argv[2]).resolve() if len(sys.argv) > 2 else None
FIXTURES = Path(__file__).resolve().parents[2] / "specs/modules/microservices/localhost/agentServer/fixtures/agentServer"


def tree(root):
    result = {}
    for path in root.rglob("*"):
        key = str(path.relative_to(root))
        if path.is_symlink():
            result[key] = ("link", os.readlink(path))
        elif path.is_file():
            result[key] = ("file", hashlib.sha256(path.read_bytes()).hexdigest(), path.stat().st_mtime_ns)
        else:
            result[key] = ("directory",)
    return result


class Server:
    def __init__(self, root, port, process):
        self.root, self.port, self.process = root, port, process

    def request(self, path, status=200, method="GET", host=None, origin=None, json_body=True):
        before = tree(self.root)
        conn = http.client.HTTPConnection("127.0.0.1", self.port, timeout=12)
        try:
            headers = {"Host": host or f"127.0.0.1:{self.port}"}
            if origin is not None:
                headers["Origin"] = origin
            conn.request(method, path, headers=headers)
            response = conn.getresponse()
            body = response.read()
            assert response.status == status, (path, response.status, status, body)
            assert response.getheader("Cache-Control") == "no-store"
        finally:
            conn.close()
        assert tree(self.root) == before, f"request mutated files: {path}"
        return json.loads(body) if json_body else body


@contextlib.contextmanager
def running(limit=1024, page=2, env=None):
    with tempfile.TemporaryDirectory(prefix="agentServer-test-") as directory:
        parent = Path(directory)
        root = parent / "agent"
        root.mkdir()
        html = parent / "explorer.html"
        html.write_text("<!doctype html><title>fixture</title>")
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            port = sock.getsockname()[1]
        process = subprocess.Popen([str(SERVER), str(root), str(html), str(port), str(limit), str(page)],
                                   stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, env=env)
        try:
            deadline = time.monotonic() + 8
            while time.monotonic() < deadline:
                if process.poll() is not None:
                    raise AssertionError(process.stderr.read().decode())
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=.1):
                        break
                except OSError:
                    time.sleep(.02)
            else:
                raise AssertionError("server did not start")
            yield Server(root, port, process)
        finally:
            process.terminate()
            try:
                process.wait(timeout=3)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()
            process.stderr.close()


def git(root, *args):
    return subprocess.check_output(["git", "-C", str(root), *args], stderr=subprocess.PIPE).decode().strip()


def fixture(case):
    with running() as server:
        root = server.root
        target = root.parent / "target"
        target.write_text("fixture target")
        first = last = ""
        saved = None
        for step in case["steps"]:
            action = step["action"]
            path = root / step.get("file", "")
            if action == "write":
                path.write_text(step["input"])
            elif action == "writeLarge":
                path.write_text("x" * step["count"])
            elif action == "http":
                route = step["path"].replace("{first}", first).replace("{last}", last)
                host = step.get("host")
                if host:
                    host += f":{server.port}"
                body = server.request(route, step.get("status", 200), step.get("method", "GET"), host, step.get("origin"))
                if step.get("contains"):
                    assert step["contains"] in json.dumps(body)
                if "expected" in step:
                    selected = body
                    for key in filter(None, step.get("select", "").split("/")):
                        selected = selected[int(key)] if isinstance(selected, list) else selected[key]
                    assert selected == json.loads(step["expected"]), (route, selected, step["expected"])
            elif action == "file":
                assert json.loads(path.read_text()) == json.loads(step["expected"])
            elif action == "missing":
                assert not path.exists()
            elif action == "lines":
                assert len((root / "diffs.jsonl").read_text().splitlines()) == step["count"]
            elif action == "saveLog":
                saved = (root / "diffs.jsonl").read_bytes()
            elif action == "sameLog":
                assert saved == (root / "diffs.jsonl").read_bytes()
            elif action == "remove":
                path.unlink()
            elif action == "symlink":
                path.symlink_to(target)
            elif action == "git":
                git(root, "init", "--quiet")
                for number, subject in [(1, "first"), (2, "second")]:
                    (root / "brain.hs").write_text(f"module Brain where\nanswer :: Int\nanswer = {number}\n")
                    git(root, "add", "brain.hs")
                    git(root, "-c", "user.name=Fixture", "-c", "user.email=fixture@localhost", "-c", "commit.gpgsign=false", "commit", "--quiet", "-m", subject)
                    last = git(root, "rev-parse", "HEAD")
                    if number == 1:
                        first = last
            else:
                raise AssertionError(f"unknown fixture action {action}")


def record(seq=1, present=False, before=None, op="add", after=True):
    patch = {"op": op, "path": ""}
    if op != "remove":
        patch["value"] = after
    return {"seq": seq, "tx": str(seq), "at": 0, "file": "state.json", "before": {"present": present, "value": before}, "patch": [patch]}


def requests_and_headers():
    with running() as server:
        assert b"fixture" in server.request("/", json_body=False)
        server.request("/snapshot", origin=f"http://127.0.0.1:{server.port}")
        server.request("/snapshot", host=f"localhost:{server.port}", origin=f"http://localhost:{server.port}")
        server.request("/snapshot", origin=f"http://localhost:{server.port}", status=403)
        for path in ["/diffs?after=", "/diffs?after", "/diffs?after=+1", "/diffs?after=0&after=1", "/diff?from=HEAD&to=HEAD", "/diff?from=x", "/diffs?after=%FF"]:
            server.request(path, status=400)
        server.request("/snapshot", method="PUT", status=405)
        server.request("/brain.hs", status=404)
        server.request("/.git/config", status=404)
        (server.root / "brain.hs").write_bytes(b"\xff")
        server.request("/brain", status=413)


def invalid_records():
    values = [record(seq=0), record(present=True, op="add"), record(present=True, op="replace", after=None),
              record(op="remove"), record(before=False)]
    extra = record()
    extra["patch"][0]["path"] = "/nested"
    values.append(extra)
    extra = record()
    extra["file"] = "../secret"
    values.append(extra)
    with running() as server:
        for value in values:
            (server.root / "diffs.jsonl").write_text(json.dumps(value) + "\n")
            server.request("/diffs", status=409)


def chunking_and_partial_tail():
    with running(limit=100000) as server:
        values = [record(after="x" * 70000), record(seq=2, present=True, before="x" * 70000, op="replace", after=False), record(seq=3)]
        (server.root / "diffs.jsonl").write_text("".join(json.dumps(value) + "\n" for value in values) + "{")
        page = server.request("/diffs")
        assert page["entries"] == values[:2] and page["next"] == 2 and page["hasMore"]
        assert server.request("/diffs?after=2")["entries"] == values[2:]
    with running(limit=64) as server:
        (server.root / "diffs.jsonl").write_text("x" * 5000)
        server.request("/diffs", status=409)


def empty_and_broken_git():
    with running() as server:
        git(server.root, "init", "--quiet")
        assert server.request("/revisions") == {"revisions": []}
        (server.root / ".git" / "HEAD").write_text("not a ref\n")
        server.request("/revisions", status=503)


def symlinks_and_indirection():
    for name, route in [("brain.hs", "/brain"), ("diffs.jsonl", "/diffs"), (".diffs.pending.json", "/snapshot"), (".git", "/revisions")]:
        with running() as server:
            (server.root / name).symlink_to(server.root.parent / "absent")
            server.request(route, status=403)
    with running() as server:
        (server.root / ".git").write_text("gitdir: ../elsewhere")
        server.request("/revisions", status=403)


def git_limits():
    with tempfile.TemporaryDirectory(prefix="agentServer-git-") as directory:
        fake = Path(directory) / "git"
        env = {**os.environ, "PATH": directory + os.pathsep + os.environ["PATH"]}
        for body, expected in [("import time; time.sleep(30)", 503), ("print('x' * 3000)", 413)]:
            fake.write_text(f"#!{sys.executable}\n{body}\n")
            fake.chmod(0o755)
            with running(env=env) as server:
                (server.root / ".git").mkdir()
                start = time.monotonic()
                server.request("/revisions", status=expected)
                assert time.monotonic() - start < 8


def pulse_observation():
    with running() as server:
        path = server.root / ".pulse.json"
        assert server.request("/pulse") is None
        for n in [1, 2]:
            tick = {"run": "fixture", "seq": n, "at": 1000*n, "eligible": n-1}
            path.write_text(json.dumps({**tick, "extra": "private"}))
            assert server.request("/pulse") == tick
        for invalid in [{}, {**tick, "run": ""}, {**tick, "seq": 0},
                        {**tick, "at": 0}, {**tick, "eligible": -1}, {**tick, "seq": 1.5}]:
            path.write_text(json.dumps(invalid))
            server.request("/pulse", status=503)
        path.write_text("x" * 1025)
        server.request("/pulse", status=413)
        path.unlink()
        path.symlink_to(server.root.parent / "explorer.html")
        server.request("/pulse", status=403)


def invalid_startup():
    for args in [[], ["/nonexistent", "index.html", "0", "1024", "2"], [".", "index.html", "8171", "0", "2"], [".", "index.html", "8171", "1024", "0"]]:
        result = subprocess.run([str(SERVER), *args], capture_output=True, timeout=3)
        assert result.returncode != 0


def actual_producer_compatibility():
    with running() as server:
        for value in ["first", "second", "second"]:
            subprocess.run([str(PRODUCER), "--write", str(server.root), value], check=True)
        records = [json.loads(line) for line in (server.root / "diffs.jsonl").read_text().splitlines()]
        assert len(records) == 2
        assert server.request("/diffs")["entries"] == records
        assert server.request("/snapshot")["files"]["state.json"] == {"status": "ok", "value": "second"}


def main():
    cases = []
    for file in ["user.toml", "falls.toml", "edge.toml"]:
        for name, case in tomllib.loads((FIXTURES / file).read_text())["cases"].items():
            cases.append(("fixture: " + name, lambda case=case: fixture(case)))
    cases += [(function.__name__, function) for function in [requests_and_headers, invalid_records, chunking_and_partial_tail, empty_and_broken_git, symlinks_and_indirection, git_limits, invalid_startup, pulse_observation]]
    if PRODUCER:
        cases.append(("actual_producer_compatibility", actual_producer_compatibility))
    failed = 0
    for name, action in cases:
        try:
            action()
            print("PASS", name, flush=True)
        except Exception as error:
            failed += 1
            print("FAIL", name, repr(error), flush=True)
    print(f"{len(cases)-failed}/{len(cases)} cases passed; every HTTP request checked for filesystem changes; no LLM calls")
    return bool(failed)


if __name__ == "__main__":
    sys.exit(main())
