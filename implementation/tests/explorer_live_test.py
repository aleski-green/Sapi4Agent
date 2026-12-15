"""Run with python3.12 explorer_live_test.py AGENT SERVER under cabal exec. No model."""
import http.client
import json
import os
from pathlib import Path
import shutil
import socket
import subprocess
import sys
import tempfile
import time

impl = Path(__file__).resolve().parents[1]
agent, server = map(lambda x: str(Path(x).resolve()), sys.argv[1:])
html = impl / 'sapi4-explorer.html'


def port():
    with socket.socket() as sock:
        sock.bind(('127.0.0.1', 0))
        return sock.getsockname()[1]


def until(check):
    deadline = time.monotonic() + 60
    while time.monotonic() < deadline:
        for process in processes:
            assert process.poll() is None, process.args
        try:
            if check():
                return
        except ConnectionRefusedError:
            pass
        time.sleep(.1)
    raise AssertionError(check)


def request(route, status=200, text=None, origin=None, key='test', target=None):
    conn = http.client.HTTPConnection('127.0.0.1', target or web, timeout=12)
    headers = {'Content-Type': 'application/json', 'Idempotency-Key': key}
    if origin is not None:
        headers['Origin'] = origin
    try:
        conn.request('GET' if text is None else 'POST', route,
                     None if text is None else json.dumps({'text': text}), headers)
        response = conn.getresponse()
        data = response.read()
        assert response.status == status, (route, response.status, data[:200])
        return json.loads(data) if data else None
    finally:
        conn.close()


with tempfile.TemporaryDirectory() as tmp:
    root = Path(tmp)
    shutil.copy(impl / 'prompts.toml', root)
    harness = root / 'harnesses'
    harness.mkdir()
    (harness / 'harness.toml').write_text('use = "offline.toml"\n')
    mock = impl.parent / 'specs/modules/microservices/localhost/sapi4agent/fixtures/sapi4agent/harnesses/mock.toml'
    (harness / 'offline.toml').write_text(mock.read_text().replace('"lean"', json.dumps(sys.executable))
                                         .replace('"--run", "runner"', '"offline.py"'))
    (root / 'offline.py').write_text("""import sys,time
sys.stdin.read()
time.sleep(2)
print('{"event":"reply","text":"offline reply"}')
""")
    web, live = port(), port()
    origin = f'http://127.0.0.1:{web}'
    processes = []
    try:
        processes.append(subprocess.Popen([agent, 'serve', tmp, str(live)]))
        until(lambda: (root / '.pulse.json').exists())
        assert (root / 'brain.hs').read_bytes() == (impl / 'brain.hs').read_bytes()
        print('PASS fresh agent uses tracked brain', flush=True)
        processes.append(subprocess.Popen([server, tmp, str(html), str(web), '8388608', '100', str(live)]))
        slots = lambda: request('/v1/slots')['slots']
        until(lambda: len(slots()) == 5)
        assert [s['id'] for s in slots()] == [1, 2, 3, 4, 5]
        assert [s['reservation'] for s in slots()] == ['fast', 'shared', 'shared', 'shared', 'rsi']
        assert all(s['agency'] is None for s in slots())
        calls = '/v1/calls'
        request(calls, 403, 'ping')
        request(calls, 403, 'ping', 'http://example.com')
        request(calls, 400, ' ', origin)
        request(calls, 413, 'x' * 65537, origin)
        assert not (root / 'state.json').exists()
        assert request(calls, 202, 'ping', origin)['call_id'] == 'test'
        until(lambda: request(calls + '/test', target=live)['result'] == 'pong')
        request(calls, 202, 'ping', origin)
        request(calls, 409, 'different', origin)
        assert len(request('/snapshot')['files']['state.json']['value']['calls']) == 1
        print('PASS origin, limits, ping/pong and idempotency', flush=True)
        request(calls, 202, 'hello', origin, 'offline')
        until(lambda: any(s['agency'] == 'fast' for s in slots()))
        until(lambda: all(s['agency'] is None for s in slots()))
        print('PASS five live slots, busy and released', flush=True)
        processes[0].terminate()
        processes.pop(0).wait(timeout=10)
        request('/v1/slots', 503)
        request(calls, 503, 'ping', origin, 'down')
        brain = root / 'brain.hs'
        changed = brain.read_bytes() + b'\n-- maintained by this agent\n'
        brain.write_bytes(changed)
        previous = json.loads((root / '.pulse.json').read_text())['run']
        processes.append(subprocess.Popen([agent, 'serve', tmp, str(live)]))
        until(lambda: json.loads((root / '.pulse.json').read_text())['run'] != previous)
        assert brain.read_bytes() == changed
        assert len(slots()) == 5
        print('PASS offline handling and preserved brain on restart')
    finally:
        for p in processes:
            p.terminate()
            p.wait(timeout=10)
