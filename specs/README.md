# Sapi4Agent verification

## Agent explorer specifications

The reader specification lives in `modules/microservices/localhost/agentServer/`:
`agentServer.spec.lean`, `agentServer.contract.lean`, `agentServer.test.lean`,
`agentServer._.hs`, and `fixtures/agentServer/{user,falls,edge}.toml`.
The existing `sapi4agent` specification owns mutation logging and the persisted
`diffs.jsonl` record schema, under its `MutationLog` namespace. This namespace is
part of the existing service specification, not a separate module or executable.
The reader imports that schema; the producer does not depend on the reader.

The reader serves current allowlisted JSON files, committed mutation history,
brain source and brain Git revisions/diffs to the existing explorer. It binds
localhost and never repairs journals or writes agent files directly.
With five arguments it is read-only. Append the agent HTTP port to enable
live slots and same-origin message submission via curl on loopback. For example,
run `agentServer ROOT implementation/sapi4-explorer.html 49672 8388608 100 49674`
for an agent serving ROOT on port 49674. Build the agent with the tracked
`implementation/brain.hs` beside its source. Only new folders use this default.
Its snapshots are sampled per file and do not establish agent liveness or slot
occupancy. `diffs.jsonl` tracks physical per-file changes, including compensating
rollback writes; it does not claim multi-file atomicity or pre-install history.

Build the specifications from this directory:

```sh
lake build
lake env lean --run modules/microservices/localhost/sapi4agent/sapi4agent.test.lean --check
lake build agent-server-verify
```

After building `implementation/agentServer.hs`, run its Lean black-box fixture suite:

```sh
lake exe agent-server-verify /absolute/path/to/agentServer modules/microservices/localhost/agentServer/fixtures/agentServer 18763
```

The reader executable takes `ROOT HTML PORT MAX_BYTES PAGE_SIZE`. The fixture
runner supplies a disposable directory, HTML and limits; it requires Git and
POSIX `ln` for the symlink case. Its eight cases seed exact JSON/log bytes and
check HTTP pagination, preserved null/delete history, brain source/Git diffs,
pending-journal responses, invalid requests, corrupt logs and path/origin checks.
Seeded files are test inputs, not a simulated producer or proof of writer behavior.
The two added offline producer model checks cover record validity, presence,
no-ops and sequence identity. They do not test disk writes or crash recovery.

Validation of the specifications: fixture/lake TOML syntax, fixture action
references and patch whitespace were checked. Lean elaboration and execution
were not run because Lean/Lake is unavailable in the editing environment.
The mutation writer is now implemented inside `implementation/sapi4agent.hs`.
Its separate deterministic Haskell integration suite is documented in the root
README and exercises real files, recovery states and concurrent writers without
an LLM. The reader is implemented in `implementation/agentServer.hs` with the
existing explorer UI in `implementation/sapi4-explorer.html`. Its Python 3.11+
HTTP runner loads these same TOML fixtures without changing their expectations.
All eight fixture cases plus nine additional cases passed, including real
producer compatibility and unchanged file contents/mtime around each request.
Git timeout/output limits and browser navigation, polling, partial errors and
comparison were also checked. Lean elaboration/execution remains unverified;
the Python results are not reported as a Lean test run.

## Existing agent verification

Run from `specs/` with Lean 4, Lake, Git and GHC on PATH. Build the foreground service executable from [sapi4agent.hs](../implementation/sapi4agent.hs) first.

```powershell
lake build
$runner = 'modules/microservices/localhost/sapi4agent/sapi4agent.test.lean'
$service = (Resolve-Path 'C:/path/to/sapi4agent.exe').Path
lake env lean --run $runner --check
lake env lean --run $runner --transport-check 45392
lake env lean --run $runner --suite 45392 $service serve . 45392
lake env lean --run $runner --focused 45393 $service
lake env lean --run $runner --runtime-check 45395 $service
lake env lean --run $runner --snapshot-check 45396 $service
```

The default suite starts a real localhost service and invokes the deterministic Lean 4 [llmharness](modules/microservices/localhost/sapi4agent/sapi4agent.test.lean) selected by the [fixture harness](modules/microservices/localhost/sapi4agent/fixtures/sapi4agent/harnesses/mock.toml). It runs offline. Each scenario gets its own agent folder. Restarts reuse that folder.

| Check | What it exercises |
|---|---|
| `--check` | Seven HTTP fixture definitions, snapshot policy fixtures and 52 executable model checks |
| `--transport-check` | Two HTTP requests across a service restart |
| `--suite` | Learn a command, restart, reuse and correct it; teach and correct a form procedure; reopen and revise an app; reject bad input; stop and resume; retry a keyed request; enforce localhost access and ignore idle input |
| `--focused` | Resume ownership and queueing, followed by the review checks below |
| `--review-check` | Three rejected candidates, stale-base protection and restart, exact approved Git blob/path, unchanged worker prompt delivery, memory tags and timing |
| `--runtime-check` | Required brain initialization; pulse/hooks and restart; periodic evidence/cursor persistence; invalid judge retry and independent RSI request |
| `--snapshot-check` | Authoritative additions, revisions, deletions and complete clearing of ontology and anticipatory memory, including preferences and unfinished tasks; exact retention of included records; prepared/committed recovery; invalid output and failed-write rollback; serialized concurrent additions; append-only histories |

The runtime checks cover required brain initialization and restart behavior, pulse events and periodic review. These are service integration checks; the offline checks validate the Lean contracts.

The snapshot check loads the `[snapshot]` fixture in `edge.toml` and installs a controlled policy in the agent's `brain.hs`. All six mutable groups are supplied as arrays; an empty array clears a group. A Lean-managed Windows PowerShell process holds a `FileShare.Read` handle on the second store. The runner verifies writes are blocked before checking that a failed multi-store commit leaves both previous stores intact. Prepared and committed recovery journals exercise crash recovery and episode suffix handling. The check uses a real localhost service with deterministic Lean worker replies and no real LLM. `--snapshot-clear-check` and `--snapshot-invalid-check` run the corresponding focused subsets.


The learned-command scenario checks `/cobalt` before teaching, persisted meaning after restart, an unrelated command, a one-call exception, and a durable correction. It asserts preference revision/source, worker context and actual replies. The mock interprets the teaching input and uses only retrieved preferences when executing the command; this verifies persistence and context plumbing, not a real model's ability to learn. It does not grant admin privileges or introduce a command API.

For the brain check the mock judge receives a real patch. The verifier applies it to a clean copy, checks the resulting file, rejects one change, introduces a stale approval and then approves a new candidate. It checks HTTP ping before and after. A Haskell candidate is compiled and exercised by the service's executable contract verifier.

## External adapter run (explicit request only)

Run this section only on an explicit request, after the mock checks pass. With the real worker CLI installed and authenticated, select an installed [harness file](../implementation/harnesses/). The Lean runner forwards the worker stream and records its replies. Use a fresh port. The same seven scenarios use the external executable selected by that TOML file.

```powershell
$env:SAPI_TEST_CONNECT = (Resolve-Path ../implementation/harnesses/codex.toml).Path
try {
  lake env lean --run $runner --real-suite 45394 $service serve . 45394
} finally {
  Remove-Item Env:SAPI_TEST_CONNECT -ErrorAction SilentlyContinue
}
```

The test runner checks a recorded input, output, role and session for each expected worker turn. On the second listing it also checks the actual HTTP draft against the reply and verifies that the supplied packet includes the matching skill. A missing worker turn fails the check. `--focused` always selects the fixture harness so rejection and stale approval are repeatable.
