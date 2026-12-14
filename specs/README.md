# Sapi4Agent verification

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
