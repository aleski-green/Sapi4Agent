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
```

The default suite starts a real localhost service and invokes the deterministic Lean 4 [llmharness](modules/microservices/localhost/sapi4agent/sapi4agent.llmharness.lean) selected by the [fixture adapter](modules/microservices/localhost/sapi4agent/fixtures/sapi4agent/connect.toml). It runs offline. Each scenario gets its own agent folder. Restarts reuse that folder.

| Check | What it exercises |
|---|---|
| `--check` | Six fixture definitions and eight offline assertions |
| `--transport-check` | Two HTTP requests across a service restart |
| `--suite` | Teach, restart and correct; reopen and revise an app; reject bad input; stop and resume; retry a keyed request; enforce localhost access and ignore idle input |
| `--focused` | Resume A after B gets the same worker, start a new session for a previously queued call, reject and approve exact brain patches, preserve a concurrent edit, reload memory tags and expectation timing |

For the brain check the mock judge receives a real patch. The verifier applies it to a clean copy, checks the resulting file, rejects one change, introduces a stale approval and then approves a new candidate. It checks HTTP ping before and after. A Haskell candidate is compiled and exercised by the service's executable contract verifier.

## External adapter run (explicit request only)

Run this section only on an explicit request, after the mock checks pass. With the real worker CLI installed and authenticated, select the installed [adapter](../implementation/connect.toml). The Lean runner forwards the worker stream and records its replies. Use a fresh port. The same six scenarios use the external executable selected by that TOML file.

```powershell
$env:SAPI_TEST_CONNECT = (Resolve-Path ../implementation/connect.toml).Path
try {
  lake env lean --run $runner --real-suite 45394 $service serve . 45394
} finally {
  Remove-Item Env:SAPI_TEST_CONNECT -ErrorAction SilentlyContinue
}
```

The test runner checks a recorded input, output, role and session for each expected worker turn. On the second listing it also checks the actual HTTP draft against the reply and verifies that the supplied packet includes the matching skill. A missing worker turn fails the check. `--focused` always selects the fixture harness so rejection and stale approval are repeatable.
