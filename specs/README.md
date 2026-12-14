# sapi4agent v0.2.0 · step 3

Open PowerShell in specs/ (the directory containing lakefile.toml). Install Lean through elan and have Git available. The first build downloads the pinned Lean toolchain and Lake dependencies. The bundle includes the approved step 1 and step 2 files and the shared TestEnv used by the module tests.

```powershell
lake build
$runner = 'modules/microservices/localhost/sapi4agent/sapi4agent.test.lean'
lake env lean --run $runner --check
lake env lean --run $runner --transport-check 45392
lake env lean --run $runner --codex-check
```

The first command builds the model and TestEnv. The check mode loads all six TOML cases and executes eight LSpec checks. The transport check sends real requests to the shared echo server across two process lifetimes. Choose another unused port if needed. The Codex check requires an authenticated codex executable on PATH. It starts five real sessions. The do profile fills a synthetic listing from a supplied preference. The other roles answer a short connectivity question.

## Running against sapi4agent

```powershell
# From specs/, after building the single-file executable and installing Python 3.11+.
$service = (Resolve-Path 'C:/path/to/sapi4agent.exe').Path
$env:SAPI_REAL_CODEX = (Get-Command codex.exe).Source
$env:SAPI_OBSERVER_PYTHON = (Get-Command python.exe).Source
$env:SAPI_OBSERVER_LOG = (New-Item -ItemType Directory (Join-Path $env:TEMP ("sapi-evidence-" + [guid]::NewGuid()))).FullName
& "$env:WINDIR/Microsoft.NET/Framework64/v4.0.30319/csc.exe" /nologo /out:observer/observer.exe observer/observer.cs
$env:SAPI_CODEX = (Resolve-Path observer/observer.exe).Path
lake env lean --run $runner --live 45392 $service serve . 45392
```

Extra arguments after the executable are forwarded. A launcher may also be an interpreter with an absolute script argument. The runner supplies a new temporary working directory per case, the same directory across restarts, and the environment variables SAPI_TEST_PORT, SAPI_TEST_CASE and SAPI_TEST_GENERATION. These are launcher inputs for verification. The product's HTTP and CLI interfaces are defined separately. Run the service in the foreground so the runner owns its lifetime. A process that detaches its server cannot be used for this restart test.

Configure the launcher to initialize the folder on its first start and bind to the loopback port provided. Preserve files on subsequent starts. Give the harness fresh session history after each restart so the second form can succeed only from persisted agent data. Use synthetic local forms. Drive every LLM turn with real codex exec --json and keep CLI rollout persistence enabled. Fixture inputs can keep a real call waiting for missing information. Canned worker answers cannot satisfy the live suite. The real brain, HTTP handler, storage, skill retrieval and worker prompt assembly must participate. Keep expectations in the fixtures; do not implement case-specific answers in the service or launcher.

The local-and-ignored fixture needs an ignored input and fast and slow examples. The launcher profile must make the ignored fixture marker idle and make its fast and slow requests eligible for their respective roles. For the stop-follow-resume fixture the first computer-use call waits for a missing ID until it is stopped. The stopped call receives the ID and the resumed call returns it. Learning comparisons use the canonical skill@revision notation from the step 1 worked log example. The review-app task asks for an HTML file at a specified relative open path. Its check reads the opened file and compares the visible-label strings in its source. Browser rendering and filter interaction need a later UI test.

Each live scenario times out on slow HTTP work. A failed assertion, unavailable launcher or skipped prerequisite returns nonzero. --check and --transport-check never report application scenarios as passed. No production Haskell runtime or model credentials are included.

The six scenarios cover learning, app identity by open path, invalid input, queue and lifecycle transitions, concurrent keyed requests, and loopback exposure and dispatch. Matching IDs and status results check observable retry behavior. Counting external side effects, measuring the pulse over time, proving the absence of duplicate worker launches, and activating an actual replacement brain need implementation instrumentation or later integration checks.

For step 5, give the implementation agent only the approved specifications, contract and step 4 declarations. The test bundle is for the independent verifier.

## Real worker evidence

The runner seeds each case folder with connect.toml from fixtures/sapi4agent. Read the exact model and effort from its profiles table. The launcher may add its server port and executable arguments. Use codex exec --json -m MODEL -c 'model_reasoning_effort="EFFORT"' for each role. Resume with the corresponding Codex thread ID when required. Both verifier and workers must use the same Codex home. This verifier was exercised with codex-cli 0.174.0-alpha.17 and its persisted rollout schema.

For verification, prefix the assembled worker input with a single line in this format:

    [sapi-live GENERATION CALL_ID ROLE]

Preserve the remainder of the real packet. For internal code and judge work use the parent HTTP call ID. Once the turn completes, publish the UUID from the CLI thread.started event as plain text in .sapi-live/GENERATION/CALL_ID/ROLE.thread inside the test Sapi folder. Publish it before the corresponding success receipt. This is test instrumentation. It does not change the client HTTP API or define the runtime prompt wording.

The verifier finds that UUID in CODEX_HOME/sessions (or the default CLI home), checks the original exec session, OpenAI provider, working folder, selected model, effort, per-turn usage and completion, and matches the user-message marker. Missing, mismatched or unreadable evidence fails the case. Form B must use the first turn of a fresh thread after restart. Its packet must contain the selected skill and the current property details, and the returned HTTP draft must occur in the real worker reply. The intentionally rejected HTTP requests and ignored inputs require no model invocation.

--codex-check establishes access to each role. It does not constitute a live Sapi service pass. --live still requires the implementation. Do not distribute CLI session logs or credentials with test results.
