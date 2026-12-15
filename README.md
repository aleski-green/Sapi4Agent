# Sapi4Agent v0.2.0

One Sapi runs as one localhost HTTP service. Each agent has its own folder for configuration, revisioned memory, learned skills, apps and a required Sapi-maintained brain.

- [Implementation](implementation/sapi4agent.hs) — the single-file Haskell service and initial brain template.
- [Specifications](specs/modules/microservices/localhost/sapi4agent/) — Lean domain model, HTTP contract, executable tests, fixtures and Haskell declaration blueprint.
- [Test instructions](specs/README.md).

From the repository root, with GHC, Cabal and the configured worker CLI authenticated:

```sh
cabal run implementation/sapi4agent.hs -- serve ../my-sapi 8170
```

A fresh agent copies the [harnesses](implementation/harnesses/) folder into its own folder. `harnesses/harness.toml` links one complete harness file (`claude.toml` or `codex.toml`); edit `use` to switch, and resumes then start fresh sessions. For a standalone service binary, place `harnesses/` beside the binary or set `SAPI_ADAPTER` to that folder (a single adapter TOML file still works as a legacy `connect.toml`). The fixture suite selects the simulated `llmharness` adapter.

In another terminal:

```sh
curl -X POST http://127.0.0.1:8170/v1/calls -H "Content-Type: application/json" -d '{"text":"ping"}'
```

Use an agent folder outside this checkout for live data. To inspect the brain's executable JSON contract, run `cabal run implementation/sapi4agent.hs -- contract`.

The service creates and verifies standalone agent-owned brain.hs on first initialization. Subsequent starts require that file; missing or invalid policy is an error. GHC must be on PATH with the declared Haskell dependencies available when initializing or reviewing brain changes. If using a separate package environment, set GHC_ENVIRONMENT for the service process.

Five execution slots are independent of agency type. Fast replies retain reserved capacity, and the RSI slot alternates fresh brain-coding and judge sessions. Skills and sapps do not require judge approval.

Worker prompts come from brain.hs. Judge prompts use human-managed manifest.toml instructions and orchestrator-selected evidence. The adapter explicitly configures review.everyHours = 24 and review.latestRelevant = 10; change those values for the desired review interval and history limit. Periodic recommendations queue brain coding rather than directly activating changes.

Live events.json, review.json, brain_stat.jsonl and execution evidence remain in the agent folder outside git, alongside the memory stores. Sapp hooks.json files are producer inputs; the service persists event claims, attempts and timestamps in events.json.

brain.hs owns learning, retention and forgetting. Its validated consolidateMemo result replaces the mutable snapshots in ontology.json and anticipatory.json: omitted records are deleted, and empty arrays clear a group. The service serializes consolidation against current memory and rolls back failed multi-store writes. Malformed output leaves previous memory unchanged. Episodic and judge histories remain append-only.

There is no mandatory archive store or post-review pruning schedule. RSI may improve the brain's memory policy through the existing verified brain-update loop. Updating the service does not rewrite an initialized agent's brain.hs.

The service records changes to `state.json`, `ontology.json`, `anticipatory.json`,
`events.json` and `review.json` in private `diffs.jsonl`. Each record includes the
prior value and one root JSON patch. Semantic no-ops leave both file bytes and
history unchanged. Rollback changes are recorded as compensating writes; a
record describes one physical file change, not an atomic multi-file operation.
History begins when this version is installed.

An exclusive `.diffs.lock` serializes writers. A prepared `.diffs.pending.json`
journal allows recovery before loading state and before subsequent mutations.
Conflicting or corrupt history fails closed. Individual JSON files default to an
8 MiB limit; the history has no automatic rotation. Recovery covers process
interruption, not sudden power loss or external writers bypassing the service.

Deterministic writer tests use disposable files and subprocesses, with no LLM or
worker CLI. With the same GHC dependencies as the service available, run:

```sh
mkdir -p build/mutation-tests
ghc -threaded -O0 -outputdir build/mutation-tests -main-is MutationLogTests \
  implementation/tests/MutationLogTests.hs implementation/sapi4agent.hs \
  -o build/mutation-log-tests
./build/mutation-log-tests
```

Validated on macOS with GHC 9.14.1: the service compiled, all 16 deterministic
writer tests passed, and the existing `contract` command returned valid JSON.
The writer tests include thread/process contention, prepared/partial/completed
journal recovery, corrupt inputs, symlinks and compensation after a blocked
second-store replacement. No LLM was called. Lean checks remain unrun.

## Local explorer

Run the separate read-only server against an existing agent folder:

```sh
cabal run implementation/agentServer.hs -- ../my-sapi implementation/sapi4-explorer.html 8171 8388608 100
```

Open `http://127.0.0.1:8171/`. The arguments are agent folder, explorer HTML,
port, maximum file/output bytes and response page size. The server exposes
`/snapshot`, `/diffs?after=N`, `/brain`, `/revisions` and
`/diff?from=FULL_SHA&to=FULL_SHA`. It reads files and Git history without starting
the agent, executing the brain, writing logs or repairing journals. A pending
agent/mutation journal makes snapshot and history requests return HTTP 503 until
the writer recovers. It binds only `127.0.0.1` and rejects foreign Host/Origin.

The explorer polls agent data once per second and checks `/pulse` twice per
second. After each successful scheduler scan, the agent atomically replaces
private `.pulse.json` with a run ID, sequence, completion time and eligible event
count. Only the latest tick is retained. After 3.5 seconds without a fresh tick,
the indicator shows the last completion time. An idle scan adds no history row
to `diffs.jsonl`. Pause freezes polling; it does not stop the
agent. Memo shows current JSON and retained per-file changes. Brain navigation
uses top-level type signatures as a heuristic. Diffs compares committed brain
revisions. Missing/failed endpoints keep the last good display and report their
error independently; the slots panel shows unavailable when occupancy is unknown.

To build and run the deterministic HTTP tests (Python 3.11+), using the same GHC
dependencies as above:

```sh
mkdir -p build/agent-server
ghc -threaded -O0 -outputdir build/agent-server implementation/agentServer.hs -o build/agentServer
python3 implementation/tests/agent_server_test.py ./build/agentServer ./build/mutation-log-tests
```

The optional second test argument checks compatibility with the real mutation
writer test executable. Validation on macOS/GHC 9.14.1: server compilation and
16/16 HTTP cases passed, including all seven existing TOML fixtures, Git limits,
malformed history, symlinks and actual writer output. Every test request checks
that file contents and modification times remain unchanged. Browser checks
covered pagination, escaped file text, signature navigation, pause/resume,
partial endpoint errors and committed Git comparison. No LLM was called.
