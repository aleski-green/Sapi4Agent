# Sapi4Agent v0.2.0

One Sapi runs as one localhost HTTP service. Each agent has its own folder for configuration, revisioned memory, learned skills, apps and an optional Sapi-maintained brain.

- [Implementation](implementation/sapi4agent.hs) — the single-file Haskell service and built-in brain.
- [Specifications](specs/modules/microservices/localhost/sapi4agent/) — Lean domain model, HTTP contract, executable tests, fixtures and Haskell declaration blueprint.
- [Guides](specs/guides/) and [test instructions](specs/README.md).

From the repository root, with GHC, Cabal and the configured worker CLI authenticated:

```sh
cabal run implementation/sapi4agent.hs -- serve ../my-sapi 8170
```

A fresh agent copies the [production adapter](implementation/connect.toml) into its folder. For a standalone service binary, place the adapter beside the binary or set `SAPI_ADAPTER` to its path. The fixture suite selects the simulated `llmharness` adapter.

In another terminal:

```sh
curl -X POST http://127.0.0.1:8170/v1/calls -H "Content-Type: application/json" -d '{"text":"ping"}'
```

Use an agent folder outside this checkout for live data. To inspect the brain's executable JSON contract, run `cabal run implementation/sapi4agent.hs -- contract`.
