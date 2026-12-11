## Context

See proposal.md for the motivation and the list of hot paths found by reading
`UseCase.SelectContext` on `main`. Available precomputed structures:

| Structure | Where | Today used by selection? |
| --- | --- | --- |
| Articulation points | `Analysis.analysisArticulation` | No (recomputed with FGL) |
| Label index | `Domain.Graph.Index.GraphIndex` | No (labels scanned) |
| Forward/backward adjacency | `gAdjFwd`, `gAdjBack` | No for scoring and edge selection |
| Node → community | built per call by `nodeCommunityMap` | Rebuilt each call |

`mcp-mutable-graph-state` keeps index, analysis and community map consistent
with the live graph, so selection can trust them.

Agent memory is also handled by the separate mnemo tool; this change stays in
Graphos because it only speeds up Graphos' own context selection over its code
graph.

## Goals / Non-Goals

**Goals:**

- Remove per-call whole-graph work from selection.
- Measured, recorded latency at 10k, 50k and 100k nodes.
- Bit-for-bit identical results.

**Non-Goals:**

- Changing scoring or strategy choice.
- HNSW or any approximate index (deferred, see D4).
- Request caps and timeouts (`mcp-request-resilience`).

## Decisions

### D1 — Selection takes a prepared context record (UseCase)

A `SelectionContext` record bundles graph, index, node → community map, bridge
set and analysis; the MCP state builds it once per state change, not per call.
Alternative: memoise inside `selectContext` — rejected, Haskell has no cheap
cross-call memoisation without IO, and passing prepared data is explicit.

### D2 — Reference implementation kept for equivalence tests

The current functions move to a test-only reference module; QuickCheck compares
reference and optimised selection on random graphs (generator from the existing
graph property tests). Alternative: golden files only — rejected, they cover a
handful of graphs.

### D3 — Benchmark as an explicit cabal benchmark (Infrastructure-free)

`benchmarks/select-context-timing` follows the `nway-fold-timing` pattern: not
built by `cabal build all` or `cabal test`, run with `devenv shell -- cabal bench
select-context-timing`. Graphs are generated with a fixed seed, with a
power-law degree distribution and Leiden communities computed once. Alternative:
a test with a time assertion — rejected, flaky on CI runners.

### D4 — HNSW deferred with a recorded trigger

Brute-force cosine is O(N × d); the benchmark also times it at 50k and 100k
nodes. An approximate index is proposed separately only if that exceeds the
`semantic-node-search` latency target at the graph sizes users have.
Alternative: adopt HNSW now — rejected, a new native dependency for an
unmeasured need.

## Risks / Trade-offs

- [Optimisation changes tie order] → the equivalence property compares order,
  and the label index is iterated in the same key order as `gNodes`.
- [Reference machine differs from CI] → targets are checked on the recorded
  machine; CI only builds the benchmark.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` (equivalence property and regression fixtures); `devenv shell --
cabal bench select-context-timing`, results in `BENCHMARK.md` with date and
hardware.
