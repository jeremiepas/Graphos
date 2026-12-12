## 1. Baseline

- [x] 1.1 Add the `select-context-timing` benchmark stanza and synthetic graph generator (10k, 50k, 100k nodes, fixed seed); check: `devenv shell -- cabal bench select-context-timing` runs and prints medians per size and complexity class
- [x] 1.2 Record baseline medians in `BENCHMARK.md` with date and hardware; check: file present in this change directory

## 2. Safety net

- [x] 2.1 Move the current selection functions into a test-only reference module and add the QuickCheck equivalence property against the production entry point; check: property passes before any optimisation

Note: the reference module is a verbatim copy of the pre-change module, so
before the optimisation the property compares the code with itself; it was
run against the optimised code, and a deliberate mutation (node → community
ties resolved to the lowest id instead of the last) made 7 of its 8 random
properties fail, so it detects order-level differences.

## 3. Optimisations (UseCase), each re-running 2.1

- [x] 3.1 Introduce the prepared `SelectionContext` (index, node → community map, bridge set from `analysisArticulation`) and use it in every strategy; check: equivalence property passes and no `articulationPoints` call remains in `SelectContext`
- [x] 3.2 Score outgoing edges through `gAdjFwd` instead of scanning `gEdges`; check: equivalence property passes
- [x] 3.3 Match labels through the index in `classifyComplexity` and the strategies; check: equivalence property passes
- [x] 3.4 Select edges from the selected nodes' adjacency; check: equivalence property passes and regression fixtures are unchanged

Notes (the code moved on since the proposal; see design.md Context, D1, D5, D6):

- 3.1: the context also carries a successor table for path-based selection
  (the per-call `toCachedFGL` + fgl `esp` was the dominant cost; replaced by
  an exact breadth-first search, design D7), lowercased labels, parsed
  capture timestamps and per-community representatives. No
  `articulationPoints` call was left in `SelectContext` by
  mcp-request-resilience; bridges are now filtered and sorted once per state.
- 3.2: done before this change by mcp-request-resilience as a key range of
  `gEdges` (the same O(log E + k) cost as `gAdjFwd`, and exact on undirected
  graphs); kept, and the match score is reused instead of recomputed.
- 3.3: the label index holds whole words while selection matches substrings,
  so it cannot answer the same question; labels are lowercased once in the
  prepared context and one pass per call serves classification and selection
  (D5).
- 3.4: edges come from the key ranges of the selected sources (D6).

## 4. MCP (Infrastructure)

- [x] 4.1 Build the `SelectionContext` once per state change and use the bridge set and node → community map in `get_community`; check: existing MCP tests pass

Note: `get_community` already read `lgNodeComm` / `lgBridges` after
mcp-mutable-graph-state. The contexts are built in `LiveGraph` (`lgSelection`,
`lgHistorySelection`) by `mkLiveGraph`, `refreshDerived` and
`addConversationLive`; `select_context` uses them through
`handleSelectContextPrepared`, and its verbose `community_id` reads the
prepared node → community map.

## 5. Verification

- [x] 5.1 Re-run the benchmark and record results; check: medians under 50 ms at 10k and 200 ms at 100k for every complexity class, plus the brute-force embedding timing at 50k and 100k
- [x] 5.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate context-selection-performance --strict`; check: both pass

Results: `BENCHMARK.md` (100k-node medians 0.7–46 ms on the prepared path,
10k-node 0.2–6.7 ms; brute-force embedding 458 ms at 50k and 941 ms at 100k).
`cabal test graphos-test`: 2841 examples, 0 failures, 7 pending.
