## Why

Issue #13 asked for profiling `select_context` on 100k-node graphs. Reading
`UseCase.SelectContext` on current `main` already shows costs that grow with the
whole graph on every call, whatever the query:

- `relevanceScore` scans the full edge map for each node it scores
  (`[... | ((s,_), e) <- Map.toList (gEdges g), s == nid]`), so weighted BFS
  costs O(candidates × E).
- Every strategy calls `articulationPoints g` (an FGL traversal of the whole
  graph) per call, and filters with list `elem`, although
  `Analysis.analysisArticulation` already holds the result computed at
  startup. FGL articulation points were the root cause of a past 164 s
  pipeline stall on large graphs.
- `classifyComplexity` and the community-aware and path strategies scan every
  node label per call; `nodeCommunityMap` rebuilds the node → community map per
  call; edge selection scans the full edge map instead of the adjacency of
  selected nodes.
- In the MCP server, `get_community` also calls `articulationPoints g` and finds
  a node's community by a linear scan of all communities.

There is no benchmark for any of this. The in-flight `mcp-request-resilience`
change caps and times out slow requests; this change removes the reasons they
are slow.

## What Changes

- Add a `select-context-timing` benchmark (synthetic graphs of 10k, 50k and
  100k nodes, one query per complexity class), run explicitly like
  `nway-fold-timing`.
- Reuse precomputed bridges, a node → community map and the label index
  instead of recomputing them per call; score edges through adjacency; select
  edges from the selected nodes' adjacency.
- Targets: median `select_context` under 50 ms at 10k nodes and under 200 ms at
  100k nodes on the recorded reference machine.
- Optimisations must not change results: the selected nodes, edges and order
  are identical before and after.
- Deferred: an HNSW index for embedding search. Brute-force similarity in
  `semantic-node-search` is within budget at 10k nodes; the benchmark records
  the 50k and 100k cost so the decision can be made on data.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `context-selection`: adds latency targets and the result-preservation
  requirement.

## Impact

- `src/Graphos/UseCase/SelectContext.hs`, `src/Graphos/UseCase/FormatContext.hs`.
- `src/Graphos/Infrastructure/Server/MCP.hs`: `get_community`, and passing the
  precomputed structures (kept current by `mcp-mutable-graph-state`).
- New `benchmarks/select-context-timing/` and a `benchmark` stanza in
  `graphos.cabal`.
- Results recorded in this change directory (`BENCHMARK.md`).
