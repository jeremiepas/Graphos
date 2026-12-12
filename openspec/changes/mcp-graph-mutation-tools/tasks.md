## 1. Assignment (Domain)

- [x] 1.1 Write failing tests for "Node joins its neighbour's community", "Isolated node gets its own community" and "Singleton joins a community when connected" against a pure function (`tests/Graphos/Domain/Community/RuntimeSpec.hs`)
- [x] 1.2 Implement neighbour-majority assignment with fresh-id singletons and empty-community removal in `Domain.Community.Runtime` (a new module beside `Domain.Community`, see design "Implementation notes"), applied in `UseCase.LiveGraph.refreshDerived` so every derived structure and both prepared selection contexts follow it; check: tests from 1.1 pass and a QuickCheck property that the result is a partition of the code nodes with no code node in community 0

## 2. Configuration

- [x] 2.1 Add `recluster_after` (default 50, 0 disables; also `reclusterAfter`) to `MCPConfig` with parsing and merge; check: config tests for absent, 0 and explicit values (`tests/Graphos/Domain/Config/MCPReclusterSpec.hs`)

## 3. Server integration (Infrastructure)

- [x] 3.1 Apply the assignment in the `cypher_mutate` write path and return `assigned_communities`; check: MCP test for "Node joins its neighbour's community" through the tool (`tests/Graphos/Infrastructure/Server/MCPRuntimeCommunitySpec.hs`)
- [x] 3.2 Add the structural version counter (`lgStructuralVersion`) and the single background re-cluster worker with optimistic publish (`ReclusterSetup`, `UseCase.Cluster.reclusterGraph`); check: MCP tests for "Threshold triggers a re-cluster", "Reads continue during a re-cluster" and "Stale re-cluster discarded" with a stubbed slow clusterer
- [x] 3.3 Pass the live community map to the persistence (`persistMutatedGraphWith`); check: test for "Persisted runtime node keeps its community"
- [x] 3.4 Update the `cypher_mutate` tool description (community assignment, ids may change after a re-cluster); check: tools/list description test

## 4. Verification

- [x] 4.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate mcp-graph-mutation-tools --strict`; check: both pass (3401 examples, 0 failures, 10 pending; change valid)
