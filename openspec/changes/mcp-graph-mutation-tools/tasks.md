## 1. Assignment (Domain)

- [ ] 1.1 Write failing tests for "Node joins its neighbour's community", "Isolated node gets its own community" and "Singleton joins a community when connected" against a pure function
- [ ] 1.2 Implement neighbour-majority assignment with fresh-id singletons and empty-community removal in `Domain.Community`; check: tests from 1.1 pass and a QuickCheck property that the result is a partition of the code nodes with no code node in community 0

## 2. Configuration

- [ ] 2.1 Add `recluster_after` (default 50, 0 disables) to `MCPConfig` with parsing and merge; check: config tests for absent, 0 and explicit values

## 3. Server integration (Infrastructure)

- [ ] 3.1 Apply the assignment in the `cypher_mutate` write path and return `assigned_communities`; check: MCP test for "Node joins its neighbour's community" through the tool
- [ ] 3.2 Add the structural version counter and the single background re-cluster worker with optimistic publish; check: MCP tests for "Threshold triggers a re-cluster", "Reads continue during a re-cluster" and "Stale re-cluster discarded" with a stubbed slow clusterer
- [ ] 3.3 Pass the live community map to `persistMutatedGraph`; check: test for "Persisted runtime node keeps its community"
- [ ] 3.4 Update the `cypher_mutate` tool description (community assignment, ids may change after a re-cluster); check: tools/list snapshot test

## 4. Verification

- [ ] 4.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate mcp-graph-mutation-tools --strict`; check: both pass
