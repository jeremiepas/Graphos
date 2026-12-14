## Why

The `graph.html` a build writes gives every node `community_id: -1`, while the `graph.json` of the same run carries the real community ids (GH #404). Drill-down in the static viewer therefore never finds a community. The clustering stage produced two graphs: `coGraphToWrite`, whose nodes carry their community (`joinCommunitiesToNodes`), streamed to `graph.json`; and `coEnrichedGraph`, the same graph without that join, handed to the export stage. The HTML exporter reads `nodeCommunityId` from the graph it receives and falls back to `-1`.

## What Changes

- The clustering stage returns one graph, `coGraph`, whose nodes carry the run's community assignment; `graph.json`, `graph.html`, the report, the Obsidian vault, the Cypher exports and the Neo4j/Memgraph pushes all read that graph. `coEnrichedGraph` and `coGraphToWrite` are replaced by it, so the two outputs can no longer diverge.
- The same holds for the watch tick (`tickClusterOutput`) and the single-file ingest pipeline, which also exported a graph without the join.
- Unchanged: the partition itself, `graph.json` content, the payload format of `graph.html` (a node without a community is still `-1`).

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `html-view-model`: adds "Node community ids come from the run's partition" — the payload's node `community_id` equals the node's community in `graph.json` of the same run.

## Impact

- `src/Graphos/UseCase/Pipeline/Core.hs` (`ClusterOutput`, `clusterGraph`, `writeClusterOutput`, export call sites), `src/Graphos/UseCase/Pipeline/Incremental.hs` (watch tick, single-file ingest).
- Other exporters checked: Obsidian, canvas, Neo4j/Memgraph push and SVG take communities from `analysisCommunities`, not from node records, so they were not affected; GraphML is written by the CLI from a loaded `graph.json`, which carries the ids. They now receive the same joined graph regardless.
- Memory: the stage holds one node map instead of two.
