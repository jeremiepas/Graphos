## Context

`clusterGraph` (`UseCase/Pipeline/Core.hs`) returned a `ClusterOutput` with two graphs: `coEnrichedGraph` (`graphWithComps`: inferred edges and compositions) and `coGraphToWrite` (`joinCommunitiesToNodes graphWithComps finalComm`). `writeClusterOutput` streamed the second to `graph.json`; `epExportAll` received the first. `computePayload` (`Infrastructure/Export/HTML.hs`) maps `nodeCommunityId` to the node's `community_id` with a `-1` default, so every node came out as `-1`. `tickClusterOutput` (watch) had the same split, and the single-file ingest pipeline exported a graph that was never joined.

## Goals / Non-Goals

**Goals:** one community assignment shared by `graph.json` and every export of the run; a regression test over the real pipeline.

**Non-Goals:** changing the payload format, the viewer, or how communities are computed.

## Decisions

- **D1 — one graph in `ClusterOutput`.** Replace `coEnrichedGraph`/`coGraphToWrite` with a single `coGraph` (the joined graph). Keeping two fields and pointing both at the same value would leave the trap in place; one field makes divergence unrepresentable. The joined graph keeps the compositions (it is built from `graphWithComps`).
  - Alternative: have `exportAll` or `exportHTMLWith` re-join `analysisCommunities` onto the graph. Rejected: it fixes the symptom per exporter, copies the node map during export, and leaves two graphs in the clustering result.
- **D2 — ingest pipeline joins before export.** The single-file ingest has no `ClusterOutput`; it joins `finalCommMap` onto its graph before `epExportAll`.

## Risks / Trade-offs

- PRs editing `HTML.hs` (viewer navigation, JSON web view) are untouched: the fix stays in the pipeline. → no conflict expected outside `Pipeline/Core.hs`.
- Report and Neo4j exports now see nodes with `nodeCommunityId` set; neither reads it from the node, so output is unchanged.
