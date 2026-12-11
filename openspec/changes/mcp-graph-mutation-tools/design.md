## Context

See proposal.md for the motivation. Depends on `mcp-mutable-graph-state`: the
community map lives in the single live state, writes are serialized under one
lock, and derived structures are rebuilt after each structural mutation. That
change already prunes deleted nodes from communities; this one adds the
assignment and re-clustering policy on top.

Relevant existing pieces: `Domain.Graph.Mutation` (node and edge mutation,
`rebuildAdjacency`), `Domain.Community` (Leiden with `Resolution`, merge of
small communities, `communityOf`), the pipeline's clustering use case with the
project's clustering configuration (`Domain.Config.Clustering`), and
`Infrastructure.Export.PersistMutation.persistMutatedGraph`, which writes the
loaded `LoadResult`'s communities.

Agent memory is also handled by the separate mnemo tool; this change stays in
Graphos' MCP server because it keeps Graphos' own community partition coherent
with mutations made to Graphos' graph.

## Goals / Non-Goals

**Goals:**

- Every code node belongs to exactly one community at all times.
- No request waits for Leiden.
- Persisted graphs reload with the communities the session saw.

**Non-Goals:**

- New `add_node` / `add_edge` tools (D1).
- Scoped (affected-communities-only) re-clustering; the
  `community-incremental-update` capability defines that for the pipeline and
  can be reused here once implemented there.
- Re-labelling communities with the LLM after a re-cluster: new communities get
  the default `Community <id>` label.

## Decisions

### D1 — No `add_node` / `add_edge` tools

| Option | Verdict |
| --- | --- |
| Rely on `cypher_mutate` (`CREATE`, `MERGE`, `MATCH ... CREATE`) | **Chosen**: already validated, model-reconciled and specified (`cypher-mutation`) with errors for duplicate ids and unknown relations |
| Thin `add_node` / `add_edge` tools translating to Cypher | Rejected: two surfaces for one operation, each needing the same validation tests; agents already use `cypher_query` |
| Separate implementations as in the issue | Rejected: duplicates `Domain.Graph.Mutation` logic and diverges on edge upsert semantics |

### D2 — Neighbour-majority assignment in Domain

A pure function takes the graph, the community map and the created node ids and
returns the updated map. Weight is the summed `edgeWeight` over incident edges
in both directions, ignoring conversation edges. Alternatives: assign by the
highest-degree neighbour (the issue's wording, "most-connected neighbour", read
literally) — rejected because it follows one hub instead of where most of the
node's edges go; local Leiden move — rejected as heavier with no clear gain for
a single node.

### D3 — New singleton id, not community 0

Community 0 is `chatCommunityId` and is filtered out of code selection;
assigning isolated code nodes to it would hide them from `select_context` and
mix them with conversations. A fresh id above the current maximum keeps ids
unique without renumbering.

### D4 — Background re-cluster with optimistic publish (Infrastructure)

| Option | Verdict |
| --- | --- |
| Worker thread clusters a snapshot; publish under the write lock only if the state's structural version still equals the snapshot's | **Chosen**: no request blocks; stale results are dropped |
| Re-cluster synchronously in the mutation that crosses the threshold | Rejected: Leiden on a large graph takes seconds to minutes and would exceed `mcp-request-resilience` timeouts |
| Timer-based re-cluster | Rejected: clusters even when nothing changed |

The state gains a structural version counter incremented by each structural
mutation; at most one re-cluster runs at a time, and a discarded run
reschedules itself if the threshold is still met.

### D5 — Persist with the live map

`persistMutatedGraph` takes the community map (and the matching cohesion) as an
argument instead of reading them from the `LoadResult`. Conversation nodes are
not in the code graph (see #5 D2), so they cannot leak into the file.

## Risks / Trade-offs

- [Re-cluster changes community ids an agent has cached] → responses already
  carry ids per call; the tool description states ids may change after
  `recluster_scheduled`.
- [Large graph re-cluster costs CPU while serving] → `recluster_after: 0`
  disables it; runs are single and cancellable.
- [Neighbour-majority drifts from what Leiden would pick] → bounded by the
  periodic re-cluster.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with pure tests for D2 and D3, an MCP test with
`recluster_after = 3` and a stubbed slow clusterer for the background and stale
scenarios, and a persist-and-reload test.
