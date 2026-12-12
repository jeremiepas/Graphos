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
| Worker thread clusters a snapshot; publish under the write lock over the current state, placing nodes created since the snapshot by the runtime rule | **Chosen** (revised in review, see "Implementation notes"): no request blocks and a stream of mutations cannot starve the re-cluster |
| Worker thread clusters a snapshot; publish only if the structural version still equals the snapshot's | Rejected in review: steady mutation traffic faster than one clustering never publishes and keeps a core busy |
| Re-cluster synchronously in the mutation that crosses the threshold | Rejected: Leiden on a large graph takes seconds to minutes and would exceed `mcp-request-resilience` timeouts |
| Timer-based re-cluster | Rejected: clusters even when nothing changed |

The state gains a structural version counter incremented by each structural
mutation; at most one re-cluster runs at a time. After a publish the count
restarts at the number of structural mutations the snapshot missed, and the
worker runs again while that is at the threshold.

### D5 — Persist with the live map

`persistMutatedGraph` takes the community map (and the matching cohesion) as an
argument instead of reading them from the `LoadResult`. Conversation nodes are
not in the code graph (see #5 D2), so they cannot leak into the file.

### Implementation notes (code merged after this design)

This design predates `mcp-mutable-graph-state` (#346),
`context-selection-performance` (#352), `conversation-reverse-index` (#354)
and `semantic-node-search` (#356). The implementation follows the code:

- **Where the assignment runs.** The pure rule lives in a new module
  `Graphos.Domain.Community.Runtime` (not in the 1,000-line
  `Domain.Community`). It is applied in `UseCase.LiveGraph.refreshDerived`,
  the one function every code-graph producer goes through, so the community
  map, `lgNodeComm`, the index, the analysis and both prepared selection
  contexts (`lgSelection`, `lgHistorySelection`) are rebuilt from the same
  map. The `SelectContextEquivalenceSpec` reference is unchanged: its live
  state property already compares the prepared contexts against the
  reference over `lgCommunities` after a `refreshDerived` that adds nodes, and
  now covers created nodes that carry a community.
- **Runtime communities** are tracked in `lgRuntimeCommunities`; only a lone
  member of one is re-evaluated (D3 singletons), never a loaded singleton.
  Deletion pruning now also drops emptied communities. A fresh community
  starts with cohesion 1.0; the cohesion of a community a node joined is
  refreshed by the next re-cluster.
- **Versions.** `lgStructuralVersion` counts structural mutations (D4); the
  mutation count and the single worker flag live in `McpServer`
  (`msReclusterCount`, `msReclusterRunning`). A re-cluster bumps neither
  `lgVersion` nor the structural version (it is not a mutation). The worker
  clusters and pre-builds the next state outside the lock; under the write
  lock it publishes that state if nothing changed since the snapshot, and
  otherwise applies the partition to the current state (`applyPartition`):
  nodes deleted since drop out, nodes created since are placed by the
  runtime rule. It never discards a result, so it cannot starve (review of
  #360); the count restarts at the structural mutations the snapshot
  missed. `applyPartition` reuses the state's analysis for the
  structure-only parts (`Domain.Analysis.reanalyzeCommunities`: articulation
  points, biconnected count and god nodes kept; surprises and questions
  recomputed), so no FGL conversion or Tarjan search runs under the write
  lock. The stop decision and the running flag change in one STM
  transaction. A throwing clusterer stops the worker; the next structural
  mutation starts a new one. Runs are single, not cancellable.
- **The `community` property.** `n.community` (Cypher) and `get_node`'s
  `community_id` read the node record, so the record follows the live map:
  `mkLiveGraph`, `refreshDerived` and `applyPartition` stamp
  `nodeCommunityId` (`Domain.Community.Runtime.stampCommunities`). Writing
  the property through `cypher_mutate` (`SET`/`REMOVE n.community`, or
  `community` on a created node) is rejected: the map, not the record,
  decides membership, and a moved node would have to be re-checked against
  the partition rules. The CLI and HTTP mutation paths are unchanged.
- **Clusterer.** `UseCase.Cluster.reclusterGraph`: the configured algorithm
  (`runClustering`), the size-tuned resolution (`resolveResolution`, no CLI
  overrides) and the community-shape post-pass. The server takes it as
  `ReclusterSetup` (`rsAfter`, `rsCluster`) so tests stub a slow clusterer;
  `graphos --mcp` passes the effective `clustering:` configuration.
- **Community 0.** Pipeline partitions number code communities from 0, so a
  loaded graph can have code nodes in community 0 (which `select_context`
  filters out as the conversation community; that predates this change).
  The runtime rule counts only code-graph neighbours, so conversations are
  never candidates, and a node whose neighbours are mostly code nodes of
  community 0 joins community 0 like them (review of #360); a fresh
  community is never 0. Renumbering code community 0 at load was not
  chosen: it would change the ids every tool reports for a loaded graph.
  A re-cluster keeps community 0's non-code members (the conversations),
  its cohesion and label, and renumbers code communities from 1, so after a
  re-cluster no code node is in community 0 (and code formerly there
  becomes selectable).
- **Differential context (#358).** Both the `cypher_mutate` commit and the
  re-cluster publish go through `publishState`, which prunes the session's
  sent record (`msSent`) to nodes and edges still present with the value
  that was sent. Placing a node or publishing a re-cluster stamps a new
  `nodeCommunityId` into the records it moves, so those nodes count as
  unsent again and `select_context differential=true` sends them once more,
  now with their new community. That is intended: a node's community is
  part of what was sent, and an agent should not keep a stale id. Nodes
  whose community did not change stay known.
- **Configuration.** A negative `recluster_after` is rejected at load
  (`Domain.Config.Validation.mcpSectionErrors`), like the other sections.
- **`recluster_scheduled`** is true when a re-cluster is pending after the
  call (the count is at the threshold), whether this call started the worker
  or it was already running and will run again.
- **Persistence.** `persistMutatedGraphWith` takes the live communities
  (`LiveCommunities`) and is what `cypher_mutate` uses; communities are
  restricted to the code graph's nodes, node `community_id` fields follow
  them, labels are kept for surviving ids, and after a re-cluster the loaded
  aggregates, compositions and hierarchy are no longer written.
  `persistMutatedGraph` (CLI `cypher --persist`, HTTP API) is unchanged.
- **Behaviour change.** `MCPStateSpec` asserted that a created node has no
  community; it now asserts the fresh community.

## Risks / Trade-offs

- [Re-cluster changes community ids an agent has cached] → responses already
  carry ids per call; the tool description states ids may change after
  `recluster_scheduled`.
- [Large graph re-cluster costs CPU while serving] → `recluster_after: 0`
  disables it; runs are single and cancellable.
- [Neighbour-majority drifts from what Leiden would pick] → bounded by the
  periodic re-cluster.

## Verification

`devenv shell -- cabal build all`; `devenv shell -- cabal test
graphos-test` with pure tests for D2 and D3
(`Domain.Community.RuntimeSpec`), config tests (`Domain.Config.MCPReclusterSpec`),
and end-to-end MCP tests (`Infrastructure.Server.MCPRuntimeCommunitySpec`)
with `recluster_after = 3` / `2` / `1` and stubbed clusterers (slow, gated,
throwing) for the background, overtaken, no-starvation, failure and
conversation-during-re-cluster scenarios, the `community` property, concurrent writers, invalid input, reads of
created nodes by `select_context` and `search_semantic`, and persist-and-reload
tests.
