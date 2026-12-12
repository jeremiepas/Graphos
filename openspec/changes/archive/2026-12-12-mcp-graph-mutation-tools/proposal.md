## Why

Issue #10 asked for `add_node` and `add_edge` MCP tools so agents can record
connections they learn. Since the issue was filed, `main` gained the
`cypher_mutate` tool (capabilities `cypher-mutation` and `mcp-server`): `CREATE`
and `MERGE` add nodes and edges, duplicate ids are rejected, unknown relation
types are rejected, an existing edge is upserted rather than duplicated, and
`persist=true` writes `graph.json` with a backup. That covers the issue's tools
and their error handling, so this change does not add them.

What remains is the issue's community half. A node created at runtime belongs
to no community, so `get_community` fails for it and community-aware
`select_context` never reaches it; and after many mutations the loaded
partition no longer describes the graph. `persist=true` also writes the
communities loaded at startup, not the live ones (`persistMutatedGraph` carries
over the loaded sections). This change depends on `mcp-mutable-graph-state`
(#5), which makes the community map part of the live state.

## What Changes

- Assign every node created at runtime to the community of its most-connected
  neighbour (summed edge weight, ties to the lower community id). A node with
  no neighbours gets a new singleton community, never community 0, which is
  reserved for conversations (the issue's "community 0" fallback would collide
  with it).
- Re-evaluate runtime singletons when they gain their first edge.
- After `recluster_after` structural mutations (default 50, `mcp` section of
  `graphos.yaml`, 0 disables), re-cluster the code graph with the project's
  clustering configuration off the request path, and publish the new partition
  only if the graph has not changed meanwhile; community 0 is carried over.
- `cypher_mutate persist=true` writes the live community assignment.
- `cypher_mutate` responses report the communities assigned to created nodes
  and whether a re-cluster was scheduled.
- Not added: `add_node` and `add_edge`. Design D1 records why.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: adds community assignment for runtime nodes, periodic
  re-clustering, and live communities on persistence.

## Impact

- `src/Graphos/Domain/Community.hs`: pure neighbour-majority assignment.
- `src/Graphos/Infrastructure/Server/MCP.hs`: mutation counter, background
  re-cluster worker, response fields.
- `src/Graphos/Infrastructure/Export/PersistMutation.hs`: accept the live
  community map.
- `src/Graphos/Domain/Config/MCP.hs`: `recluster_after`.
- Depends on `mcp-mutable-graph-state`.
