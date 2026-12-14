## Why

A remote-mode `graph.html` (estimated payload above the 32 MiB embed threshold, or `--html-mode remote`) carries no graph, and nothing in `graphos serve` hands the static viewer the data it reads. The viewer throws, and every graph above the threshold shows an empty page (graphos-studio#42). The only slice-based client is the Studio's progressive viewer. The static viewer's search, Full depth, N-hop expansion and path search all need the whole graph in memory.

## What Changes

- `graphos serve` answers `GET /api/payload` with the interned viewer payload of the graph it holds. This is the same JSON an embedded document inlines.
  - It is a read route under the origin allow-list and Host guard, and it is not cached.
  - Above 256 MiB of estimated payload it answers 413, with the estimate, the cap and a pointer to graphos-studio.
- A remote-mode `graph.html` names that endpoint: `<meta name="graphos-payload-api" content="api/payload">`. The static viewer (graphos-studio change `viewer-remote-boot`) boots from it.
- The served payload reads node community ids from the loaded graph, as the embedded payload does since #404 / #406. A test pins that `/api/payload` carries, node for node, the ids of the `graph.json` it serves.
- The "never request the full graph" rule of `progressive-graph-viewer` is scoped to the progressive (slice-based) viewer. The static viewer may fetch the capped payload.

## Capabilities

### New Capabilities

- none

### Modified Capabilities

- `query-http-port`: adds the viewer payload endpoint.
- `progressive-graph-viewer`: remote documents name the payload endpoint. The full-graph prohibition applies to the progressive viewer, and the static viewer is bounded by the server cap.

## Impact

- **Code**:
  - `Graphos.Infrastructure.Export.HTML`: `computePayloadFor` and the remote meta.
  - New `Graphos.Infrastructure.Server.PayloadAPI`.
  - `Graphos.Infrastructure.Server.QueryAPI`: one route.
  - `Graphos.Domain.HtmlMode`: the serve cap.
- **API**: one new read endpoint. No change to existing routes.
- **Docs**: `docs/reference/cli.md` (serve) and `docs/reference/html-viewer.md` (remote mode now boots).
