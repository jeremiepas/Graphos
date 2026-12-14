## Why

A remote-mode `graph.html` (estimated payload above the 32 MiB embed threshold, or `--html-mode remote`) carries no graph, and nothing in `graphos serve` hands the static viewer the data it reads. The viewer throws, and every graph above the threshold shows an empty page (graphos-studio#42). The only slice-based client is the Studio's progressive viewer. The static viewer's search, Full depth, N-hop expansion and path search all need the whole graph in memory.

Separately, the pipeline hands the HTML export nodes that carry no community id. Every payload node therefore says `community_id: -1`, while the aggregates name the communities, which breaks drill-down in every exported `graph.html`.

## What Changes

- `graphos serve` answers `GET /api/payload` with the interned viewer payload of the graph it holds. This is the same JSON an embedded document inlines.
  - It is a read route under the origin allow-list and Host guard, and it is not cached.
  - Above 256 MiB of estimated payload it answers 413, with the estimate, the cap and a pointer to graphos-studio.
- A remote-mode `graph.html` names that endpoint: `<meta name="graphos-payload-api" content="api/payload">`. The static viewer (graphos-studio change `viewer-remote-boot`) boots from it.
- The payload gives a node that carries no community id the community the community map assigns it, so node and aggregate records agree.
- The "never request the full graph" rule of `progressive-graph-viewer` is scoped to the progressive (slice-based) viewer. The static viewer may fetch the capped payload.

## Capabilities

### New Capabilities

- none

### Modified Capabilities

- `query-http-port`: adds the viewer payload endpoint.
- `progressive-graph-viewer`: remote documents name the payload endpoint. The full-graph prohibition applies to the progressive viewer, and the static viewer is bounded by the server cap.
- `html-lod-viewer`: payload node communities follow the community map.

## Impact

- **Code**:
  - `Graphos.Infrastructure.Export.HTML`: `computePayloadFor`, the remote meta, and the node community fallback.
  - New `Graphos.Infrastructure.Server.PayloadAPI`.
  - `Graphos.Infrastructure.Server.QueryAPI`: one route.
  - `Graphos.Domain.HtmlMode`: the serve cap.
- **API**: one new read endpoint. No change to existing routes.
- **Docs**: `docs/reference/cli.md` (serve) and `docs/reference/html-viewer.md` (if present).
