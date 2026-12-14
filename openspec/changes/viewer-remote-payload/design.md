## Context

See proposal.md (Why). `graphos serve` holds a `LoadResult`: the graph, the community map, the labels and the canonical aggregates. The HTML export's `computePayload` takes an `Analysis`, but it reads only the community map from it.

## Decisions

### D1 — Serve the existing payload, not a new shape

`GET /api/payload` returns `computePayloadFor graph communities labels aggregates`. This is byte-for-byte the shape an embedded document inlines, so the viewer has one data path. The body is encoded lazily into the response, with nothing written to disk.

*Alternatives:*
- **A sidecar `graph-payload.json` written by the export.** Remote mode was introduced so that an above-threshold export never builds the payload, and a sidecar would give that up.
- **Make the static viewer fetch `graph.json` and convert it.** About four times larger, with no aggregates.
- **Slice-backed static viewer.** A rewrite of search, Full depth, N-hop expansion and paths. The Studio already does this.

### D2 — A cap, decided before building

`payloadServable cap nodes edges` compares the O(1) estimate (`estimatePayloadBytes`, 200 B/node + 24 B/edge) with `defaultPayloadServeCap` (256 MiB). Above it, the 413 body carries `error`, `estimated_bytes`, `cap_bytes` and `hint`, and no payload is built. Measured on a 300,000-node / 637,869-edge synthetic graph: 75 MB estimated, 59.5 MB served in 2.8 s, and the browser heap after boot is 102 MiB.

### D3 — Same policy as every read

The route sits in `QueryAPI`'s GET dispatch with `respondRead`, so it shares the allowed-origin echo, the Host guard (the serve middleware) and the 405 for other methods. It sends `Cache-Control: no-store`, because mutations and watch replace the graph.

### D4 — Node communities from the community map

`computePayloadFor` builds a member → community map from the community map and uses it when `nodeCommunityId` is `Nothing`. Nodes that carry an id keep it. This also fixes embedded exports, whose payload nodes were all `-1`.

## Risks / Trade-offs

- [A payload just under the cap is large for a browser] → 256 MiB sits well below a browser's JSON string limit. The Studio remains the answer above it.
- [Each request rebuilds the payload] → The server builds it only when a page boots. Caching across graph replacements would need invalidation, which no other route has.
