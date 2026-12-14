## Context

See proposal.md (Why). `graphos serve` holds a `LoadResult`: the graph, the community map, the labels and the canonical aggregates. The HTML export's `computePayload` takes an `Analysis`, but it reads only the community map from it.

## Decisions

### D1 — Serve the existing payload, not a new shape

`GET /api/payload` returns `computePayloadFor graph communities labels aggregates`. This is byte-for-byte the shape an embedded document inlines, so the viewer has one data path. The body is encoded lazily into the response, with nothing written to disk.

*Alternatives:*
- **A sidecar `graph-payload.json` written by the export.** Remote mode was introduced so that an above-threshold export never builds the payload, and a sidecar would give that up.
- **Make the static viewer fetch `graph.json` and convert it.** About four times larger, with no aggregates.

### D1b — Rejected: a slice-backed static viewer

The alternative that keeps `progressive-graph-viewer`'s "never request the full graph" rule for every viewer is to make the static viewer a second progressive client. It would boot from `/api/slice/overview`, page communities from `/api/slice/community`, and expand from `/api/slice/neighborhood`. It was rejected for the following reasons:

- **Search fallback, Full depth, Custom N-hop expansion, facet counts and the viewer-navigation shortest path all read the whole graph in memory.** Each would need a slice-backed rewrite with partial-data states (loaded fractions, eviction, hash-mismatch recovery). That is the entire `progressive-graph-viewer` surface, which the graphos-studio Studio viewer already implements.
- **Two progressive clients would duplicate that behaviour and drift apart.**
- **The static viewer's use case is graphs a browser can hold.** The serve cap (D2) makes that boundary explicit: up to the cap, the static viewer boots from the whole payload; above it, the server refuses with 413 and the page points to the Studio.

The spec delta therefore narrows the prohibition to the progressive viewer and bounds the static viewer by the cap, instead of extending slice loading to it.

### D2 — A cap, decided before building

`payloadServable cap nodes edges` compares the O(1) estimate (`estimatePayloadBytes`, 200 B/node + 24 B/edge) with `defaultPayloadServeCap` (256 MiB). Above it, the 413 body carries `error`, `estimated_bytes`, `cap_bytes` and `hint`, and no payload is built. Measured on a 300,000-node / 637,869-edge synthetic graph: 75 MB estimated, 59.5 MB served in 2.8 s, and the browser heap after boot is 102 MiB.

### D3 — Same policy as every read

The route sits in `QueryAPI`'s GET dispatch with `respondRead`, so it shares the allowed-origin echo, the Host guard (the serve middleware) and the 405 for other methods. It sends `Cache-Control: no-store`, because mutations and watch replace the graph.

### D4 — Node communities: one mechanism, from the nodes

The payload reads `nodeCommunityId` from the graph's nodes, with `-1` when there is none.
- **Pipeline path:** since #406 the clustering stage hands the export the joined graph, so its nodes already carry their community.
- **Serve path:** the loaded `graph.json` carries the ids on its nodes, and the loader derives the community map from them.

A first version of this change also filled missing ids from the community map. #406 made that redundant on both paths, so it was removed. `PayloadAPISpec` pins `/api/payload` ids against the `graph.json` the server loaded, node for node.

## Risks / Trade-offs

- [A payload just under the cap is large for a browser] → 256 MiB sits well below a browser's JSON string limit. The Studio remains the answer above it.
- [Each request rebuilds the payload] → The server builds it only when a page boots. Caching across graph replacements would need invalidation, which no other route has.
