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

### D2 — A cap on an estimate, decided before building

`payloadBytesEstimate` is one O(n) pass over the strings the payload would carry. It adds, per node, a fixed record overhead (140 B), the id, the label (capped as the payload caps it), the source file and the source text, then 24 B per edge. Files are counted per node although the payload interns them, so the figure errs high; JSON escaping can still add a little. The spec checks that it is at least the served size and at most about four times it on the fixtures.

Unlike the count-only `estimatePayloadBytes` the export threshold uses, it sees long ids, paths and embedded sources. `payloadServable cap estimate` compares it with `defaultPayloadServeCap` (256 MiB). Above it, the 413 body carries `error`, `estimated_bytes`, `cap_bytes` and `hint`, and no payload is built.

Measured on a 300,000-node / 637,869-edge synthetic graph: 59.5 MB served in 2.8 s, and the browser heap after boot is 102 MiB.

### D3 — Same policy as every read, plus refusals before building

The route sits in `QueryAPI`'s GET dispatch with `respondRead`: allowed-origin echo, Host guard (the serve middleware), 405 for other methods.

A payload is the one read whose cost grows with the whole graph, and CORS only stops a foreign page from *reading* the answer, not the server from *building* it. So, before building:
- A request marked `Sec-Fetch-Site: cross-site` is refused with 403. An `<img>` or no-cors fetch sends no `Origin`, but modern browsers still send this header.
- A request whose `Origin` the allow-list refuses is refused with 403.
- Both checks are skipped under the explicit `GRAPHOS_SERVE_ALLOWED_ORIGINS=*` opt-in, which already opens every read.
- One build at a time: a process-wide slot (`payloadGate`) is held while a payload is built and sent. A request arriving meanwhile gets 503 with `Retry-After: 5`, so N concurrent requests cost one payload's memory, not N.

Remaining limits, accepted:
- Browsers that send no `Sec-Fetch-Site` (Safari before 16.4, Firefox before 90, Chrome before 76) make a cross-site `<img>`/no-cors GET with neither header, which is served. The single slot keeps memory flat, so the exposure is CPU: a foreign page can keep the slot busy, and legitimate boots then get 503 (the static viewer retries them).
- The slot is held while the answer is sent, so one slow reader holds back every other boot until it finishes.
- An origin listed in `GRAPHOS_SERVE_ALLOWED_ORIGINS` (not `*`) is still cross-site, so this one route refuses it with 403 while other reads echo it. This is deliberate: the payload is served to same-site pages (graphos serve's own viewer) only.

The response is `Cache-Control: no-store`. `graphos serve` loads `graph.json` once at startup, and only `/api/cypher/mutate` replaces the graph it serves; there is no reload on file change. Mutations are rare enough that each request rebuilds the payload rather than caching it (see Risks).

### D4 — Node communities: one mechanism, from the nodes

The payload reads `nodeCommunityId` from the graph's nodes, with `-1` when there is none.
- **Pipeline path:** since #406 the clustering stage hands the export the joined graph, so its nodes already carry their community.
- **Serve path:** the loaded `graph.json` carries the ids on its nodes, and the loader derives the community map from them.

A first version of this change also filled missing ids from the community map. #406 made that redundant on both paths, so it was removed. `PayloadAPISpec` pins `/api/payload` ids against the `graph.json` the server loaded, node for node.

## Risks / Trade-offs

- [A payload just under the cap is large for a browser] → 256 MiB sits well below a browser's JSON string limit. The Studio remains the answer above it.
- [Each request rebuilds the payload] → A page builds it once, at boot, and the build slot serialises concurrent boots. Caching the encoded payload would keep a 60 MB buffer alive for the life of the server and would need invalidation on mutation; it can be added later behind the same route if boots become frequent.
- [Legitimate parallel boots, e.g. two tabs opened together, get 503] → The second page shows the server's message, and a reload after `Retry-After` succeeds. One slot is the conservative default.
