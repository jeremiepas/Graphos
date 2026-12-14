## 1. Payload

- [x] 1.1 `computePayloadFor` (graph, community map, labels, aggregates); `computePayload` delegates to it
- [x] 1.2 Node community ids come from the loaded nodes (as #406 made the export do); `PayloadAPISpec` pins `/api/payload` ids == the served `graph.json` ids

## 2. Endpoint

- [x] 2.1 `defaultPayloadServeCap` (256 MiB), `payloadServable` and `payloadBytesEstimate` (O(n) string-length tally)
- [x] 2.2 `Graphos.Infrastructure.Server.PayloadAPI.handleViewerPayload`: 403 for cross-site / refused origin (unless `*`), 413 with estimate, cap and hint, 503 + `Retry-After` while another build runs, else 200 + `no-store`; all decided before building
- [x] 2.3 Route `GET /api/payload` in `QueryAPI` with `respondRead` (origin policy, Host guard, 405)
- [x] 2.4 `PayloadAPISpec`: payload keys and counts, community ids == graph.json, embedded `graph.html` payload == `/api/payload` for the same build (compositions included), 413 before building, estimate bounds, 403s, 503 while busy, `*` opt-in, 405
- [x] 2.5 Measure memory with 8 concurrent requests on the 300,000-node graph (numbers in the PR)

## 3. Document and docs

- [x] 3.1 Remote-mode head names `graphos-payload-api` = `api/payload` (HTMLSpec)
- [x] 3.2 `docs/reference/cli.md` (serve routes), `docs/reference/html-viewer.md` (remote mode boots; caveat from viewer-navigation replaced), CHANGELOG
- [x] 3.3 Measured: 300,000 nodes / 637,869 edges, 59.5 MB payload in 2.8 s; the static viewer (graphos-studio `viewer-remote-boot`) boots it in 4.7 s with 102 MiB of heap, browser smoke check 23/23
