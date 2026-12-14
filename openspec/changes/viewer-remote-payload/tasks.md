## 1. Payload

- [x] 1.1 `computePayloadFor` (graph, community map, labels, aggregates); `computePayload` delegates to it
- [x] 1.2 A node without a community id takes the one the community map gives it (HTMLSpec case)

## 2. Endpoint

- [x] 2.1 `defaultPayloadServeCap` (256 MiB) and `payloadServable` in `Graphos.Domain.HtmlMode`
- [x] 2.2 `Graphos.Infrastructure.Server.PayloadAPI.handleViewerPayload`: 200 + `no-store`, or 413 with estimate, cap and hint before building
- [x] 2.3 Route `GET /api/payload` in `QueryAPI` with `respondRead` (origin policy, Host guard, 405)
- [x] 2.4 `PayloadAPISpec`: payload keys and counts, community fallback, 413, origin echo and 405

## 3. Document and docs

- [x] 3.1 Remote-mode head names `graphos-payload-api` = `api/payload` (HTMLSpec)
- [x] 3.2 `docs/reference/cli.md` (serve routes) and CHANGELOG
- [x] 3.3 Measured: 300,000 nodes / 637,869 edges, 59.5 MB payload in 2.8 s; the static viewer (graphos-studio `viewer-remote-boot`) boots it in 4.7 s with 102 MiB of heap, browser smoke check 23/23
