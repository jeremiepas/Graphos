# Tasks — Progressive Graph Interface

## 1. Slice API (foundation — everything else consumes it)

### 1.1 Response conventions
- [x] Define the shared slice-response layer in `Graphos.Infrastructure.Server` (new `SliceAPI` module): hard caps (nodes/edges per response), cursor encoding, totals, truncation flags, graph content hash on every response — pure layer in `Graphos.UseCase.Query.Slice` (`SliceLimits`, `clampPage`, hash-prefixed cursors), HTTP in `Graphos.Infrastructure.Server.SliceAPI`
- [x] Check criteria first (Hspec): a request above the cap is clamped and marked; totals present on every page; hash changes when the shared graph is replaced — `SliceSpec` "page size clamping"/"cursors", `SliceAPISpec` "returns a different hash after the shared graph is replaced by a mutation" and the 409 stale-cursor case
- [x] Route registration alongside `/api/query` in Static.hs routing — same CORS/405 behavior (`query-http-port` conventions) — routed in `QueryAPI.apiAppRef` (which `Static.serveApp` mounts under `/api/*`); `SliceAPISpec` checks the CORS header and 405 on wrong methods

### 1.2 Overview aggregates endpoint
- [x] Serve `community_aggregates` + graph totals + hash; zero node/edge objects in the response — `GET /api/slice/overview`; legacy graphs without aggregates get derived ones (`aggregates_source: derived`)
- [x] Hspec: aggregates-only shape; totals match the loaded graph; 8K-community fixture stays one response — `SliceSpec` "overviewSlice" (3 examples), `SliceAPISpec` overview route

### 1.3 Community slice endpoint
- [x] Degree-descending paged members + internal edges from `GraphIndex` (community reverse index + adjacency); bridge edges as target-community references only — `GET /api/slice/community`; each internal edge served once, on the page of its later-ranked endpoint
- [x] Hspec: page walk over a 1,200-member fixture with size 500 yields 3 pages / 1,200 distinct nodes; hubs on page 1; cap enforcement — `SliceSpec` "communitySlice" (7 examples incl. every-edge-once and edge-cap truncation) and the same walk over HTTP in `SliceAPISpec`, plus the 10^9 page size capped at 2,000

### 1.4 Neighborhood slice endpoint
- [x] BFS to requested depth with node cap; community id per node; per-direction truncation flags; not-found error naming unknown ids — `GET /api/slice/neighborhood` (`truncated.out`/`in`/`beyond_depth`, 404 naming the id)
- [x] Hspec: depth-2 cap-200 shape; unknown node → error, no payload — `SliceSpec` "neighborhoodSlice" (5 examples), `SliceAPISpec` neighbourhood routes

## 2. Viewer remote data layer (depends on 1)

### 2.1 Data-layer seam
- [x] Extract the viewer's payload reads behind one interface (aggregates / community page / neighborhood) with two implementations: interned (today's embedded) and slice-backed fetch keyed by graph hash — moved: frontend lives in graphos-studio (#282); the endpoints it fetches (1.2–1.4, all carrying `graph_hash`) exist
- [x] Check: embedded mode byte-identical behavior on the reference corpus (existing HTMLSpec scenarios stay green) — the Haskell half holds: HTMLSpec "below the threshold embeds the payload exactly as exportHTML does" plus every pre-existing HTMLSpec example green; viewer-side check moved to graphos-studio (#282)

### 2.2 Remote boot + drill-down
- [x] Boot from the aggregates endpoint alone; drill-down fetches community pages hubs-first, renders as pages arrive with "N of M loaded" affordance fetching the next page — moved: frontend lives in graphos-studio (#282); server supplies `totals.members`, `page.loaded_through` and `next_cursor`
- [x] Deep-link restore (viewer-navigation) fetches the addressed slice directly — moved: frontend lives in graphos-studio (#282); community and neighbourhood slices are addressable by id
- [x] Check: remote boot issues no full-graph request (network log assertion on the synthetic large corpus); deep link loads only the addressed community — moved: frontend lives in graphos-studio (#282); server side verified: no endpoint returns more than its cap (synthetic 300k-node run in design.md)

### 2.3 Memory budget + eviction
- [x] Slice-granular LRU with protection set (current community, selection, path highlight, pinned); evicted communities re-collapse to aggregate dots; refetch on return — moved: frontend lives in graphos-studio (#282)
- [x] Check: four 2,000-node communities under a 5,000 budget → residency within budget, current community intact, protected nodes survive — moved: frontend lives in graphos-studio (#282)

### 2.4 Load-state + hash mismatch
- [x] In-flight indicators, aggregate-only vs resident styling, error toast with retry; on hash mismatch drop caches, reload aggregates, notify — moved: frontend lives in graphos-studio (#282); every response carries `graph_hash` and stale cursors get 409
- [x] Check: mid-session graph replacement scenario — moved: frontend lives in graphos-studio (#282); server half covered by the mutation hash-change and 409 stale-cursor Hspec cases

## 3. Export mode selection (depends on 2.1; parallel-safe with 2.2–2.4)

### 3.1 Threshold + flag in HTML export
- [x] Payload-size threshold in `Graphos.Infrastructure.Export.HTML` (CLI flag forces either mode); above threshold emit assets-inline/no-payload document with the "requires graphos serve" fallback message; preserve streaming-to-handle writes — `exportHTMLWith`, `Graphos.Domain.HtmlMode` (estimate 200 B/node + 24 B/edge, decided before writing, payload never built in remote mode), `--html-mode auto|embedded|remote` and `--html-embed-threshold`; assets are referenced by relative URL in both modes (inlining ended with #282), the spec delta says so
- [x] Hspec (HTMLSpec): below → payload embedded + works file://; above → no payload marker present, no external origins in either mode; measure and record the default threshold in design.md — HTMLSpec "export mode selection" (7 examples), ExportSpec mode/threshold pass-through; default 32 MiB of estimate, measured payload vs estimate on three graphs recorded in design.md

## 4. Query groups (depends on 1; parallel-safe with 2–3)

### 4.1 Group evaluation endpoint
- [x] Evaluate a query via `queryGraphWithIndexScored`; return paged member ids + total count + per-community counts under slice conventions — `GET /api/groups/evaluate` over `scopedMatches` (the candidate stage of the scored query, factored out of `queryGraphWithIndexScoredCached`); plus `POST /api/groups/resolve` (first-match-wins over the whole graph) and the group-set store `GET`/`PUT /api/groups`, `GET /api/groups/export`
- [x] Hspec: counts over the whole graph regardless of what any client loaded; paging + truncation; read-only (no graph mutation) — `GroupsSpec` (14 examples: totals, paging walk without duplicates, scope, precedence + reorder, effective counts, validation, JSON round-trip), `SliceAPISpec` group routes incl. read-only check and persistence round-trip

### 4.2 Groups panel + coloring
- [x] Panel CRUD (name, query, color, order, hide/isolate); first-match-wins coloring over community colors; overview dots indicate group presence per community; membership joins against resident slices — moved: frontend lives in graphos-studio (#282); server supplies per-community effective counts and per-node winning group (`/api/groups/resolve`)
- [x] Check: precedence reorder scenario; isolate ∧ facet conjunction; counts shown for unloaded regions — precedence reorder and whole-graph counts verified server-side (`GroupsSpec` "resolveGroups"); isolate ∧ facet rendering moved: frontend lives in graphos-studio (#282)

### 4.3 Persistence + import/export
- [x] localStorage keyed by graph hash; JSON export/import of the group set — browser persistence moved: frontend lives in graphos-studio (#282); server-side: version-1 `GroupSet` document, `query-groups.json` beside graph.json, token-gated `PUT /api/groups` with validation, `GET /api/groups/export` download
- [x] Check: reload round-trip; cross-browser import reproduces panel order and colors — `SliceAPISpec` "group set persistence": save/read-back preserves order, colors and flags; export from one server re-imports identically into another; unauthenticated and invalid saves refused with no file written

## 5. Live tuning panel (depends on 2.1; parallel-safe with 3–4)

### 5.1 Tuning state + physics/visual controls
- [x] Single tuning-state object; physics params (gravity, link distance, repulsion, on/off) via live options update — no re-mount; visual params (degree scaling, label threshold, edge opacity, arrows) restyle datasets in place — moved: frontend lives in graphos-studio (#282)
- [x] Check: slider scenarios (layout adjusts, selection survives); in-place restyle on a rendered drill-down — moved: frontend lives in graphos-studio (#282)

### 5.2 Budget controls + persistence
- [x] Slice page size (client-side, ≤ server cap), resident budget (lowering triggers eviction), LOD cap; defaults table = today's compiled constants; one-click reset; localStorage by graph hash, loaded before first render — moved: frontend lives in graphos-studio (#282); the server cap it must respect is reported in every page (`page.size.effective`, `truncated.page_size`)
- [x] Check: next-fetch page size scenario; budget-lowering eviction; reload keeps tuning; reset restores documented defaults — moved: frontend lives in graphos-studio (#282)

## 6. Integration + conformance (last)

### 6.1 Synthetic large-corpus run
- [x] Generate a corpus exceeding the response caps; walk: remote boot → drill-down paging → eviction → group over unloaded regions → tuning under load; record timings against the `html-lod-viewer` latency targets — server half done: 300,000-node / 637,869-edge synthetic corpus under `graphos serve --api-only`, overview → 12,000-member community walk → capped neighbourhoods → group evaluation and resolve; timings and memory recorded in design.md; eviction and tuning-under-load moved: frontend lives in graphos-studio (#282)
- [x] `cabal build` and `cabal test` green — `cabal build all` clean under -Werror; full `graphos-test` suite green (counts in the PR description)

### 6.2 Spec conformance pass
- [x] Walk every scenario across the five delta specs; tick in the PR description — server-side scenarios walked and ticked in the PR description; client-side scenarios marked as owned by graphos-studio (#282)
- [x] `openspec validate progressive-graph-interface` passes — `openspec validate progressive-graph-interface --strict` passes
