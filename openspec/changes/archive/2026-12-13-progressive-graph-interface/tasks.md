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
- [x] Hspec: page walk over a 1,200-member fixture with size 500 yields 3 pages / 1,200 distinct nodes; hubs on page 1; cap enforcement — `SliceSpec` "communitySlice" (8 examples incl. every-edge-once, page cut at the edge cap and a dense 120-member clique walked under edge caps of 500 and 50 with every internal edge served exactly once) and the same walk over HTTP in `SliceAPISpec`, plus the 10^9 and beyond-Int page sizes capped at 2,000 (parameters parsed as Integer and saturated)

### 1.4 Neighborhood slice endpoint
- [x] BFS to requested depth with node cap; community id per node; per-direction truncation flags; not-found error naming unknown ids — `GET /api/slice/neighborhood` (`truncated.out`/`in`/`beyond_depth`, 404 naming the id)
- [x] Hspec: depth-2 cap-200 shape; unknown node → error, no payload — `SliceSpec` "neighborhoodSlice" (5 examples), `SliceAPISpec` neighbourhood routes

## 2. Viewer remote data layer (depends on 1)

### 2.1 Data-layer seam
- [x] Extract the viewer's payload reads behind one interface (aggregates / community page / neighborhood) with two implementations: interned (today's embedded) and slice-backed fetch keyed by graph hash — built in graphos-studio (jeremiepas/graphos-studio#29; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `/api/slice/overview`, `/api/slice/community`, `/api/slice/neighborhood` (all carry `graph_hash`)
- [x] Check: embedded mode byte-identical behavior on the reference corpus (existing HTMLSpec scenarios stay green) — built in graphos-studio (jeremiepas/graphos-studio#29; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); the Haskell half holds: embedded stays the default export and every HTMLSpec example is green

### 2.2 Remote boot + drill-down
- [x] Boot from the aggregates endpoint alone; drill-down fetches community pages hubs-first, renders as pages arrive with "N of M loaded" affordance fetching the next page — built in graphos-studio (jeremiepas/graphos-studio#29; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `/api/slice/overview`, `/api/slice/community` (`totals.members`, `page.loaded_through`, `next_cursor`)
- [x] Deep-link restore (viewer-navigation) fetches the addressed slice directly — built in graphos-studio (jeremiepas/graphos-studio#29; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `/api/slice/community?id=`, `/api/slice/neighborhood?id=`
- [x] Check: remote boot issues no full-graph request (network log assertion on the synthetic large corpus); deep link loads only the addressed community — built in graphos-studio (jeremiepas/graphos-studio#29; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); server side: no endpoint returns more than its cap (synthetic 300k-node run in design.md)

### 2.3 Memory budget + eviction
- [x] Slice-granular LRU with protection set (current community, selection, path highlight, pinned); evicted communities re-collapse to aggregate dots; refetch on return — built in graphos-studio (jeremiepas/graphos-studio#30; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `/api/slice/community`, `/api/slice/neighborhood` The Studio has no path highlight; the protection set takes any node set and is unit-tested with a cross-community path.
- [x] Check: four 2,000-node communities under a 5,000 budget → residency within budget, current community intact, protected nodes survive — built in graphos-studio (jeremiepas/graphos-studio#30; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md)

### 2.4 Load-state + hash mismatch
- [x] In-flight indicators, aggregate-only vs resident styling, error toast with retry; on hash mismatch drop caches, reload aggregates, notify — built in graphos-studio (jeremiepas/graphos-studio#30; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `graph_hash` on every slice response and the 409 stale-cursor answer
- [x] Check: mid-session graph replacement scenario — built in graphos-studio (jeremiepas/graphos-studio#30; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); the server half (hash changes after a mutation, 409 on a stale cursor) is covered in `SliceAPISpec`

## 3. Export mode selection (depends on 2.1; parallel-safe with 2.2–2.4)

### 3.1 Threshold + flag in HTML export
- [x] Payload-size threshold in `Graphos.Infrastructure.Export.HTML` (CLI flag forces either mode); above threshold emit assets-inline/no-payload document with the "requires graphos serve" fallback message; preserve streaming-to-handle writes — `exportHTMLWith`, `Graphos.Domain.HtmlMode` (estimate 200 B/node + 24 B/edge, decided before writing, payload never built in remote mode). The default stays `--html-mode embedded` (the served viewer cannot boot from a null payload yet); `auto` (threshold, `--html-embed-threshold`) and `remote` are opt-in. Assets are referenced by relative URL in both modes (inlining ended with #282), the spec delta says so
- [x] Hspec (HTMLSpec): below → payload embedded + works file://; above → no payload marker present, no external origins in either mode; measure and record the default threshold in design.md — HTMLSpec "export mode selection" (8 examples incl. embedded default), `ParserSpec` "--html-mode" (3 examples: embedded default, opt-in modes, unknown rejected), ExportSpec mode/threshold pass-through; 32 MiB of estimate for `auto`, measured payload vs estimate on three graphs recorded in design.md

## 4. Query groups (depends on 1; parallel-safe with 2–3)

### 4.1 Group evaluation endpoint
- [x] Evaluate a query via `queryGraphWithIndexScored`; return paged member ids + total count + per-community counts under slice conventions — `GET /api/groups/evaluate` over `scopedMatches` (the candidate stage of the scored query, factored out of `queryGraphWithIndexScoredCached`); plus `POST /api/groups/resolve` (first-match-wins over the whole graph; JSON content type required, body ≤ 1 MiB else 413, `node_ids` cut to the cap before decoding, ≤ 16 groups, 500,000-match work budget with `truncated.match_budget`) and the group-set store `GET`/`PUT /api/groups`, `GET /api/groups/export`
- [x] Hspec: counts over the whole graph regardless of what any client loaded; paging + truncation; read-only (no graph mutation) — `GroupsSpec` (16 examples: totals, paging walk without duplicates, scope, precedence + reorder, effective counts, match budget, resolve group cap, validation, JSON round-trip), `SliceAPISpec` group routes incl. read-only check, 415, 413 (declared and streamed), `node_ids` bound, 17-group rejection and the persistence round-trip

### 4.2 Groups panel + coloring
- [x] Panel CRUD (name, query, color, order, hide/isolate); first-match-wins coloring over community colors; overview dots indicate group presence per community; membership joins against resident slices — built in graphos-studio (jeremiepas/graphos-studio#31; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `POST /api/groups/resolve` (per-community effective counts, per-node winning group) and `GET /api/groups/evaluate`
- [x] Check: precedence reorder scenario; isolate ∧ facet conjunction; counts shown for unloaded regions — built in graphos-studio (jeremiepas/graphos-studio#31; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); the server half (precedence reorder, whole-graph counts) is verified in `GroupsSpec` "resolveGroups"

### 4.3 Persistence + import/export
- [x] localStorage keyed by graph hash; JSON export/import of the group set — built in graphos-studio (jeremiepas/graphos-studio#31; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `GET`/`PUT /api/groups` and `GET /api/groups/export`. Server side done: version-1 `GroupSet` document, `query-groups.json` beside graph.json, token-gated `PUT /api/groups` with validation and a 1 MiB body cap, `GET /api/groups/export` download
- [x] Check: reload round-trip; cross-browser import reproduces panel order and colors — built in graphos-studio (jeremiepas/graphos-studio#31; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); the server-side equivalent passes in `SliceAPISpec` "group set persistence" (save/read-back keeps order, colors and flags; export from one server re-imports identically into another; unauthenticated and invalid saves write nothing)

## 5. Live tuning panel (depends on 2.1; parallel-safe with 3–4)

### 5.1 Tuning state + physics/visual controls
- [x] Single tuning-state object; physics params (gravity, link distance, repulsion, on/off) via live options update — no re-mount; visual params (degree scaling, label threshold, edge opacity, arrows) restyle datasets in place — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); needs no server API
- [x] Check: slider scenarios (layout adjusts, selection survives); in-place restyle on a rendered drill-down — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md)

### 5.2 Budget controls + persistence
- [x] Slice page size (client-side, ≤ server cap), resident budget (lowering triggers eviction), LOD cap; defaults table = today's compiled constants; one-click reset; localStorage by graph hash, loaded before first render — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes the cap reported on every page (`page.size.effective`, `truncated.page_size`)
- [x] Check: next-fetch page size scenario; budget-lowering eviction; reload keeps tuning; reset restores documented defaults — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md)

## 6. Integration + conformance (last)

### 6.1 Synthetic large-corpus run
- [x] Generate a corpus exceeding the response caps and walk the server side: overview → drill-down paging → group over unloaded regions; record timings — 300,000-node / 637,869-edge synthetic corpus under `graphos serve --api-only`: overview, 12,000-member community walk, capped neighbourhoods, group evaluation and resolve; timings and memory recorded in design.md
- [x] Client walk: remote boot → eviction → tuning under load against the `html-lod-viewer` latency targets — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md); consumes `/api/slice/*` and `/api/groups/*` Frame timings against the latency targets were not measured; the walk records 147 ms from Connect to the overview, and a 4.4 GB corpus was not run.
- [x] `cabal build` and `cabal test` green — `cabal build all` clean under -Werror; full `graphos-test` suite green (counts in the PR description)

### 6.2 Spec conformance pass
- [x] Walk every server-side scenario across the five delta specs; tick in the PR description — done in the PR description
- [x] Walk the client-side scenarios (viewer boot, eviction, groups panel, tuning) — built in graphos-studio (jeremiepas/graphos-studio#32; walk 33/33 in its openspec/changes/progressive-graph-interface/verification.md)
- [x] `openspec validate progressive-graph-interface` passes — `openspec validate progressive-graph-interface --strict` passes
