# Tasks — Viewer Navigation

> Implementation note: since `split-graphos-studio` (#282), `assets/viewer/viewer.js`
> and `viewer.css` live in the graphos-studio repository. The viewer code and its
> tests land there (jeremiepas/graphos-studio#41); this repository carries the
> `graph.html` mount points, the HTMLSpec checks, the Lean model and the docs.
>
> Remote mode: a remote-mode `graph.html` (payload above the 32 MiB embed
> threshold) boots under `graphos serve` from `api/payload` (change
> `viewer-remote-payload`, jeremiepas/graphos-studio#44), so the navigation
> works there too; opened from `file://` it says to use `graphos serve`.

## 1. Hash codec + restore precedence (foundation)

### 1.1 State ↔ hash codec
- [x] Define the encode/decode pair in `assets/viewer/viewer.js` for `{depth, selection, hops, facets}` (exclude `searchResults`)
- [x] Check criteria first: decode(encode(s)) round-trips for Overview, community-only, community+node, with and without facets; malformed hash decodes to `null`, never throws
- [x] Guard hash length the same way sessionStorage guards 4 KB; on overflow keep depth+selection, drop facets from the URL

### 1.2 Restore precedence on load
- [x] Load order: hash → sessionStorage → `initialState()`, reusing the existing stale-reference check (unknown node/community → Overview) for both sources
- [x] Check: opening a deep link in a fresh tab restores position on `graphos serve` AND on `file://` with zero network requests (spec scenarios "Deep link restores position", "Works on file://", "Stale deep link degrades to Overview")

### 1.3 Write hash on dispatch
- [x] Update the hash from `applyState` so every mutation path is covered once
- [x] Check: after drill-down + node select, copying the URL into a new tab reproduces the view (scenario "URL reflects navigation")

## 2. History integration (depends on 1)

### 2.1 Push/replace split
- [x] Route `SET_DEPTH`/`SET_SELECTION` through history-pushing navigation; `SET_FACETS`/`TOGGLE_FACET`/`SET_HOPS` replace the current entry
- [x] Handle hashchange/popstate by feeding the decoded state through the same restore path as load — one code path for external positions
- [x] Check: Overview → community → node, then Back twice lands on community then Overview without page unload; Forward re-selects the node (scenarios "Back returns…", "Forward replays…"); four facet toggles then Back skips all of them (scenario "Facet toggles do not pollute history")

### 2.2 On-screen back/forward controls
- [x] Add toolbar back/forward buttons mirroring browser history, disabled at the ends
- [x] Add the buttons' classes to `assets/viewer/viewer.css`
- [x] Check: back control disabled on fresh load, enabled after first drill-down (scenario "On-screen controls mirror history")

## 3. Breadcrumb (depends on 1; parallel-safe with 2)

### 3.1 Trail derivation + render
- [x] Derive up to three segments (Overview ▸ community label ▸ node label) from state + community aggregates; label falls back to community id; render into a dedicated container; last segment not a link; ellipsis + title on overflow
- [x] Ancestor clicks dispatch normal navigation (inherits history/URL behavior from 2)
- [x] Mount point added in `Graphos.Infrastructure.Export.HTML` if the shell lacks a container (`viewerNavBar`, `viewerPathPanel`, `viewerHelpOverlay`)
- [x] Check: trail matches spec scenario "Trail reflects drill-down"; clicking the community segment clears selection and is Back-able; trail correct immediately after deep-link restore

## 4. Keyboard map (parallel-safe with 2–3)

### 4.1 Declarative shortcut table + handler
- [x] Single table: key, inert-while-typing guard, action, description; one document-level keydown handler; leave vis-network's own keyboard pan/zoom untouched; migrate the existing Escape-in-search binding into the table
- [x] Shortcuts: focus-search, Escape hierarchy (panel → up level → clear search highlight), fit view, help overlay
- [x] Check: search shortcut focuses input without typing the key; Escape twice from open panel = panel closed then Overview; bound keys typed in inputs insert normally (spec scenarios 1–3 of the keyboard requirement)

### 4.2 Help overlay
- [x] Overlay rendered from the shortcut table; closes on Escape or outside click; CSS classes covered in viewer.css
- [x] Check: overlay lists every table entry; Escape closes only the overlay (scenario "Help overlay lists bindings")

## 5. Shortest path (depends on 1; parallel-safe with 2–4)

### 5.1 Adjacency index + BFS
- [x] Build the undirected adjacency index once at load; BFS shortest path between two node ids; check criteria first: known 3-hop fixture path found exactly, disconnected pair returns no-path, endpoint==endpoint returns trivial path
- [x] If load-time indexing is too costly on the reference corpus, build lazily on first path request and record the latency in the change notes — not needed: the path search reuses the undirected `adjMap` viewer.js already builds once at load for the Custom depth, so no new index is built

### 5.2 Panel affordances + path view
- [x] "Path from here"/"path to here" actions on the node detail panel writing endpoints into viewer state; on both set, run BFS and render via `highlightSubgraph` with path members exempt from facet filtering; summary shows endpoints + hop count; single clear action restores prior depth/selection/facets via `resetHighlight`
- [x] No-path case: explicit message, current highlighting untouched
- [x] Cross-community case: path nodes render even when outside the current drill-down scope
- [x] Check: the four spec scenarios of the path requirement pass — in the node suite (graphos-studio `tests/viewer/navigation.test.mjs`, Lean fixture graph) for all four, and in headless Chromium (`tests/viewer/browser-smoke.mjs`) for found / cross-community / clear on a 3,478-node graph of `src/Graphos/Infrastructure`, over `graphos serve` and `file://`; not run on the 91 MB reference corpus

## 6. Structural tests + validation (last; depends on all)

### 6.1 HTMLSpec extensions
- [x] Extend `tests/Graphos/Infrastructure/Export/HTMLSpec.hs`: breadcrumb + overlay mount points present in the emitted document; new viewer.js classes covered by viewer.css (existing cross-check picks these up); exactly one shortcut-table definition; no external references introduced
- [x] `cabal build` green (assets embed, `-Werror` dev flag), `cabal test` green

### 6.2 Spec conformance pass
- [x] Walk every scenario of `viewer-navigation/spec.md` on `graphos serve` and one `file://` open; tick each scenario in the PR description — walked by `browser-smoke.mjs` (headless Chromium over the DevTools protocol) in both modes; "Stale deep link" and "No path exists" are covered by the node suite only
- [x] `openspec change validate viewer-navigation` passes

### 6.3 Formal model stays green
- [x] If implementation deviates from the modeled semantics (action classification, escape order, restore precedence, path checking), update `lean/` to match and keep `lake build` green — the model is the reference for the dispatcher's navigation semantics (Escape now clears a non-empty text field before walking the hierarchy: `UIState.inputHasText`, `escape_clears_input_first`, `escape_hierarchy`; Full/Custom depths and the history index noted in `lean/README.md`)
- [x] `cd lean && lake build` (or `nix shell nixpkgs#lean4 -c lake build`) passes with no `sorry`
