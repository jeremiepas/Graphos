# Design — Progressive Graph Interface

## Context

Three constraints shape everything: (1) target graphs reach 4.4 GB of `graph.json`, so
neither the wire nor the browser may ever see the whole payload; (2) `graphos serve` already
holds one shared in-memory graph behind an `IORef` with a `GraphIndex` built for 500k+ nodes
(inverted label index, community reverse index, precomputed adjacency); (3) the viewer
already has a two-phase LOD model whose overview renders purely from `community_aggregates`.
The change is Infrastructure-only: new server routes (Infrastructure.Server), export mode
selection (Infrastructure.Export.HTML), and viewer asset work — group evaluation reuses the
existing UseCase.Query scoring; Domain is untouched.

## Decision 1 — Slice the in-memory graph; keep server storage out of scope

### Choice

The slice API reads from the existing shared load (`SharedLoadRef` + `GraphIndex`). Bounding
happens at the response layer: hard caps, cursors, totals, explicit truncation. Server RAM
stays the current model.

### Alternatives considered

| Alternative | Rejected because |
|---|---|
| On-disk indexed store (SQLite/offset index) read per request | Solves a different problem (server RAM) at much higher cost; `GraphIndex` already answers slice queries in O(k); becomes the natural *follow-up* change if deployments hit RAM limits — the API contract designed here would not change |
| Streaming the full `graph.json` to the client progressively | The browser still ends up holding the graph; 4.4 GB of vis-network DataSet is unrunnable regardless of arrival order |
| Pre-sharding graph.json into per-community files at export | Duplicates data on disk, breaks single-source-of-truth `graphos-out/` contract, and cannot serve neighborhood or group queries that cross shards |

## Decision 2 — Dual-mode viewer selected at export by payload threshold

### Choice

One `graph.html`, two data layers behind one interface: embedded (today's interned payload)
below the threshold, slice-backed above it. Mode is baked at export (flag-overridable); the
viewer code is shared.

### Alternatives considered

| Alternative | Rejected because |
|---|---|
| Always remote | Kills the `file://` self-contained document that `html-lod-viewer` guarantees and small-graph users rely on |
| A separate large-graph page | Two viewers to keep in sync; `html-viewer-assets` exists precisely because viewer duplication rotted before |
| Runtime auto-detection (try embed, fall back) | An above-threshold document with an embedded payload is exactly the failure we are removing; detection must happen before emission |

The data-layer interface (get aggregates / get community page / get neighborhood) is the seam:
facets, detail panel, navigation and groups consume it identically in both modes.

## Decision 3 — Slice granularity: community pages + neighborhoods, hubs first

Communities are the natural loading unit — the LOD model already collapses to community dots,
so "not loaded" has an honest visual (the dot with aggregate data). Degree-descending paging
makes the first page the most informative view of a large community. Neighborhood slices
cover cross-community needs (selection detail, path rendering, expansion) without pulling
whole foreign communities.

Alternative considered: viewport/spatial tiles (load what's on screen). Rejected — requires a
precomputed global layout for 1M+ nodes (its own project), and fights the LOD model instead
of extending it.

## Decision 4 — Groups evaluate server-side on the query engine, Obsidian precedence

Group queries run through `queryGraphWithIndexScored` (same language as the search box — one
language to learn, any expressible search is a group). Server evaluation is the only correct
option in remote mode: client-side evaluation over resident slices would silently miss every
unloaded match and report wrong counts. First-match-wins panel order replicates Obsidian's
semantics; per-community match counts let the *overview* show where a group lives before
anything is loaded — that is the "find node groups" experience at 4.4 GB.

Alternative considered: Cypher for group definitions. Rejected — heavier surface for users,
and the scored query engine already handles the fuzzy "find this cohort" intent groups exist
for.

## Decision 5 — Tuning applies through the live options path; persistence per graph hash

Tuning writes to one state object applied via the running network's options/dataset updates —
never a canvas re-mount (the `html-lod-viewer` latency targets stay authoritative). Defaults
equal today's compiled constants, making the whole capability additive for users who never
open the panel. Persistence for both tuning and groups is localStorage keyed by graph hash:
per-corpus, survives reload, and deliberately not in the `viewer-navigation` URL hash (group
sets and tuning are too large; deep links should address *positions*, not preferences —
import/export covers sharing).

Alternative considered: server-side persistence under `graphos-out/`. Originally deferred
(adds write endpoints to a read-only server); adopted for groups during implementation as a
complement to localStorage, not a replacement: the frontend moved to `graphos-studio`
(#282), so the server is the only place a group set can be versioned with the corpus. It is
one file (`query-groups.json` beside `graph.json`), one token-gated `PUT`, and the same
version-1 document as export/import. Tuning stays browser-only.

## Verification strategy

- `cabal build` — asset embedding (`html-viewer-assets`) and `-Werror` hold; export mode
  selection compiles into the HTML module.
- `cabal test` — Hspec on the slice endpoints (caps enforced, cursors complete, totals
  present, truncation flags, unknown-node error, hash tracking), group evaluation (counts,
  paging, per-community rollup), and export threshold (below → payload embedded, above → no
  payload, both → no external origins) extending
  `tests/Graphos/Infrastructure/Export/HTMLSpec.hs` structural checks.
- Scenario verification on the reference corpus via `graphos serve`, plus one synthetic
  large corpus (≥ the response caps) to exercise paging, eviction, group counts over
  unloaded regions, and the remote-mode boot path end to end.

## Implementation record (Haskell side)

- **Split.** The viewer, tuning panel and groups panel live in `graphos-studio` since #282;
  this repository implements the endpoints, the group document/store and the export mode.
  Pure slice and group logic sits in `Graphos.UseCase.Query.Slice` / `.Groups` (reusing
  `scopedMatches`, the candidate stage factored out of `queryGraphWithIndexScoredCached`);
  `Graphos.Infrastructure.Server.SliceAPI` is the HTTP layer, routed from `QueryAPI`.
- **Hard caps** (`defaultSliceLimits`): community page default 500 / cap 2,000 nodes; 20,000
  edge or bridge entries per response; neighbourhood depth default 1 / cap 3, nodes default
  200 / cap 2,000; group member page default 1,000 / cap 5,000 (also the cap on node ids per
  resolve); 64 groups per set.
- **Cost per request.** Community page: O(M log M + E_M) for a community of M members (rank
  by degree, then keyed edge lookups); neighbourhood: bounded by the adjacency of returned
  nodes, scan stops once both direction flags are known; groups: O(matches). Nothing is
  proportional to the graph. Degree is the forward + backward adjacency size of the served
  graph, so mutations are reflected.
- **Cursors** are `<graph-hash prefix>:<offset>`; a cursor from a replaced graph gets 409.
- **Group membership** is the scored query's candidate set (any term matches, optional
  path-glob scope), not the BFS-expanded `/api/query` answer — a traversal neighbourhood
  would make counts depend on budget and seeds, which is wrong for "colour this cohort".
- **Default mode stays embedded.** The viewer served from `graphos-studio` reads
  `_payloadData` at top level and has no remote client yet, so `--html-mode` defaults to
  `embedded` (and the legacy `exportHTML` is embedded); `auto` and `remote` are opt-in until
  that client ships.
- **Resolve bounds.** `POST /api/groups/resolve` requires `application/json` (no simple
  cross-site form post), reads at most 1 MiB (413 beyond, checked on Content-Length and on
  the running total), cuts `node_ids` to 5,001 entries at the JSON-value level before
  decoding, accepts at most 16 groups, and stops evaluating at 500,000 cumulative matches.
  `PUT /api/groups` shares the 1 MiB cap. Numeric query parameters are parsed as `Integer`
  and saturated, so oversized values report `capped` instead of wrapping.
- **Edge cap on community pages** ends the page at the member where the cap is reached; a
  member whose own earlier-ranked edges exceed the cap is split with a three-field cursor
  (`hash:offset:edge-skip`), so the walk never drops an internal edge.
- **Export threshold** (for `--html-mode auto`). Decided from `estimatePayloadBytes = 200 B × nodes + 24 B × edges`
  (the html-lod-viewer budget figures), before writing, so a remote-mode export never builds
  the payload. Default `--html-embed-threshold` = 32 MiB of estimate. Measured payload vs
  estimate: Graphos repository graph (23,253 nodes / 82,854 edges) 6.29 MB vs 6.64 MB;
  langgraph (1,368 / 1,457) 334 KB vs 309 KB; synthetic 300k-node corpus (300,000 / 637,869)
  59.5 MB vs 75.3 MB. The budget's 104,101-node reference corpus estimates to 23.7 MB and stays
  embedded; past roughly 135k–150k nodes (1–2 edges per node) an export goes remote. Browser parse time
  was not measured here (viewer in `graphos-studio`); the threshold is a flag, revisit it
  there.
- **Synthetic large-corpus run** (`graphos serve --api-only`, 300,000 nodes, 637,869 edges,
  3,000 communities, one of 12,000 members; resident ≈ 2.9 GB after load, +90 MB across the
  whole session): overview 849 KB in 14–18 ms; community 483 page of 500 in 120–130 ms
  (190 KB), page size 10^9 capped to 2,000 (710 KB, 145 ms); full walk 6 pages of 2,000 →
  12,000 distinct nodes and all 19,909 internal edges once, 1.0 s total; neighbourhood depth
  2 / cap 200 in 5–8 ms, depth 3 / cap 2,000 in 26–39 ms; group `auth token` (108,000 matches,
  1,081 communities) in 275–290 ms; resolve of 3 groups over 57,000 matches each in ~600 ms.

