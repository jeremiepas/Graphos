# Tasks — Research View

## 1. Domain types: ResearchView + ToJSON

### 1.1 Define ResearchView records
- [x] Add `src/Graphos/Domain/Query/Research.hs` with `ResearchView`, `ResearchNode`, `ResearchCommunity`, `ResearchMetadata` records per design Decision 1 — exists on main (`src/Graphos/Domain/Query/Research.hs`)
- [x] Add `ToJSON` instances with field names: `terms`, `nodes` (each with `id`, `label`, `source_file`, `community`, `discovered_by`, `best_score`, `scores`), `edges` (each with `source`, `target`, `type`, `confidence`), `communities` (keyed by id, each with `label`, `composition`, `member_count`), `metadata` (`generated_at`, `graph_hash`, `node_count`, `edge_count`) — exists on main; shape pinned by `tests/Graphos/Domain/Query/ResearchSpec.hs` ("ResearchView ToJSON")
- [x] `composition` serializes as `null` when `gCompositions` absent (legacy graph) — `researchFromLoad` takes compositions from `lrCompositions` (the CLI used to recompute them, so legacy graphs never got `null`); `tests/Graphos/Domain/Query/ResearchSpec.hs` + `tests/Graphos/UseCase/ResearchSpec.hs`
- [x] Hspec: JSON shape matches design; `null` composition on legacy graph; round-trips via Aeson — `tests/Graphos/Domain/Query/ResearchSpec.hs`; round-trip is Value-level (encode . decode . encode stable) since the type is output-only (no FromJSON)

### 1.2 Term color assignment
- [x] Add `assignTermColors :: [Text] -> Map Text HexColor` — deterministic palette (e.g., D3 schemeCategory10) keyed by term — exists on main (`src/Graphos/Domain/HexColor.hs`, 20-colour palette; module now exposed for tests)
- [x] Hspec: same terms → same colors; distinct terms → distinct colors; > 10 terms cycles palette — `tests/Graphos/Domain/Query/ResearchSpec.hs` ("assignTermColors"; cycle checked at palette size + 1 = 21 terms)

## 2. UseCase: buildResearchView (multi-query union + induce)

### 2.1 Implement buildResearchView
- [x] Add `src/Graphos/UseCase/Query/Research.hs` with `buildResearchView :: Graph -> GraphIndex -> Map CommunityId CommunityComposition -> [Text] -> Maybe RefineConfig -> ResearchView` — exists on main; now `buildResearchViewWith :: ResearchOptions -> Graph -> GraphIndex -> CachedFGL -> CommunityMap -> labels -> compositions -> terms -> seeds -> ResearchView`, `researchFromLoad` shared by CLI and HTTP; old `buildResearchView` kept as a default-options wrapper
- [x] Run `queryGraphWithIndexScored` per term with the `--budget` default (2000); thread `RefineConfig` for `--edges` + noise control — per-term query now honours `--budget`/`--max-nodes`/`--path` and applies `refineResponse` exactly like `query --json` (was hard-coded budget 2000, no refine)
- [x] Fold results into `Map NodeId ResearchNode` — accumulate `rnDiscoveredBy` (ordered by input term order), `rnScores` (per-term), keep max as `rnBestScore` — rewritten: the old `Map.insertWith` merge dropped middle terms for nodes matched by 3+ terms; test "attributes every discovering term in input order" in `tests/Graphos/UseCase/ResearchSpec.hs`
- [x] Compute induced edges: `filter (\e -> edgeSource e ∈ unionIds && edgeTarget e ∈ unionIds) (gEdges g)`; apply `refineEdges` for `--edges semantic|all` — original `Edge` records kept (relation, confidence, id); semantic mode also drops self-edges per spec; the target degree for the long-leaf rule is computed from the graph (loaded nodes carry none, which had dropped every `contains` edge); `tests/Graphos/UseCase/ResearchSpec.hs` ("induced edges")
- [x] Collect communities: for each union node, look up its `CommunityId` via `communityOfNode`; group; attach label + composition (or `Nothing`) — labels from `lrCommunityLabels` (fallback "Community N"), community 0 no longer dropped; `tests/Graphos/UseCase/ResearchSpec.hs`
- [x] Build `ResearchMetadata` with `UTCTime` (via `getCurrentTime` in IO wrapper, not the pure function), `gHash`, counts — `buildResearchViewIO` / `researchFromLoadIO`; pure path uses the Unix epoch (was 1928-12-31)
- [x] Hspec: union equals set-union of per-term `qrNodes` ids; single-term equivalence with `query --json` node set; induced edges have both endpoints in union; `discovered_by` attribution is correct (a node matched by two terms has both in the list); empty results (all terms return no matches) → empty nodes + edges, non-empty metadata; `--edges semantic` drops trivia-target edges from induced set — `tests/Graphos/UseCase/ResearchSpec.hs` ("buildResearchView", "induced edges")

### 2.2 Optional --subgraph seed expansion
- [x] Add `expandWithSeeds :: Graph -> GraphIndex -> Set NodeId -> [Text] -> Set NodeId` — runs queries for seed terms, adds matched nodes to union, then 1-hop BFS expansion (`bfsFrom` or `neighbors`) — plus `expandWithSeedsCapped` (≤ 10,000 added neighbours, id order) to bound per-request work
- [x] Integration in `buildResearchView`: when `--subgraph` terms supplied, expand union before inducing edges — `tests/Graphos/UseCase/ResearchSpec.hs` ("--subgraph seed expansion")
- [x] Hspec: `--subgraph` adds nodes never reduces; expanded union includes all 1-hop neighbors of original union; induced edges recomputed on expanded set — `tests/Graphos/UseCase/ResearchSpec.hs`

## 3. HTML rendering: renderResearchHtml

### 3.1 Refactor renderHtml to accept HtmlRenderConfig
- [x] In `src/Graphos/Infrastructure/Export/HTML.hs`: extract the existing `renderHtml` into `renderHtmlConfig :: Graph -> GraphIndex -> Map CommunityId CommunityComposition -> Analysis -> HtmlRenderConfig -> Text` — not applicable: the in-repo graph.html viewer scaffolding was removed in #282 (`exportHTML` only assembles the payload; the viewer lives in graphos-studio), so there is no `renderHtml` scaffolding to parameterise. `renderResearchHtml` is a standalone self-contained exporter instead
- [x] Add `HtmlRenderConfig` record: `hrcNodeColors :: Maybe (NodeId -> HexColor)`, `hrcDiscoveryMeta :: Maybe (NodeId -> [Text])`, `hrcTitle :: Text`, `hrcLegendItems :: [(Text, HexColor)]` — not applicable: the in-repo graph.html viewer scaffolding was removed in #282 (`exportHTML` only assembles the payload; the viewer lives in graphos-studio), so there is no `renderHtml` scaffolding to parameterise. `renderResearchHtml` is a standalone self-contained exporter instead
- [x] Keep existing `renderHtml` as a thin wrapper calling `renderHtmlConfig` with default config (no behavior change for `graph.html`) — not applicable: the in-repo graph.html viewer scaffolding was removed in #282 (`exportHTML` only assembles the payload; the viewer lives in graphos-studio), so there is no `renderHtml` scaffolding to parameterise. `renderResearchHtml` is a standalone self-contained exporter instead
- [x] Hspec: existing `graph.html` rendering unchanged (regression); `renderHtmlConfig` with default config == old `renderHtml` output — not applicable: the in-repo graph.html viewer scaffolding was removed in #282 (`exportHTML` only assembles the payload; the viewer lives in graphos-studio), so there is no `renderHtml` scaffolding to parameterise. `renderResearchHtml` is a standalone self-contained exporter instead; the existing `HTMLSpec` still passes unchanged

### 3.2 Implement renderResearchHtml
- [x] Add `renderResearchHtml :: ResearchView -> Graph -> GraphIndex -> Map CommunityId CommunityComposition -> Text` — exists on main as `renderResearchHtml :: ResearchView -> Text` (standalone); `renderResearchHtmlTitled` adds `--label`; title, terms and detail-panel strings are now HTML-escaped
- [x] Build `inducedGraph :: ResearchView -> Graph` — a `Graph` containing only `rvNodes` (as `gNodes` entries) + `rvEdges` (as `gEdges`) — not needed: the standalone renderer draws `rv.nodes`/`rv.edges` from the embedded JSON (see 3.1)
- [x] Build `HtmlRenderConfig` with: `hrcNodeColors = Just (colorByFirstDiscoveringTerm rv)`, `hrcDiscoveryMeta = Just (\n -> rnDiscoveredBy <$> lookupResearchNode n rv)`, `hrcTitle = "Research View — " <> intercalate ", " (rvTerms rv)`, `hrcLegendItems = map (\t -> (t, termColors ! t)) (rvTerms rv)` — not applicable (see 3.1); the same behaviour — first-discoverer colouring, per-term legend, title — is in `renderResearchHtml`
- [x] Call `renderHtmlConfig inducedGraph idx comps emptyAnalysis cfg` — not applicable (see 3.1)
- [x] Hspec: output is self-contained HTML (single `<html>` block); contains the term legend with one entry per term; contains `<div id="research-detail">` for the detail panel; node hover JS populates detail panel with `discovered_by` and `best_score`; no network calls required for static rendering (vis-network CDN tag is present, matching existing `graph.html`) — `tests/Graphos/Infrastructure/Export/ResearchHTMLSpec.hs`

### 3.3 Detail panel JS
- [x] Add `~30 lines` of JS to the HTML scaffolding: on vis-network `selectNode` event, populate `<div id="research-detail">` with the node's `discovered_by`, `scores`, `best_score`, `source_file`, `community` — exists on main (hover + select populate `#research-detail`); community 0 now shown instead of "—"
- [x] The JS reads from a JSON blob embedded in the HTML (`<script type="application/json" id="research-data">`) keyed by `NodeId` — exists on main (`#research-data`)
- [x] Hspec: HTML contains the embedded JSON blob; blob parses and contains all `rvNodes` keyed by id — `tests/Graphos/Infrastructure/Export/ResearchHTMLSpec.hs` ("embedded research-data blob parses and contains every node id")

## 4. CLI parser: research subcommand

### 4.1 Add research subcommand + flags
- [x] In `src/Graphos/CLI/Parser.hs`: add `researchOpts` with positional `<term>...` (one or more), `--subgraph <term>...` (zero or more), `--terms-file <path>` (optional), `--label <text>` (optional), `--html` (switch, default on), `--json` (switch), common flags (`--graph`, `--budget`, `--label-width`, `--edges`) — `ResearchCmd ResearchArgs CommonQueryOpts`; uniform flags now come from `commonQueryOptsP` (`--budget`/`--label-width` were missing); `--output` added; old `--mode` kept as a hidden no-op
- [x] `--terms-file` reads newline-delimited terms; terms are appended to positional terms (dedup, preserve order) — `resolveResearchTerms` in `src/Graphos/CLI/Research.hs`; blank and `#` lines ignored
- [x] `--label` titles the output HTML and is used in the output filename; defaults to a timestamp (`research-YYYYMMDD-HHMMSS`) — label is the HTML title and, slugged to `[A-Za-z0-9._-]`, the filename suffix; timestamp default format kept as on main (`YYYYMMDDTHHMMSS`)
- [x] Register `research` as a new top-level command (sibling to `query`, `serve`, etc.) — exists on main
- [x] Hspec: parser accepts `research phase work block`; `--help` lists all flags; `--terms-file` with nonexistent path errors clearly; `--subgraph` with no positional terms errors (at least one term required); invalid `--edges` value errors — `tests/Graphos/CLI/ParserSpec.hs` ("research subcommand parsing"); missing terms file is an IO-time error, tested in `tests/Graphos/CLI/ResearchSpec.hs`

## 5. app/Main.hs dispatch + output

### 5.1 Dispatch research command
- [x] In `app/Main.hs`: add case for `Research cmd`; load `graph.json`, build `GraphIndex`, load compositions — dispatch moved into `Graphos.CLI.Research.runResearch`; load failure now exits 1
- [x] Call `buildResearchView` with terms, seeds, `RefineConfig` from `--edges`/`--budget` — via `researchOptionsFromCli`
- [x] If `--json`: emit `ResearchView` as a single JSON document on stdout (no interleaved logs) — `--json` alone prints only JSON and writes no file
- [x] If `--html` (default): write `renderResearchHtml` to `graphos-out/research-<label>.html` — HTML written when no output flag is given (unchanged default) or with `--html`
- [x] If both `--json` and `--html`: write HTML to file and JSON to stdout (or to `graphos-out/research-<label>.json` if `--json-file` is passed — decide: `--json` to stdout, HTML to file, both is fine) — both: JSON to stdout, HTML to file
- [x] Hspec (integration): `graphos research phase work --json` against `graphos-out/graph.json` returns valid `ResearchView` JSON on stdout; `graphos research phase work --html --label test` writes `graphos-out/research-test.html` that opens in a browser — `tests/Graphos/CLI/ResearchSpec.hs` runs `runResearch` on a legacy graph.json written to a temp dir (JSON-only, default HTML, `--json --html --output`, missing terms file); browser check is 7.3

### 5.2 Output filename + path
- [x] Default output dir: `graphos-out/` (respect `--graph` parent dir if graph is elsewhere) — superseded: the default is the config `output:` dir, else `graphos-out/` (multi-source-graphs 2.2), the same directory every other export uses; following the `--graph` parent was not built, `--output <path>` covers a graph kept elsewhere. Spec delta states this rule ("output directory from the config `output:` value, else `graphos-out/`")
- [x] Default filename: `research-<label-or-timestamp>.html` and `.json` — `researchHtmlPath`; JSON goes to stdout, not to a file
- [x] `--output <path>` flag overrides the full path (optional, add if low-cost) — added
- [x] Hspec: default filename contains the label or a timestamp; `--output` overrides — `tests/Graphos/CLI/ResearchSpec.hs` ("researchHtmlPath / researchSlug", runResearch cases)

## 6. HTTP port endpoint (deferred)

### 6.1 Add /api/research
- [x] **Dependency**: waits for `query-http-port` to merge — landed: `src/Graphos/Infrastructure/Server/QueryAPI.hs` is on main
- [x] In `src/Graphos/Infrastructure/Server/QueryAPI.hs`: add `GET /api/research?terms=a,b,c&subgraph=d,e&edges=semantic` returning the same `ResearchView` JSON as CLI `--json` — handler in new `src/Graphos/Infrastructure/Server/ResearchAPI.hs`, one route line in `QueryAPI`; read-only GET, bounded (8 KiB query string, ≤32 terms, ≤16 seeds, ≤200 chars/term, budget/max_nodes ≤20,000, expansion cap), invalid input → 400
- [x] Reuse `buildResearchView`; ensure byte-for-byte parity with CLI `--json` — both call `researchFromLoadIO`; equal except `metadata.generated_at` (a per-run timestamp cannot be byte-equal — spec delta adjusted)
- [x] Hspec: HTTP response equals CLI `--json` for same inputs; `terms` parameter parsed comma-separated; empty `terms` returns 400 — `tests/Graphos/Infrastructure/Server/ResearchAPISpec.hs`

## 7. Build + cross-cutting

### 7.1 Legacy graph compatibility
- [x] Verify: `graph.json` without `compositions` loads; `research` works (communities have `composition: null`); no crash — `tests/Graphos/CLI/ResearchSpec.hs` loads a legacy graph.json; `tests/Graphos/UseCase/ResearchSpec.hs` checks `composition: null`
- [x] Hspec: legacy graph fixture + `research` produces valid `ResearchView` with `composition: null` in communities — `tests/Graphos/UseCase/ResearchSpec.hs` ("communities and legacy graphs")

### 7.2 Build + warnings
- [x] `cabal build` with `-Wall -Werror` clean — `devenv shell -- cabal build all` (dev flag, -Werror), 0 warnings
- [x] `cabal test` green (existing tests + new Hspec cases) — `devenv shell -- cabal test graphos-test`: 2216 examples, 0 failures, 5 pending

### 7.3 Manual end-to-end verification
- [x] Run `graphos research phase work block governance --html --label solario-phases` against the Solario Core `graph.json` (or this repo's `graph.json`) — ran against this repo's graphos-out/graph.json (23,253 nodes, 82,854 edges): 21 nodes, 19 communities, all edges union-internal
- [x] Open the generated HTML via `file://` in a browser; confirm: legend lists all 4 terms with distinct colors; nodes are color-coded by discovering term; hovering a node shows detail panel with `discovered_by`, `scores`, `best_score`; edges only connect union nodes — checked in headless Chromium 155 (Playwright, `file://`, vis-network from the CDN) on this repo's graph.json (23,253 nodes) for two 4-term views: `phase work block governance` (21 nodes, 0 edges) and `research query html render` (25 nodes, 3 edges, 2 nodes found by two terms). Both: legend has 4 rows with 4 distinct colours; every vis node's fill equals the legend colour of its first `discovered_by` term (0 mismatches, including a node found by `html, render`, coloured as `html`); every vis edge and every `rv.edges` entry has both endpoints in the node set; a real mouse hover fills `#research-detail` with source, community, best score, discovered by and the 4 per-term scores. The check found four defects, fixed with tests in `ResearchHTMLSpec`: the page grew past the viewport (body not height-bound, the 21-row community list made the canvas 1,755 px tall), so nodes below the fold could not be hovered; vis-network rejected the unknown options `forceAtlas2BasedCentroid` and `tooltipOnHover` (3 console errors); the mobile `@media` block was never closed; and leaving a hovered node blanked the panel even with a node selected, and a hovered/selected node lost its term colour to the vis default highlight
- [x] Confirm `graphos research phase --json` node set == `graphos query phase --json` node set (single-term equivalence) — checked on this repo's graph with term "Query": 7 = 7 node ids
- [x] Time end-to-end on a 10K-node graph: target < 2s (4 queries × < 500ms + induce + render) — met. `graphos research phase work block governance` (HTML written), 10 runs each, wall clock: 10,001-node / 11,017-edge slice of this repo's graph.json, median 0.58 s; 10,006-node / 26,413-edge code-first slice, median 0.91 s (min 0.72 s). Graph load is most of it: `graphos research zzzzqq --json` (load, no match) takes 0.63 s / 0.67 s on the same slices, so the 4 queries, induce and render add ~0.05–0.25 s. On the full 23,253-node graph the median is 1.67 s (load alone 1.62 s). The earlier 2.97 s figure was taken on a busy machine; timings swing 2–3× under concurrent builds (one run of the dense slice hit 2.55 s at load average ~11). No load-path change was made: the cost is the generic `eitherDecode` to an Aeson `Value` plus index building shared by every query command, and with `+RTS -s` the dense slice spent 0.72 s of 2.02 s elapsed in parallel GC on 24 capabilities in one loaded sample (`+RTS -A16m -qn4`: 0.22 s of 0.93 s), so a follow-up on the default RTS options would help all query commands, not only `research`
- [x] Confirm `--terms-file` with a 10-line file produces a research view with all 10 terms attributed — 10 terms, every term attributed to at least one node (63 nodes)