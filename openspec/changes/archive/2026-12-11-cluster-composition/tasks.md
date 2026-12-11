# Tasks — Cluster Composition

Status note: a first pass of this change had already landed on `main` (record, computation,
persistence, prompt) with gaps: an untyped `gCompositions :: Maybe Value`, a `mostFrequent` that
counted every kind once (dominant kind = alphabetically first), a per-community scan of all
edges (O(C·E)), a labeling prompt that dropped doc nodes from the legacy list and tagged
papers as code, labeling fed the graph *without* compositions, and a `Graph` decoder that
rejected JSON without the key. The ticks below record the state after this change fixed them.

## 1. CommunityComposition record + computation

### 1.1 Define the record
- [x] Add `CommunityComposition` record in `src/Graphos/Domain/Community.hs` (or new `src/Graphos/Domain/Community/Composition.hs`): `ccCodeCount :: Int`, `ccDocCount :: Int`, `ccOtherCount :: Int`, `ccDominantKind :: Maybe Text`, `ccMixedRatio :: Double`, `ccCodeDocEdges :: Int` — Done: leaf module `Graphos.Domain.Community.Composition` (so `Graph` can hold it without an import cycle), re-exported by `Graphos.Domain.Community`; adds `CompositionMap`.
- [x] `ccDocCount` counts `DocFile` + `PaperFile` + `OfficeFile` together — Done: `isDocLikeFileType`; checked by CommunitySpec "office and paper count as doc; image, video, audio count as other".
- [x] `ccOtherCount` counts `ImageFile` + `VideoFile` + `AudioFile` — Done: `isOtherFileType`; same test.
- [x] `ccMixedRatio = if max code doc == 0 then 0 else min code doc / max code doc` — Done: `mixedRatioOf`; checked by the property "counts partition the members and mixed ratio is min/max in [0,1]".
- [x] `ToJSON` / `FromJSON` instances (field names: `code`, `doc`, `other`, `dominant_kind`, `mixed_ratio`, `code_doc_edges`) — Done: CommunitySpec "uses snake_case field names in JSON", "handles absent dominant_kind on legacy graphs".
- [x] Hspec: pure-code community → ratio 0; balanced → 1; paper counts as doc; round-trip JSON — Done: CommunitySpec `CommunityComposition` / `computeCompositions` groups.

### 1.2 Implement computeCompositions
- [x] Add `computeCompositions :: Graph -> CommunityMap -> Map CommunityId CommunityComposition` in same module — Done: in `Graphos.Domain.Community` (needs the graph), record in the leaf module.
- [x] For each community: count members by `FileType`; derive `ccDominantKind` from most frequent non-Nothing `nodeKind`; count `References` edges inside community crossing `CodeFile`↔doc-like — Done: `mostFrequent` now counts with `(+)` (ties to the smallest kind); cross edges counted in one pass over the edges against a node→community index (O(N + E)). Checked by "dominant kind is the most frequent kind, not the alphabetically first".
- [x] `ccCodeDocEdges` counts only `References` edges (not `contains` or others) with one endpoint `CodeFile` and the other doc-like — Done: "does not count References edges leaving the community or staying on one side" and the property "cross-type edges never exceed the References edges inside communities".
- [x] Hspec: composition counts match membership; cross-type edge count excludes non-`References`; dominant kind ignores `Nothing`; 3 cross edges → `ccCodeDocEdges = 3` — Done: "3 References + 5 contains edges crossing code/doc count as 3", "the spec example community persists as the documented JSON record" (12 code + 4 doc, `function`, 3 links).

## 2. Persist compositions to graph.json

### 2.1 Add field to Graph
- [x] Add `gCompositions :: Maybe (Map CommunityId CommunityComposition)` to `Graph` in `src/Graphos/Domain/Graph/Core.hs` (additive; `Nothing` default) — Done: typed as `Maybe CompositionMap` (was `Maybe Value`); every consumer (labeling, HTML payload, loader, writers) now uses the typed map instead of re-decoding JSON.
- [x] Update `Graph` `ToJSON` to write `compositions` field (omit when `Nothing`) — Done: CommunitySpec "omits the key when compositions are absent and decodes back to Nothing".
- [x] Update `Graph` `FromJSON` to read `compositions` (default `Nothing` when absent) — Done: `.:?` (was `.:`, which rejected a missing key).
- [x] Hspec: `Graph` round-trips with and without `compositions`; legacy JSON loads as `Nothing` — Done: CommunitySpec "Graph JSON compositions field".

### 2.2 Wire into pipeline
- [x] In `src/Graphos/UseCase/Pipeline/Core.hs`: after Leiden produces `CommunityMap`, call `computeCompositions g commMap` and attach result to graph as `gCompositions = Just ...` — Done: `clusterGraph`; the joined graph used for aggregates now carries them too. The incremental and single-file paths in `Pipeline/Incremental.hs` attach them as well (`withCompositions`), and the JGF exporter (`Export/JSON.hs`) writes them when present.
- [x] The graph JSON output now includes `compositions` key — Done: the incremental writer writes the typed map under `graph.metadata.graphos.compositions`.
- [x] Hspec (integration): pipeline run produces `graph.json` with `compositions` key — Done: ClusterOnlySpec (`runClusterOnlyPipeline` → `writeClusterOutput`, shared with the full pipeline) loads the written `graph.json` and checks one composition per community and code counts summing to the node count.

### 2.3 Load compositions in loadGraphFromFile
- [x] In `src/Graphos/UseCase/Load.hs`: parse `compositions` from `graph.json`; `Nothing` on legacy — Done: `parseCompositions`; an unreadable section is dropped outside strict mode (derived metadata, recomputed by the next build) and rejected with `--strict-graph`.
- [x] Hspec: graph with `compositions` loads them; legacy graph without key loads `Nothing` — Done: LoadSpec "compositions section (cluster-composition)" (4 cases) and the writer/loader round-trip.

## 3. HTML viewer composition badge

The in-repo viewer was removed by split-graphos-studio (#282): `Infrastructure/Export/HTML.hs`
now only assembles the document and its JSON payload; the viewer JavaScript lives in the
separate `graphos-studio` repository. This change therefore ships the data, not the rendering:
each payload aggregate carries a `composition` record (`null` on legacy graphs) and the
canonical `community_aggregates` take their `dominant_kind` / `mixed_ratio` / `code_doc_edges`
from the compositions instead of placeholders. The spec delta was adjusted accordingly
("Composition data available to the viewer").

### 3.1 Render badge in HTML
- [x] In `src/Graphos/Infrastructure/Export/HTML.hs`: add a `compositionBadge(composition)` JS function returning `🔧 N / 📄 M / 🌉 K` string — moved: frontend now lives in graphos-studio (#282); graph.json and the HTML payload carry the data (`code`, `doc`, `code_doc_edges` in `composition`).
- [x] On community dots (overview mode): add badge to tooltip (vis-network `title` field) — moved: frontend now lives in graphos-studio (#282); every payload aggregate carries its `composition` (HTMLSpec "carries the composition record for the badge…", "attaches the composition to precomputed aggregates in computePayload").
- [x] On community drill-down header: add badge as static text next to community label — moved: frontend now lives in graphos-studio (#282); graph.json carries the data.
- [x] When `compositions` is absent in embedded JSON: omit badge (no error, no placeholder) — Done on the data side: the payload `composition` is `null` on a legacy graph (HTMLSpec "emits a null composition on a legacy graph"); the omission itself is graphos-studio's.
- [x] Manual verification: `graphos serve` on a graph with compositions shows badges; legacy graph shows no badges — moved: frontend now lives in graphos-studio (#282); checked instead that a built `graph.json` carries the compositions and aggregates (5.3).

## 4. Composition-aware labeling prompt

### 4.1 Update labelPrompt
- [x] In `src/Graphos/Domain/Labeling.hs` `labelPrompt`: accept an optional `Map CommunityId CommunityComposition` parameter (or read from `Graph` if `gCompositions` is wired) — Done: reads the typed `gCompositions` of the graph.
- [x] When compositions available for a community:
  - Tag each top node with `(code)` or `(doc)` based on `nodeFileType`
  - Split into `"Top code nodes:"` and `"Top doc nodes:"` lines (omit empty line)
  - Add composition line: `"composition: N code + M docs, K code↔doc links"`
  - Update preamble to "code-and-knowledge architecture analyst" + "name the CONCEPT that unifies"
  — Done: papers/office files are now tagged `(doc)` (they were tagged code), an empty code line is omitted, media nodes go on an optional `Top other nodes:` line; top nodes are ordered by degree with node-id tie-break.
- [x] When compositions absent: fall back to today's flat list (single "Top nodes:" line, no tags, no composition line, existing preamble) — graceful degradation — Done: the original preamble is restored for legacy graphs and the flat list lists every top node (it used to keep code nodes only and print `unknown`). An empty composition map counts as absent; a community missing from a non-empty map is rendered flat.
- [x] Hspec: mixed cluster prompt has both "Top code nodes:" and "Top doc nodes:"; pure-code has only "Top code nodes:"; preamble contains "concept" or "unifies"; legacy (no compositions) falls back to flat format — Done: LabelingSpec `labelPrompt` (10 cases, incl. the exact spec header `Community 483 (cohesion: 0.72, size: …, composition: … code↔doc links):`).

### 4.2 Wire compositions into labeling
- [x] In `src/Graphos/UseCase/Label.hs` `labelCommunities` / `labelBatch`: pass `gCompositions` from the graph to `labelPrompt` — Done: `labelPrompt` reads it from the graph; the pipeline now hands `labelCommunities` the graph *with* compositions (`Pipeline/Core.hs`, `Pipeline/Incremental.hs`).
- [x] If `gCompositions = Nothing`, `labelPrompt` falls back gracefully — Done: see 4.1.
- [x] Hspec (integration): labeling on a graph with compositions produces the new prompt; labeling on a legacy graph produces today's prompt — Done: `Graphos.UseCase.LabelSpec` with a prompt-capturing LLM port (the module was compiled but missing from `tests/Spec.hs`; it is now registered, and one stale assertion on a log line that `labelCommunities` prints to stdout was dropped).

## 5. Build + cross-cutting

### 5.1 Legacy graph compatibility
- [x] Verify: `graph.json` without `compositions` loads; `gCompositions = Nothing`; all existing query-family commands work — Done: LoadSpec legacy case; manual `graphos query labelPrompt --graph legacy.json` and `graphos neighbors …` on a graph.json with the key removed both succeed.
- [x] Verify: `labelCommunities` on a legacy graph produces today's prompt (no crash) — Done: LabelSpec "keeps the original flat prompt on a legacy graph".
- [x] Hspec: legacy graph fixture loads and queries without error — Done: LoadSpec "loads a legacy graph without compositions as Nothing" plus the existing legacy-load cases.

### 5.2 Build + warnings
- [x] `cabal build` with `-Wall -Werror` clean — Done: `devenv shell -- cabal build all` clean.
- [x] `cabal test` green (existing tests + new Hspec cases) — Done: `devenv shell -- cabal test graphos-test` → 2099 examples, 0 failures, 5 pending.

### 5.3 Manual mixed-corpus verification
- [x] Build a mixed corpus (this repo + `docs/`); confirm `graph.json` has `compositions` with non-zero `ccMixedRatio` on mixed communities — Done on a subset (`src/Graphos/Domain/Community*`, `Labeling.hs`, `docs/explanation`, `docs/reference`; 18 files): 604 communities, 604 compositions, 6 with `mixed_ratio > 0` (max 0.6), and `community_aggregates` carry the same `dominant_kind` / `mixed_ratio`. `code_doc_edges` is 0 everywhere: this literal-name build has no code↔doc `references` edges (expected before `semantic-edge-inference`).
- [x] Serve and confirm HTML viewer shows badges on community dots + drill-down headers — moved: frontend now lives in graphos-studio (#282); graph.json carries the data.
- [x] Run labeling and confirm LLM labels name concepts rather than code identifiers on mixed clusters — Run on 2026-12-11 with `graphos . --fresh --no-viz --label` (main after #320) over a mixed corpus (`src/Graphos/Domain/Community*`, `Labeling.hs`, `docs/explanation`, `docs/reference`: 9 `.hs` + 9 `.md`), labeling through an OpenAI-compatible endpoint with a local model (`montech/Qwen3-4B-Instruct-2507-Q8_0`). 588 communities, 568 labeled (one batch of 20 timed out, curl exit 28), 7 mixed (code + doc members). All 7 mixed labels name the shared concept, none a code identifier: "Decision Tree Workflow", "Embedding Models", "Graph Flow", "CLI Pipeline", "Release Policy", "File Types", "Graph JSON". Caveat: the code members of these clusters are mostly short tokens (`gamma`, `modularity`, `bump`) rather than function names, and code↔doc links are 0 without semantic edges, so this is the easy case; the harder one (a function-name-dominated mixed cluster) waits for `semantic-edge-inference` graphs.
- [x] Load a legacy `graph.json` (pre-this-change) and confirm no badge, no error, labeling falls back — Done: legacy load + queries (5.1), null payload composition (3.1), flat labeling prompt (4.2).
