# Tasks — Explorer Queries

## 1. ExplorerFilter + applyExplorerFilter

### 1.1 Define ExplorerFilter
- [x] Add `ExplorerFilter` record in `src/Graphos/UseCase/Query/Refine.hs`: `efFiletype :: Maybe FileType`, `efKind :: Maybe Text`, `efMixedOnly :: Bool`
- [x] Add `emptyExplorerFilter :: ExplorerFilter` (all `Nothing`/`False`)
- [x] Hspec: record round-trips; empty filter is identity — tests/Graphos/UseCase/Query/ExplorerSpec.hs "ExplorerFilter"

### 1.2 Implement applyExplorerFilter
- [x] Implement `applyExplorerFilter :: ExplorerFilter -> GraphIndex -> Map CommunityId CommunityComposition -> QueryResponse -> QueryResponse` — takes the node map as well (`ExplorerFilter -> Map NodeId Node -> GraphIndex -> CompositionMap -> QueryResponse -> QueryResponse`): the index holds no file types; applied before `refineResponse` while labels are unelided; recomputes `hash`
- [x] `efFiletype`: drop nodes whose `nodeFileType` doesn't match
- [x] `efKind`: drop nodes whose `nodeKind` doesn't match (keep nodes with `nodeKind = Nothing`? — decide: drop, since `--kind function` should only return functions) — decided: drop
- [x] `efMixedOnly`: drop nodes whose community has `ccMixedRatio == 0`; keep nodes with no community assigned (don't drop on missing data)
- [x] Drop edges that touch dropped nodes (so the subgraph stays consistent) — edges name endpoints by label, so both id and label are matched (`filterScoredSubgraph`)
- [x] When `compositions` map is empty AND `efMixedOnly`: log warning, no-op (return all) — pure no-op + `mixedOnlyWarning`; the CLI prints it on stderr so JSON stdout stays one document
- [x] Hspec: filetype filter narrows; kind filter narrows; mixed-only drops pure communities; mixed-only no-op on empty compositions warns; no filter = identity; edges touching dropped nodes are removed — tests/Graphos/UseCase/Query/ExplorerSpec.hs

## 2. aroundNode orchestration

### 2.1 Define AroundResponse
- [x] Add `AroundResponse` record (in `src/Graphos/Domain/Graph/Score.hs` or new `src/Graphos/Domain/Query/Explorer.hs`): `arNode :: Node`, `arInEdges :: [(Edge, Node)]`, `arOutEdges :: [(Edge, Node)]`, `arCommunity :: Maybe (CommunityId, Maybe Text, Maybe CommunityComposition)`, `arBridges :: [NodeId]`, `arDepth :: Int` — in `src/Graphos/Domain/Query/Explorer.hs`; edges are `AroundEdge {edge, node, distance}`, community an `AroundCommunity` (+ `size`), plus truncation flags
- [x] `ToJSON` instance with field names: `node`, `in_edges`, `out_edges`, `community`, `bridges`, `depth` — plus `bridges_skipped` and `truncated`; nodes/edges rendered compactly (no source text)
- [x] `community` serializes as `{ id, label, composition }` or `null` when no community — plus `size`
- [x] Hspec: JSON shape matches design; `null` community when unassigned — tests/Graphos/UseCase/Query/ExplorerSpec.hs "AroundResponse JSON"

### 2.2 Implement aroundNode
- [x] Add `aroundNode :: Graph -> GraphIndex -> Map CommunityId CommunityComposition -> NodeId -> Int -> Maybe ExplorerFilter -> Either Text AroundResponse` in `src/Graphos/UseCase/Query.hs` — in new `src/Graphos/UseCase/Query/Explorer.hs` (Query.hs cannot import Refine/Load without a cycle) as `aroundNode :: ExplorerContext -> ExplorerOpts -> Text -> Either ExplorerError AroundResponse`; the error separates not-found from ambiguous
- [x] Resolve node arg via `resolveNodeArg` (id-first, label fallback) — reuse from `fix-query-cli-ergonomics` if landed, else implement inline — reused (landed on main)
- [x] Compute in-edges: edges where `edgeTarget == nodeId`, with the source neighbor node
- [x] Compute out-edges: edges where `edgeSource == nodeId`, with the target neighbor node
- [x] At `--depth N > 1`: BFS expand in/out edges N hops (reuse `bfsFrom` from `GraphIndex`) — directional lazy BFS over `gAdjBack`/`gAdjFwd` instead of `bfsFrom` (which is undirected and unbounded per level); stops at the item cap
- [x] Look up community via `communityOfNode nodeId idx`; attach `(cid, label, composition)` if present
- [x] Get community bridges: `articulationPoints g` filtered to members of the node's community — articulation points of the community-induced subgraph (`communityBridges`): a global `articulationPoints g` is O(graph) per call; skipped (`bridges_skipped`) above 20 000 members or 100 000 induced adjacency entries
- [x] Apply `ExplorerFilter` to `arInEdges`/`arOutEdges` (drop edges whose neighbor doesn't match filter)
- [x] Return `Left "Node not found: ..."` on unknown node — `Left (NodeNotFound arg)`
- [x] Hspec: around returns expected fields; unknown node → `Left`; label resolution works; `--depth 2` includes 2-hop neighbors; filter narrows edges; community is `Nothing` when unassigned — tests/Graphos/UseCase/Query/ExplorerSpec.hs "aroundNode"

## 3. clusterDetail orchestration

### 3.1 Define ClusterResponse
- [x] Add `ClusterResponse` record: `crId :: CommunityId`, `crLabel :: Maybe Text`, `crComposition :: Maybe CommunityComposition`, `crMembersByKind :: Map Text [NodeId]`, `crBridges :: [NodeId]`, `crCrossTypeEdges :: [Edge]` — plus `member_count` and `omitted` counts
- [x] `ToJSON` instance with field names: `id`, `label`, `composition`, `members_by_kind`, `bridges`, `cross_type_edges`
- [x] `composition` is `null` when `gCompositions` absent
- [x] Hspec: JSON shape matches design; `null` composition on legacy graph — tests/Graphos/UseCase/Query/ExplorerSpec.hs "clusterDetail"

### 3.2 Implement clusterDetail
- [x] Add `clusterDetail :: Graph -> GraphIndex -> Map CommunityId CommunityComposition -> CommunityId -> Maybe ExplorerFilter -> Either Text ClusterResponse` in `src/Graphos/UseCase/Query.hs` — in `src/Graphos/UseCase/Query/Explorer.hs` as `clusterDetail :: ExplorerContext -> ExplorerOpts -> CommunityId -> Either ExplorerError ClusterResponse`
- [x] Look up community in `CommunityMap` (via `GraphIndex` or passed separately); return `Left "Community not found: ..."` if absent — passed in `ExplorerContext`
- [x] Group members by `nodeKind` (ignore `Nothing` kinds — put in a `"unknown"` bucket or omit? — decide: omit, since `--kind` filter on `cluster` should narrow) — decided: `"unknown"` bucket, so every member is listed as the spec scenario requires; `--kind` still narrows because the filter drops kind-less nodes
- [x] Collect `cross_type_edges`: `References` edges inside the community with one endpoint `CodeFile` and the other doc-like
- [x] Get community bridges: `articulationPoints g` filtered to community members — community-induced subgraph, as for `around`
- [x] Attach `crComposition` from `Map.lookup cid comps` (or `Nothing`)
- [x] Attach `crLabel` from community label map (via `GraphIndex` or passed) — passed (`lrCommunityLabels`)
- [x] Apply `ExplorerFilter` to `crMembersByKind` (drop members not matching filetype/kind) — cross-type edges and bridges are computed over the kept members too (review of #334); members and adjacency entries scanned are bounded by 200 000 (`omitted.unscanned_members`, `omitted.edge_scan_truncated`)
- [x] Hspec: cluster returns composition + members grouped + cross-type edges; unknown community → `Left`; filter narrows members; `crComposition = Nothing` on legacy graph — tests/Graphos/UseCase/Query/ExplorerSpec.hs

## 4. CLI parser: filter flags + new subcommands

### 4.1 Add filter flags to CommonQueryOpts
- [x] In `src/Graphos/CLI/Parser.hs`: add `--filetype <code|doc|paper|image|video|audio|office>`, `--kind <text>`, `--mixed-only` switch, `--code-only` switch, `--doc-only` switch to `CommonQueryOpts` (or a new `ExplorerFilterOpts` mixed in) — new `ExplorerFilterOpts` (`explorerFilterOptsP`) on query/path/explain/symbols/neighbors/around/cluster only, so cypher/callers/source/research do not grow the flags
- [x] `--code-only` sets `efFiletype = Just CodeFile`; `--doc-only` sets `efFiletype = Just DocFile` — `resolveExplorerFilter`
- [x] Conflict check: if both `--code-only` and `--filetype paper` are passed, error clearly — `Error: --code-only conflicts with --filetype paper`, exit 2
- [x] Parse `--filetype` value into `FileType` (reuse existing `Read` instance or add a parser) — `parseFileTypeName` over the graph.json spellings
- [x] Hspec: parser accepts all flags; `--help` lists them; invalid `--filetype` value errors; `--code-only` + `--filetype paper` conflicts — tests/Graphos/CLI/ParserSpec.hs + ExplorerSpec (conflict)

### 4.2 Add around and cluster subcommands
- [x] Add `aroundOpts` with `<node>` positional arg + `--depth N` (default 1) + common flags + explorer filter flags — `--depth` range 1-10
- [x] Add `clusterOpts` with `<id>` positional arg (parse as `Int`) + common flags + explorer filter flags
- [x] Register both as `command` entries in the query subcommand parser — plus `subcommandNames` and docs/reference/cli.md; the generated command reference (and the skill golden fixtures built from it) is left unchanged — it sits at its 60-line budget
- [x] Hspec: parser accepts `around`/`cluster` with all flags; `--help` lists them; invalid `--depth` (0, negative) errors — tests/Graphos/CLI/ParserSpec.hs

## 5. app/Main.hs dispatch + rendering

### 5.1 Dispatch new subcommands
- [x] In `app/Main.hs`: add cases for `Around cmd` and `Cluster cmd` in the command dispatch — `AroundCmd` / `ClusterCmd` via `runExplorerQuery`
- [x] Call `aroundNode` / `clusterDetail` with the loaded graph, index, compositions, and filter
- [x] Route to JSON rendering (if `--json`) or text rendering
- [x] Hspec (integration): `graphos around mod_X --json` against `graphos-out/graph.json` returns valid JSON; `graphos cluster 0 --json` returns valid JSON — graphos-out/ is not in the repo: the Hspec loads a graph.json from disk (`loadGraphFromFile`) and decodes the rendered documents (ExplorerSpec "legacy graph"); the CLI against the repo's graphos-out/graph.json was run by hand (7.3)

### 5.2 Text rendering for around and cluster
- [x] Implement `renderAroundText :: AroundResponse -> Text` (human-readable summary: node + in/out edge counts + community + bridges) — takes the `--budget` like the other text renderers
- [x] Implement `renderClusterText :: ClusterResponse -> Text` (community + composition + members by kind + bridges + cross-type edges)
- [x] Hspec: text rendering shows same counts as JSON — tests/Graphos/UseCase/Query/ExplorerSpec.hs

### 5.3 Wire filter flags into existing query family
- [x] In `app/Main.hs` dispatch for `query`/`symbols`/`neighbors`: parse `ExplorerFilter` from flags and pass to `applyExplorerFilter` in the `refineResponse` step — symbols/neighbors use `filterSymbolResult`/`filterNeighborsResult` (their own result types; the neighbors centre is always kept); path/explain accept the flags and say on stderr that they are ignored
- [x] Log warning when `--mixed-only` is set but compositions are empty — stderr
- [x] Hspec: `graphos query "x" --filetype doc --json` narrows results; `--mixed-only` on legacy graph warns + no-op — at the use-case level (ExplorerSpec: `applyExplorerFilter`, `mixedOnlyWarning`); the CLI was checked by hand (7.3)

## 6. HTTP port endpoints (deferred)

### 6.1 Add /api/around and /api/cluster
- [x] **Dependency**: waits for `add-query-api-port-and-view` to merge — merged: `src/Graphos/Infrastructure/Server/QueryAPI.hs` is on main
- [x] In `src/Graphos/Infrastructure/Server/QueryAPI.hs`: add `GET /api/around?node=<id>&depth=<n>&filetype=...&kind=...&mixed-only=1` and `GET /api/cluster?id=<n>&filetype=...&kind=...` — also `code-only`, `doc-only`, `edges`, `label_width`, `max_items` (≤ 5000); every parameter validated (400), unknown → 404, ambiguous → 409
- [x] Reuse `aroundNode` / `clusterDetail` orchestration; ensure byte-for-byte parity with CLI `--json` — same functions, same renderer, same defaults
- [x] Hspec: HTTP response equals CLI `--json` for same inputs — tests/Graphos/Infrastructure/Server/QueryAPISpec.hs "GET /api/around and /api/cluster"

## 7. Build + cross-cutting

### 7.1 Legacy graph compatibility
- [x] Verify: `graph.json` without `compositions` loads; `around`/`cluster` work (composition = `null`); `--mixed-only` warns + no-op — checked with the CLI on a legacy fixture: `composition: null`, stderr warning, exit 0
- [x] Hspec: legacy graph fixture + `around`/`cluster`/`query --mixed-only` all work without error — tests/Graphos/UseCase/Query/ExplorerSpec.hs "legacy graph (no compositions)"

### 7.2 Build + warnings
- [x] `cabal build` with `-Wall -Werror` clean — `devenv shell -- cabal build all` (flags: +dev)
- [x] `cabal test` green (existing tests + new Hspec cases) — `devenv shell -- cabal test graphos-test`: 2200 examples, 0 failures, 5 pending (after the #334 review fixes)

### 7.3 Manual mixed-corpus verification
- [x] Build a mixed corpus; confirm `graphos around mod_Graphos --json` returns < 500ms on a 10K-node graph — repo graph (23 253 nodes, 82 854 edges): `around mod_Graphos.UseCase.Query --json` 2.28 s wall vs 2.00 s for `explain` on the same graph, i.e. ~0.3 s over the shared load
- [x] Confirm `graphos query "auth" --filetype doc --json` returns only `DocFile` nodes — 6 → 5 nodes, all `doc`
- [x] Confirm `graphos query "auth" --mixed-only --json` drops pure-community nodes (when compositions available) — the two `mixed_ratio 0` nodes dropped, 4 kept
- [x] Confirm `graphos cluster 483 --json` shows members grouped by kind + cross-type edges — community 9604 on the repo graph: `Header` 8 + `Type` 2, 16 cross-type edges = its `code_doc_edges`
- [x] Confirm legacy graph: `--mixed-only` warns + no-op; `around`/`cluster` work with `composition: null`