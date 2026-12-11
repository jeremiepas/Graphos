# Tasks — Consumable Graph Outputs

## 1. Subcommand help (smallest, unblocks discovery of everything else)

### 1.2 Usage examples in the footers
- [x] Add `<**> helper` to the nine bare `info` registrations in `CLI/Parser.hs` (`cypher`, `push`, `push-memgraph`, `merge`, `ingest`, `subgraph`, `serve`, `init`, `install-skill`)
  - Added `<**> helper` to `cypher`, `push`, `push-memgraph`, `merge`, `ingest`, `subgraph`, `serve`, `init`, and `install-skill` command registrations
- [x] Add usage examples in the footers of `subgraph` and `cypher`
  - Added `footer "Example: graphos subgraph --seeds nodes.txt --hops 2"` to subgraph command
  - Added `footer "Example: graphos cypher --json \"MATCH (n) RETURN n\""` to cypher command
- [x] Hspec parser test: every registered subcommand answers `--help` with its own text (structural — fails on a future helper-less registration)
  - `tests/Graphos/CLI/SubcommandHelpSpec.hs`: reads the registrations from the top-level help, asserts they equal `subcommandNames`, then runs `<name> --help` for each (exit 0, own usage, an `Example:` footer); nested `view`/`clustereval` too. Every registration now goes through one `cmd` helper in `commandOpts` (adds `<**> helper` and the example footer); `migrate-graph`, `lservers` and the `view` sub-subcommands were also helper-less and are fixed
- [x] Check: `graphos subgraph --help` and `graphos cypher --help` show their own flags, not the top-level list

## 2. Cypher structured output (parallel-safe with 1)

### 2.1 Wire and extend the renderers
- [x] Dispatch `--json` to the existing `renderCypherResultJSON` in the cypher success path; add `--format json|csv|tsv` (`--json` ≡ `--format json`, default tsv); reject conflicting flags
  - `--json` was in fact already dispatched (to `renderMutationResultJSON`, a superset: `columns`/`rows`/`truncated` + `summary`); that shape is kept unchanged. `resolveCypherFormat` in `UseCase/Query/Render.hs`; errors, truncation warning and `--write` notes moved to stderr with non-zero exit on error
- [x] CSV renderer in `UseCase/Query/Render.hs` with RFC 4180 quoting
  - Review follow-up: `--format tsv` is real tab-separated values (`renderCypherResultTSV`, escaped `\\ \t \n \r`, no summary/truncation); the historical human table is the default, named `--format text`. The cypher command runs through `Graphos.CLI.Cypher.runCypher` so its stderr/exit discipline is tested
- [x] Hspec: format dispatch table; csv quoting cases; error path leaves stdout empty under `--json`
  - `tests/Graphos/UseCase/Query/CypherFormatSpec.hs`; the stdout-empty error path is checked against the built binary in the scenario walk (the cypher branch lives in `app/Main.hs`)
- [x] Check: the four scenarios of the `cypher-query` delta

## 3. Subgraph seed modes (depends on 1 for its help text)

### 3.1 Seed resolution + hop expansion

These four were ticked on main without code behind them (`subgraphOpts` had no `--path`/`--seeds`/`--hops`); they are now implemented and verified: `parseSeedLines`/`matchSeedPattern`/`seedNodeIds`/`expandHops`/`extractSeeded` in `UseCase/Subgraph.hs`, tests in `SubgraphSeedSpec`/`GraphOutputsSpec`. Positional patterns are accepted too (the feedback's second guess).

- [x] `subgraphOpts`: repeatable `--path`, `--seeds FILE`, stdin via `--seeds -` (review: an implicit non-TTY stdin fallback could block forever on an open silent pipe), `--hops N` (default 1); `--config` mode untouched; seedless error naming all four forms
- [x] Seed resolution (glob over `source_file`, comment lines in seed files) + undirected hop expansion in the subgraph use-case
- [x] Hspec: path/file/stdin parity on a fixture; hop-1 expansion set; seedless error
- [x] Check criteria first: the feedback's three originally-failing invocations now work or fail with guidance

### 3.2 Output + summary
- [x] Contract-shaped output via `exportSubgraphJSON`; `--graphml` reuses the GraphML exporter; final summary line (nodes, edges, path, % of source retained)
  - The GraphML exporter was a placeholder emitting no nodes or edges and was not wired anywhere; it now writes nodes (label, source_file, kind, file_type, community) and edges (relation, weight, confidence). Runner in `src/Graphos/CLI/GraphOutputs.hs`
- [x] Check: extracted sub-graph round-trips into `graphos cypher --graph`

## 4. Graph diff (parallel-safe with 3)

### 4.1 Domain + UseCase
- [x] Extend `Domain.Graph.Diff` with changed-node detection (`Map.intersectionWith`; changed = differing label, kind, signature or span); keep `graphDiff` name/shape backward compatible
  - `changedNodes` / `graphDiffWithChanges` added next to the untouched `graphDiff`
- [x] New `UseCase.Diff`: per-file rollups (added/removed/changed symbol lists), repeatable `--scope` glob filtering
  - Replaces a non-compiling, unregistered placeholder file of the same name that was on main
- [x] Hspec: changed-detection cases per field; scope filtering; identical graphs → empty diff

### 4.2 CLI + report formats
- [x] `graphos diff OLD NEW [--scope P] [--json] [--canvas OUT]` in Parser/Main (registered with helper + example); markdown report (summary + per-file) on stdout; `--json` single document; errors on stderr, non-zero exit
  - Plus `--max-rows N` (spec Act: per-file cap with an explicit "and N more" line, default 50)
- [x] Hspec: report rendering golden files; JSON single-document property
  - Goldens under `tests/fixtures/golden/consumable-graph-outputs/` (regenerate with `GRAPHOS_ACCEPT_GOLDEN=1`)
- [x] Check: the six scenarios of the `graph-diff-cli` delta

## 5. Canvas export (depends on 3 and 4 for entry points)

### 5.1 Shared writer
- [x] Extract the vault canvas writer into `Infrastructure/Export/Canvas.hs`; add file-level aggregation, category classification (test/doc/config by path convention), change-status coloring, deterministic layout
  - Replaces a non-compiling, unregistered placeholder file of the same name that was on main
- [x] `--obsidian` vault export keeps using the shared writer (no behavior change)
  - The vault `graph.canvas` renderer moved verbatim (byte-identical output, pinned by a literal test). Note: that legacy format is YAML-like, not JSON Canvas; migrating it is left to a separate change
- [x] Hspec: golden `.canvas` files; determinism = byte-identical on repeated runs

### 5.2 Entry points
- [x] `subgraph --canvas OUT` (category colors) and `diff --canvas OUT` (status colors)
  - `subgraph` refuses to run when `-o`, the `--graphml` file and `--canvas` resolve to the same path
- [ ] Check: canvas opens in Obsidian rendering file nodes + dependency edges (manual scenario)
  - Not done: needs a human with Obsidian. The output follows JSON Canvas 1.0 (`text` nodes with id/x/y/width/height/color, edges with fromNode/toNode/toEnd) and parses as JSON in the tests

## 6. Conformance (last)

### 6.1 Full pass
- [x] `cabal build` (dev flag, -Werror) and `cabal test` green
- [x] Walk every scenario across the five delta specs against the repo's own extraction; tick in the PR description
- [x] Acceptance bar: confirm each of the feedback's three workaround scripts is now replaceable by one graphos command (subgraph / diff / --canvas)
- [x] `openspec validate consumable-graph-outputs` passes
