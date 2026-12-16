## 1. Phase A — Template + scaffolding (homelab)

Descoped by the owner (no homelab changes); each repository carries its own scaffold and GitHub-hosted CI (design D9/D10). The homelab tasks 1.1–1.6 moved to the follow-up change `publish-haskell-libs`.

## 2. Phase B — graphos-types (foundation)

- [x] 2.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-types "Shared types for Graphos and satellite libraries"` — repository jeremiepas/graphos-types already existed; re-scaffolded in place on `master` (commit 7d76c25)
- [x] 2.2 Copy `src/Graphos/Domain/Types.hs` + `src/Graphos/Domain/Types/*.hs` (Node, Edge, Graph, Pipeline, Analysis, Ingest, Writer, GraphFile) into `src/Graphos/Types/` (or `src/Graphos/Types.hs` single-module if simpler) — re-extracted from current sources: Types/{Node,Edge,Graph,Analysis,GraphFile,JGF,Writer,Ingest} + Community/Composition + the graph algebra Graph/{Core,Query,Analysis,FGL,Index,Mutation,Diff,DirHash,Bounded} as `Graphos.Graph.*` (D11); Types/Pipeline and the config stay in Graphos (D12)
- [x] 2.3 Rewrite imports: replace `Graphos.Domain.Types.*` with the new module names; remove any Graphos-specific imports (Prelude, etc.) or copy minimal helpers — `FileEntry` moved in from Config.Ingest (D12)
- [x] 2.4 Update `.cabal`: name `graphos-types`, exposed-modules list, build-depends (`base`, `aeson`, `text`, `containers`, `deepseq`, `time`) — version 0.2.0.0 (D16); adds fgl, vector, text-short, bytestring
- [x] 2.5 Copy + adapt relevant tests (`Domain/TypesSpec`, `Domain/ConfigSpec`) into `tests/` — TypesSpec, Types/IngestSpec, GraphSpec and 11 Graph/* specs
- [x] 2.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 196 examples, 0 failures (fresh clone; `--flag dev`)

## 3. Phase C — graphos-lsp-extract (no graphos-types dep, parallel with Phase B)

- [x] 3.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-lsp-extract "LSP client specialized for code-structure extraction"` — jeremiepas/graphos-lsp-extract created public
- [x] 3.2 Copy `src/Graphos/Infrastructure/LSP/{Protocol,Transport,Client,Capabilities,CapabilityParse,Extraction,ServerMap}.hs` into `src/Graphos/LSP/` — plus `Graphos.LSP.Settings` (D13)
- [x] 3.3 Rewrite imports: remove all `Graphos.*` imports (Protocol + Transport have none; Client re-exports internal sub-modules — rename to `Graphos.LSP.*`); adapt `CapabilityParse` and `Extraction` if they reference Domain types (replace with local minimal types or move shared bits to `graphos-types`) — depends on graphos-types for nodes/edges (D13); `CallHierarchyMode` and session defaults moved to `Graphos.LSP.Settings`; COBOL extension normaliser `normaliseCobolExtension` exported from `Graphos.LSP.ServerMap` (0.1.1.0) and re-exported by Graphos' `Domain.Cobol`, replacing its local copy
- [x] 3.4 Update `.cabal`: name `graphos-lsp-extract`, build-depends (`base`, `aeson`, `bytestring`, `process`, `text`, `containers`, `stm`, `async`, `network`) — plus graphos-types, directory, filepath, text-short, unix, vector
- [x] 3.5 Copy + adapt tests (`LSP.ClientSpec`, `LSP.TransportSpec`) — TransportSpec; ClientSpec/SessionSpec need Graphos config and stay in Graphos
- [x] 3.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 7 examples, 0 failures at 0.1.1.0 (6 at 0.1.0.0; fresh clone)

## 4. Phase C — graphos-leiden (depends on graphos-types)

- [x] 4.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-leiden "Leiden community detection for Haskell graphs"` — jeremiepas/graphos-leiden created public
- [x] 4.2 Copy `src/Graphos/Domain/Community.hs` + `src/Graphos/Domain/Community/Label.hs` into `src/Graphos/Leiden/` — as `Graphos.Leiden` and `Graphos.Leiden.Label`
- [x] 4.3 Rewrite imports: `Graphos.Domain.Types` → `Graphos.Types`; `Graphos.Domain.Graph` → import only the `Graph(..)`, `neighbors`, `gNodes`, `gEdges` record/functions (either from `graphos-types` if moved there, or define a minimal `Graph` record in this package and convert at the boundary) — the graph interface comes from graphos-types (`Graphos.Graph`, D11)
- [x] 4.4 Update `.cabal`: build-depends gains `graphos-types >= 0.1 && < 0.2`, plus `vector`, `containers`, `deepseq`, `aeson`, `text` — bound `graphos-types >= 0.2 && < 0.3` (D16)
- [x] 4.5 Copy + adapt tests (`Domain.CommunitySpec`, `Domain.Community.LabelSpec`) — LeidenSpec, Leiden/LabelSpec, ClusterInvariance, Permutation, UQICommunity, UQICohesion, UQIFreshRedetection; ModularityCrossCheckSpec needs Graphos' Lean fixtures and stays in Graphos
- [x] 4.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 112 examples, 0 failures (fresh clone)

## 5. Phase C — graphos-cypher (depends on graphos-types)

- [x] 5.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-cypher "OpenCypher subset AST, parser, and evaluator"` — jeremiepas/graphos-cypher created public
- [x] 5.2 Copy `src/Graphos/Domain/Query/Cypher/{AST,Parser,Eval,Mapping}.hs` into `src/Graphos/Cypher/`
- [x] 5.3 Rewrite imports: `Graphos.Domain.Types` → `Graphos.Types`; update module names to `Graphos.Cypher.*`
- [x] 5.4 Update `.cabal`: build-depends gains `graphos-types >= 0.1 && < 0.2`, plus `megaparsec`, `containers`, `text`, `aeson` — bound `graphos-types >= 0.2 && < 0.3`; plus fgl, regex-tdfa, text-short, vector
- [x] 5.5 Copy + adapt tests (`Cypher.ParserSpec`, `Cypher.EvalSpec`, `Cypher.MappingSpec`)
- [x] 5.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 111 examples, 0 failures (fresh clone)

## 6. Phase C — graphos-context (depends on graphos-types)

- [x] 6.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-context "LLM context-graph selection and token-budgeted formatting"` — jeremiepas/graphos-context created public
- [x] 6.2 Copy `src/Graphos/Domain/Context.hs` + `src/Graphos/UseCase/SelectContext.hs` + `src/Graphos/UseCase/FormatContext.hs` into `src/Graphos/Context/` — as `Graphos.Context`, `Graphos.Context.Select`, `Graphos.Context.Format`, plus the temporal boost `Graphos.Context.Temporal` / `Graphos.Context.TemporalConfig` (D14)
- [x] 6.3 Rewrite imports: `Graphos.Domain.Types` → `Graphos.Types`; `Graphos.Domain.Types.Node` → `Graphos.Types.Node`; `Graphos.Domain.Graph` → minimal `Graph` interface from `graphos-types` or local record
- [x] 6.4 Update `.cabal`: build-depends gains `graphos-types >= 0.1 && < 0.2`, plus `text`, `containers`, `aeson` — bound `graphos-types >= 0.2 && < 0.3`; plus text-short, time, vector
- [x] 6.5 Copy + adapt tests (`Domain.ContextSpec`, `SelectContextSpec`, `SelectContextNoiseSpec`, `FormatContextSpec`, `FormatContextBudgetSpec`, `FormatContextHintsSpec`, `ContextNoiseRegressionSpec`) — ContextSpec, FormatContext{,Budget,Hints}Spec, SelectContextSpec, SelectContextNoiseSpec, TemporalSpec, ConversationSpec; ContextNoiseRegressionSpec and the equivalence/temporal selection specs need Graphos' loader and MCP server and stay in Graphos
- [x] 6.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 68 examples, 0 failures (fresh clone)

## 7. Phase C — graphos-graph-export (depends on graphos-types)

- [x] 7.1 Scaffold repo: `scripts/create-haskell-lib.sh graphos-graph-export "Unified graph export: Neo4j Cypher, GraphML, Obsidian, JGF"` — jeremiepas/graphos-graph-export created public
- [x] 7.2 Copy `src/Graphos/Infrastructure/Export/{Neo4j,GraphML,Obsidian,JSON}.hs` into `src/Graphos/Export/` — Neo4j, GraphML and JSON as `Graphos.Export.*`, plus `Graphos.Export.CypherHash`; Obsidian stays in Graphos (D15)
- [x] 7.3 Rewrite imports: `Graphos.Domain.Types` → `Graphos.Types`; `Graphos.Domain.Graph` → `Graphos.Types.Graph` (or minimal interface); `Graphos.Domain.Community` → `Graphos.Leiden` (depends on `graphos-leiden`); `Graphos.Domain.Community.Label` → `Graphos.Leiden.Label` — atomic-write helpers copied as private `Graphos.Export.Internal.*` modules
- [x] 7.4 Update `.cabal`: build-depends gains `graphos-types >= 0.1 && < 0.2`, `graphos-leiden >= 0.1 && < 0.2`, plus `aeson`, `bytestring`, `text`, `containers`, `directory`, `process` — bounds `graphos-types >= 0.2 && < 0.3`, `graphos-leiden >= 0.1 && < 0.2`; plus base16-bytestring, cryptohash-sha1, http-client, http-types, filepath, text-short, unix, vector (process unused)
- [x] 7.5 Copy + adapt tests (`ExportSpec`, `HTMLSpec` if JGF-related) — Neo4jSpec, GraphMLSpec (+ ConsumableFixtures); JGFSpec needs Graphos' loader and stays in Graphos
- [x] 7.6 Verify: `devenv shell -c 'cabal build && cabal test'` — 23 examples, 0 failures (fresh clone)

## 8. Phase D — Graphos integration

- [x] 8.1 Add to `graphos.cabal` build-depends: `graphos-types >= 0.1 && < 0.2`, `graphos-leiden >= 0.1 && < 0.2`, `graphos-cypher >= 0.1 && < 0.2`, `graphos-context >= 0.1 && < 0.2`, `graphos-lsp-extract >= 0.1 && < 0.2`, `graphos-graph-export >= 0.1 && < 0.2` — bounds `graphos-types >= 0.2 && < 0.3`, others `>= 0.1 && < 0.2`, on the library, executable, test suites and benchmarks; `cabal.project` pins each package with a `source-repository-package` stanza (D17)
- [x] 8.2 Rewrite imports in remaining Graphos modules: replace `Graphos.Domain.Types` → `Graphos.Types`, `Graphos.Domain.Community` → `Graphos.Leiden`, `Graphos.Domain.Query.Cypher.*` → `Graphos.Cypher.*`, `Graphos.Domain.Context` → `Graphos.Context`, `Graphos.Infrastructure.LSP.*` → `Graphos.LSP.*`, `Graphos.Infrastructure.Export.*` → `Graphos.Export.*` — done mechanically for all modules in src/, app/, tests/, benchmarks/; `Graphos.Domain.Types` stays as the Graphos facade (D12); `Graphos.Domain.Config.Temporal` → `Graphos.Context.TemporalConfig`, `Graphos.UseCase.Temporal` → `Graphos.Context.Temporal`, `Graphos.Domain.Graph*` → `Graphos.Graph*`
- [x] 8.3 Remove extracted source files from `src/Graphos/`: `Domain/Types.hs`, `Domain/Types/`, `Domain/Community.hs`, `Domain/Community/`, `Domain/Query/Cypher/`, `Domain/Context.hs`, `Infrastructure/LSP/`, `Infrastructure/Export/{Neo4j,GraphML,Obsidian,JSON}.hs` — 41 modules removed; `Domain/Types.hs`, `Domain/Types/Pipeline.hs`, `Domain/Graph/{Conflict,Score}.hs`, the other Community modules and `Export/Obsidian.hs` stay (D12, D15)
- [x] 8.4 Update `exposed-modules` and `other-modules` in `graphos.cabal` to drop removed modules
- [x] 8.5 Verify: `cabal build --flag dev` passes with zero warnings (-Werror) — `cabal build all` with `flags: +dev` (-Werror), building the packages from their pinned commits
- [x] 8.6 Verify: `cabal test` passes all existing specs (Types, Community, Cypher, Context, LSP, Export, Pipeline, Query, etc.) with no regressions — `cabal test graphos-test`: before 3957 examples, 0 failures, 13 pending; after (packages built from their pinned commits) 3957 examples, 0 failures, 13 pending
- [x] 8.7 Update `README.md` architecture diagram to reflect the 6 published dependencies — README gains a Libraries section with the dependency diagram; docs/explanation/architecture.md maps old paths to packages
- [x] 8.8 Update `openspec/config.yaml` context block to list the 6 packages in the tech stack

## 9. Phase E — Verification + documentation

- [x] 9.3 Add a `CHANGELOG.md` entry in Graphos: "Extracted 6 libraries to Hackage (graphos-types, graphos-leiden, graphos-cypher, graphos-context, graphos-lsp-extract, graphos-graph-export)" — worded for the GitHub repositories, since nothing is on Hackage yet

## 10. Moved to `publish-haskell-libs`

On 2026-12-14 the owner chose to split the owner-only work into the follow-up change `publish-haskell-libs`: the Hackage uploads (2.7, 3.7–7.7, 9.1, 9.2), the homelab template and runners (1.1–1.6, 9.4) and the removal of the pre-existing graphos-types publishing (9.5). The libraries are extracted, tagged on GitHub and consumed by Graphos through pinned `source-repository-package` stanzas (PR #410).
