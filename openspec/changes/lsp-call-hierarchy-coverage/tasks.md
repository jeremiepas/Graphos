## 1. Library (graphos-lsp-extract)

- [x] 1.1 Set `defaultCallHierarchyMaxSymbols = 0` in `Graphos.LSP.Settings`; update the haddock. Verify: `cabal test` in the library.
- [x] 1.2 Add session counters (symbols asked, files cut, symbols not asked, timed-out requests) to `LSPClient` and increment them in `extractCallHierarchyWith` and `extractCallsForSymbol`. Verify: a unit test with a fake transport that never answers counts 3 timeouts for 3 symbols.
- [x] 1.3 Export a `callHierarchyCoverageLine :: CoverageCounts -> (Severity, String)` (takes the server command and extension too; see README.md) and print it at session end. Verify: unit tests for the INFO and WARN forms.
- [ ] 1.4 Release `graphos-lsp-extract` 0.1.2 and record the commit. Verify: tag pushed. (tag pending owner: version 0.2.1.0, commit 8479c67 pinned in `cabal.project`, library PR jeremiepas/graphos-lsp-extract#2; 0.1.2 became 0.2.1, see README.md)

## 2. Graphos

- [x] 2.1 Pin the new library commit in `cabal.project`; bump the bound in `graphos.cabal`. Verify: `cabal build --flag dev`.
- [x] 2.2 Update the default in the config tests (`Domain/Config` specs) and the scenario "Omitted options keep the defaults". Verify: `cabal test`.
- [x] 2.3 Add the 30-method port repro as `test-corpus/lsp-port-calls/` and an LSP fidelity test (pending when `typescript-language-server` is not on `PATH`) asserting 60 `calls` edges by default and 10 with the cap at 5 plus the WARN line (the corpus existed on the base branch; `LSPExtractionEdgesSpec` extended). Verify: run in a devenv shell with the server installed.
- [x] 2.4 Update `Infrastructure/Config.hs` init comments, `docs/explanation/architecture.md` and the LSP how-to (no separate how-to exists; architecture.md is the LSP doc): default, cost, how to cap, the coverage line. Verify: `rg 'call_hierarchy_max_symbols: 5' docs src` only finds the "restore old behaviour" example.
- [x] 2.5 CHANGELOG entry marked as a build-time change. Verify: entry present.

## 3. Field check

- [ ] 3.1 Ask the reporter to rebuild solario-core with the new default and record build time, `calls` edges and the 40-site sample in the change README. Verify: numbers recorded. (needs the reporter)
