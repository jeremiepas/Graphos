## 1. Library (graphos-lsp-extract)

- [x] 1.1 Fix `buildHierarchyEdges` to keep the parent on the stack. Verify: unit test "Every sibling gets its parent".
- [x] 1.2 Export `moduleNodeId`, emit a `Module` node per file in `extractViaLSP`, and make the file→symbol `contains` edges start at it for top-level symbols only. Verify: unit test on a symbol list with nesting; every edge endpoint is a node of the extraction.
- [x] 1.3 Replace `parseRefLocation` edges with `PendingReference` values returned beside the extraction; skip the asked symbol's own declaration. Verify: unit test on a recorded `textDocument/references` response.
- [ ] 1.4 Release 0.2.0. Verify: tag pushed, CHANGELOG of the library. (tag pending owner: version 0.2.0.0 and its CHANGELOG are in graphos-lsp-extract PR #1; Graphos pins the commit)

## 2. Graphos

- [x] 2.1 Pin the library; check that `moduleNodeId` equals the tree-sitter module id for `.ts`, `.py` and `.hs` paths. Verify: property test over generated paths.
- [x] 2.2 Resolve pending references after the LSP pass in `UseCase/Extract/LSP.hs` (per-file interval index; module fallback; outside-build counter logged once). Verify: unit tests for the three reference scenarios.
- [x] 2.3 Add the port repro under `test-corpus/lsp-port-calls/` (shared with `lsp-call-hierarchy-coverage`) and an LSP fidelity test, pending without `typescript-language-server`: 0 unknown-endpoint drops, 3 `Module` nodes, 30 `contains` edges from `ThingRepository`, a `references` edge `use07 → findThingNumber07`. Verify: run in devenv with the server.
- [x] 2.4 Confirm the extraction cache key changes with the library version. Verify: a cached build followed by a build with the new binary re-extracts LSP files.
- [x] 2.5 CHANGELOG and the LSP explanation doc: what an LSP graph contains. Verify: doc diff reviewed.

## 3. Field check

- [ ] 3.1 Rebuild the repro and solario-core; record unknown-endpoint drops before and after in the change README. Verify: repro at 0; solario-core residue explained by `build-drop-diagnostics` output. (repro done: 162 -> 0, see README.md; solario-core rebuild pending the reporter)
