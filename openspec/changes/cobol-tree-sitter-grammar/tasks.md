## 1. Grammar at ABI 11 (gates)

- [ ] 1.1 Recover the free-format scanner and shim from `scanner/` of this change into a scratch copy of `tree-sitter-cobol` `550020d`. Check: the ABI-14 build parses `test-corpus/cobol-sample/util.cob` with the free variant without an `ERROR` root.
- [ ] 1.2 Route 1 of design D1: rewrite `parser.c` into the ABI-11 layout and compare trees with the ABI-14 build on the fixture and the 268 CobolCraft files. Record in `README.md` the fields removed, the number of identical trees, size, compile time and peak memory. Check: 273 of 273 identical. **Stop rule:** any difference → route 2, then route 3; all fail → stop and record.
- [ ] 1.3 Vendor the result under `vendor/tree-sitter-cobol/` (LICENSE, `grammar.js`, `parser.c`, scanner, shim), add `c-sources` / `extra-source-files` (and `-O1` if 1.2 requires it), record it in `vendor/README.md`. Check: `grep LANGUAGE_VERSION` shows 11 or lower and `devenv shell -- cabal build all --flag dev` passes.

## 2. Binding and extraction

- [ ] 2.1 Bind both variants in `Extract/TreeSitter/Vendored.hs`, remove `cobol` from `builtInExtractorGrammars`, parse in `Wiring.parseWithConfiguredGrammar` with the variant of the chosen format. Check: the two "parses without an error root" scenarios pass as unit tests.
- [ ] 2.2 Take programs, functions and labels from the tree with the per-file lexical fallback of design D3; keep sites lexical. Check: `tests/Graphos/Infrastructure/Extract/CobolSpec.hs` passes unchanged.
- [ ] 2.3 Count error regions on the module node and log the INFO line; bump the COBOL extractor version in the cache key. Check: the two parse-error scenarios pass.

## 3. Close-out

- [ ] 3.1 Run the full suite and the `cobolcraft` oracle; record times, binary growth and the share of files with parse errors in `README.md`. Check: every threshold met and CI green.
- [ ] 3.2 Update `docs/tutorials/cobol.md`, `docs/reference/supported-file-types.md` and `CHANGELOG.md`. Check: the documentation link tests pass.
- [ ] 3.3 Run `openspec validate cobol-tree-sitter-grammar --strict`. Check: valid.
