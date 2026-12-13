## 1. Grammar at ABI 11 (gates)

- [x] 1.1 Recover the free-format scanner and shim from `scanner/` of this change into a scratch copy of `tree-sitter-cobol` `550020d`. Check: the ABI-14 build parses `test-corpus/cobol-sample/util.cob` with the free variant without an `ERROR` root.
  - Met: root `start`, two `program_definition` nodes (one error region, `IS RECURSIVE`). `README.md` §1.1.
- [x] 1.2 Route 1 of design D1: rewrite `parser.c` into the ABI-11 layout and compare trees with the ABI-14 build on the fixture and the 268 CobolCraft files. Record in `README.md` the fields removed, the number of identical trees, size, compile time and peak memory. Check: 273 of 273 identical. **Stop rule:** any difference → route 2, then route 3; all fail → stop and record.
  - Route 1 failed before any tree could be compared: an ABI-11 reduce action holds an 8-bit production id, the table uses 558, and 341 of its field maps conflict pairwise, so no renumbering fits (`route1/production_ids.py`). Route 2 (CLI 0.16.9) emits the same 8-bit field and did not finish (stopped after 37 min at 1.1 GB, after the 2-hour run of `cobol-language-support`). Route 3 taken: a second runtime, tree-sitter v0.24.7, every symbol prefixed `graphos_ts14_`. Tree equality of the Graphos build against `ts_node_string` of the unprefixed ABI-14 build: 273 of 273 (`tree-equality/run.sh`). Size, compile time and peak memory in `README.md` §1.2.
- [x] 1.3 Vendor the result under `vendor/tree-sitter-cobol/` (LICENSE, `grammar.js`, `parser.c`, scanner, shim), add `c-sources` / `extra-source-files` (and `-O1` if 1.2 requires it), record it in `vendor/README.md`. Check: `grep LANGUAGE_VERSION` shows 11 or lower and `devenv shell -- cabal build all --flag dev` passes.
  - Route 3 changes the check: `LANGUAGE_VERSION` stays 14 (read by `vendor/tree-sitter-abi14`, also vendored), and `cabal build all` passes. No `-O1`: `parser.c` compiles at `-O0` by its own pragma, 0.45 GB peak.

## 2. Binding and extraction

- [x] 2.1 Bind both variants in `Extract/TreeSitter/Vendored.hs`, remove `cobol` from `builtInExtractorGrammars`, parse in `Wiring.parseWithConfiguredGrammar` with the variant of the chosen format. Check: the two "parses without an error root" scenarios pass as unit tests.
  - Bound in `Extract/TreeSitter/CobolGrammar.hs` instead of `Vendored.hs`: an ABI-14 `TSLanguage` is no `Ptr Language` of the embedded runtime, so the binding is one parse function of the second runtime. `Wiring.hasLinkedGrammar` counts `cobol` as linked. `CobolGrammarSpec` "Compiled COBOL grammar".
- [x] 2.2 Take programs, functions and labels from the tree with the per-file lexical fallback of design D3; keep sites lexical. Check: `tests/Graphos/Infrastructure/Extract/CobolSpec.hs` passes unchanged.
  - Programs and labels from the tree; `FUNCTION-ID` stays lexical (the grammar's start rule has no `function_definition`). D3 amended (design.md): the per-file rule would have kept about 91 of CobolCraft's 463 labels, so the lexical fallback is per line (a lexical label is kept on every line the tree did not parse as part of a procedure division); programs fall back per file when the tree's program names differ from the lexical ones (review of #390: was a count comparison). Fixed-format headers in area B that the grammar parses are now nodes (design D3). On CobolCraft: programs identical to the lexical reading in 268 files, 463 labels, none lost. `CobolSpec` unchanged now runs through the grammar (`cobolExtraction` parses).
- [x] 2.3 Count error regions on the module node and log the INFO line; bump the COBOL extractor version in the cache key. Check: the two parse-error scenarios pass.
  - `cobol_parse_errors`, `COBOL parse errors: N of M COBOL files parsed with errors`, `cobolResolutionVersion` 3. The line is logged by the full pipeline's extract stage, not by watch mode's incremental pass.

## 3. Close-out

- [x] 3.1 Run the full suite and the `cobolcraft` oracle; record times, binary growth and the share of files with parse errors in `README.md`. Check: every threshold met and CI green.
  - Full suite 3,738 examples, 0 failures. Oracle unchanged: files 268/268, programs 631/631, `COPY` pairs 526/526, call pairs 602/618 (0.9741), Bunch MQ 18.3808 twice, LSP 182/182. 237 of 268 files parse with errors. Binary +13.75 MB (+11.1 %). CI green is checked on the pull request, not here.
- [x] 3.2 Update `docs/tutorials/cobol.md`, `docs/reference/supported-file-types.md` and `CHANGELOG.md`. Check: the documentation link tests pass.
- [x] 3.3 Run `openspec validate cobol-tree-sitter-grammar --strict`. Check: valid.
