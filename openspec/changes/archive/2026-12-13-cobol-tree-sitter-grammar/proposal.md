## Why

`cobol-language-support` planned a vendored `tree-sitter-cobol` and shipped a line-based COBOL
extractor instead: Graphos embeds the tree-sitter runtime of ABI 9–11, every upstream revision of
`yutaro-sakamoto/tree-sitter-cobol` is ABI 14, and tree-sitter CLI 0.16.9 did not finish
regenerating the 30 MB parse table at ABI 11 within two hours (gate 1.2 of that change). The
lexical extractor meets every corpus threshold, but it recognises sections and paragraphs by the
shape of a line, has no data or statement structure, and leaves COBOL as the one language
`mode: tree-sitter` serves without a parse tree. A grammar gives `fine` granularity a real
structure and puts COBOL on the same footing as the other code languages.

## What Changes

- **An ABI-11 COBOL grammar**, obtained by one of three routes, tried in this order, each behind a
  measured gate: rewriting upstream's ABI-14 `parser.c` into the ABI-11 `TSLanguage` layout (the
  parse-table encoding is shared); regenerating with CLI 0.16.9 on a machine and time budget large
  enough to finish; or linking a second, symbol-prefixed tree-sitter runtime of ABI 14 for COBOL
  only.
- **Two-format scanner.** The free-format external scanner and its language shim written (and
  kept in history) by `cobol-language-support` gate 1.3 are vendored with the grammar.
- **Tree-backed definitions.** Programs, functions, sections and paragraphs come from the parse
  tree; `COPY`, `CALL` and `ENTRY` sites stay lexical (the hybrid of `cobol-language-support` D1),
  because pseudo-text and GnuCOBOL usages leave error regions that swallow them.
- **Parse-error reporting.** Files parsed with errors are counted on the module node and in one
  INFO line of the extract stage.
- No configuration change: `.cob`, `.cbl`, `.cpy` keep `mode: tree-sitter`, `grammar: cobol`.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: the COBOL extractor gains a compiled `cobol` grammar binding and reports parse
  errors; programs and labels come from the parse tree.

## Impact

- Code: `vendor/tree-sitter-cobol/` (about 30 MB of parser source), `graphos.cabal`
  (`c-sources`), `Extract/TreeSitter/Vendored.hs`, `Infrastructure/Wiring.hs`,
  `Infrastructure/Extract/Cobol.hs`, `Domain/Config/Extraction.hs` (`cobol` leaves the built-in
  grammars).
- Build: a longer `ci:build` and a larger binary, measured in task 1.
- The `cobolcraft` CI job and its oracle stay unchanged and guard against regressions.
