## Why

The re-review of #390 (`cobol-tree-sitter-grammar`) left four follow-ups (#395). Two of them are
about failure: the COBOL parse is bounded by a Haskell `timeout` around a C call that the timeout
cannot stop, so a parse cut short by it leaks the node buffer C returns later, and the scanner
regression tests use the same `timeout`, so a scanner loop would hang the suite instead of failing
it. The other two are a symbol check that may read a stale object and wording that still says
program names come from the parse tree, which since the name check they do not, in effect.

## What Changes

- The COBOL parse is cancelled by the C side: Haskell hands C a cancellation flag that a watchdog
  sets at the time limit; C stops, frees what it built and returns. The Haskell `timeout` around the
  foreign call goes, and the call returns before any exception is acted on, so the node buffer is
  always released.
- The scanner regression parses run in a child process killed after a wall-clock limit, so a loop
  inside C fails the test.
- `scripts/check-ts-abi14-symbols.sh` checks the newest `cobol_grammar.o` of the build tree.
- CHANGELOG, tutorial and file-type reference say what the extractor does: program names are the
  lexical ones (the tree's are used only when they agree), sections and paragraphs come from the
  tree with the line reader filling its error regions.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: a COBOL parse that reaches its time limit ends, holds no memory afterwards and
  leaves the file to the lexical reading.

## Impact

- Code: `cbits/cobol_grammar.c` (cancellation flag), `Extract/TreeSitter/CobolGrammar.hs`,
  `tests/Graphos/Infrastructure/Extract/CobolGrammarSpec.hs`, `scripts/check-ts-abi14-symbols.sh`.
- Docs: `CHANGELOG.md`, `docs/tutorials/cobol.md`, `docs/reference/supported-file-types.md`.
- No configuration or output change for a parse that finishes in time.
