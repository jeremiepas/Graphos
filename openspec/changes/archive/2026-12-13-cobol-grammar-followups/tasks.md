## 1. Cancellation owned by C

- [x] 1.1 Add a `const size_t *cancel` parameter to `graphos_cobol_parse`: pass it to the parser, check it during the walk and after the parse, free and return NULL when set. Verify: `scripts/check-ts-abi14-symbols.sh` passes and the tree-equality script still reports 273 of 273.
  - Both checks pass (tree-equality harness updated for the new parameter).
- [x] 1.2 `CobolGrammar.parseCobol`: allocate the flag, watchdog thread sets it at 6 s, `safe` call inside `bracket`, no `timeout`. Verify: the "cancelled parse falls back to the lexical reading" example passes (flag set before the call).
  - The test suite's RTS is not threaded, so the watchdog cannot run there during a `safe` call (design D1): the runtime's own limit is passed through `parseCobolWithin` and tested mid-parse ("stops a parse at its time limit mid-parse, with no tree", 20,000 paragraphs at 2 ms); the flag is tested set before the call.

## 2. Tests and tooling

- [x] 2.1 Run the scanner regression parses of `CobolGrammarSpec` in a forked child with a 10 s kill. Verify: the examples pass, and a deliberately hanging child (a sleep) is reported as a failure by the helper's own example.
  - The hanging child is a 30 s C `sleep` killed at 0.5 s.
- [x] 2.2 `scripts/check-ts-abi14-symbols.sh` picks the newest `cobol_grammar.o`. Verify: with two objects, the newer is checked (printed path).
  - The selection sorts by mtime (`find -printf '%T@'`); the script prints the object it checked.

## 3. Docs and close-out

- [x] 3.1 CHANGELOG, `docs/tutorials/cobol.md`, `docs/reference/supported-file-types.md`: program names are the lexical ones, the tree's taken only when they agree. Verify: documentation link tests pass.
- [x] 3.2 Full suite green; `openspec validate cobol-grammar-followups --strict` valid.
