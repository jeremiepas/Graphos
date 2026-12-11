## 0. Prerequisite

- [ ] 0.1 Confirm `tree-sitter-missing-grammars` is merged (`getGrammarPtr "c"` returns a pointer and `.h` routes to `cpp` on the base branch); do not start otherwise

## 1. Tests first (check criteria)

- [ ] 1.1 Add failing `GrammarsSpec` cases for C/C++ declarations: tmux table entry, several declarators, prototype and `extern` excluded, local variable excluded at function granularity, nothing at file granularity; verify they fail with `devenv shell -- cabal test`
- [ ] 1.2 Add failing cases for `declared_type`/`initializer_kind` on C, TypeScript, JavaScript, Go and Rust per the spec scenarios, plus the two-file family query over an extraction
- [ ] 1.3 List the initialiser node types of the C, C++, TSX/TypeScript, Go and Rust grammars from their `node-types.json`/`parser.c` and record the final mapping table in the classifier's module header; verify each table row is covered by a unit test

## 2. Implementation

- [ ] 2.1 Make C/C++ `declaration` transparent and emit each file- or namespace-level `init_declarator` with the unwrapped identifier and `Constant`/`Variable` kind; verify 1.1 passes
- [ ] 2.2 Implement the pure initialiser classifier and the declared-type extraction, and merge both keys into the `extra` of module-level `Constant`/`Variable` nodes; verify 1.2 passes and existing `extra` keys are preserved
- [ ] 2.3 Bump the extraction cache fingerprint for the affected languages; verify a cached run re-extracts a `.ts` file once

## 3. Integration

- [ ] 3.1 Document `declared_type`, `initializer_kind` and the vocabulary in `docs/reference/graph-json.md` with the family query example; verify the page renders the table
- [ ] 3.2 Run the pipeline on tmux and verify one `struct cmd_entry` `Constant` per `cmd-*.c` file, including `cmd-attach-session.c`, `cmd-bind-key.c` and `cmd-list-commands.c`
- [ ] 3.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass
