## 0. Prerequisite

- [x] 0.1 Confirm `tree-sitter-missing-grammars` is merged (`getGrammarPtr "c"` returns a pointer and `.h` routes to `cpp` on the base branch); do not start otherwise — merged as #351 (`dbdb3e33`); `GrammarsSpec` "routes .c to c and .h to cpp" and "C: module, struct, function and include" pass on the base branch

## 1. Tests first (check criteria)

- [x] 1.1 Add failing `GrammarsSpec` cases for C/C++ declarations: tmux table entry, several declarators, prototype and `extern` excluded, local variable excluded at function granularity, nothing at file granularity; verify they fail with `devenv shell -- cabal test` — `describe "declaration-symbol-shapes"` in `GrammarsSpec`, also covering include guards, namespaces, `extern "C"`, variable templates, locals at `fine` granularity and class members; before the implementation `--match "declaration-symbol-shapes"` ran 27 examples, 15 failures (the exclusion cases and the pure classifier passed)
- [x] 1.2 Add failing cases for `declared_type`/`initializer_kind` on C, TypeScript, JavaScript, Go and Rust per the spec scenarios, plus the two-file family query over an extraction — same block; the export marker is checked to survive the merge, and a grouped Go declaration carries no shape (design: Go)
- [x] 1.3 List the initialiser node types of the C, C++, TSX/TypeScript, Go and Rust grammars from their `node-types.json`/`parser.c` and record the final mapping table in the classifier's module header; verify each table row is covered by a unit test — table in the header of `Infrastructure/Extract/TreeSitter/Shape.hs` (from the `_expression` supertype and the binding's `value` field of vendored c/cpp/tsx, Hackage typescript 0.5.0.3, go 0.5.0.3, rust 0.1.0.2); `ShapeSpec` pins every row and checks every kind is covered

## 2. Implementation

- [x] 2.1 Make C/C++ `declaration` transparent and emit each file- or namespace-level `init_declarator` with the unwrapped identifier and `Constant`/`Variable` kind; verify 1.1 passes — `declaration` was already not whitelisted (walked through); `normalizeTree` renames file-scope `init_declarator`s to `c_constant_declarator` / `c_variable_declarator` (design D1, "As implemented")
- [x] 2.2 Implement the pure initialiser classifier and the declared-type extraction, and merge both keys into the `extra` of module-level `Constant`/`Variable` nodes; verify 1.2 passes and existing `extra` keys are preserved — `Shape.bindingShape`, merged in `rnFinalNode` for the bindings `moduleLevelBindings` finds outside function bodies and Rust `impl`/`trait` bodies
- [x] 2.3 Bump the extraction cache fingerprint for the affected languages; verify a cached run re-extracts a `.ts` file once — `declShapes=2` (`declarationShapesVersion`; `1` on the first push of #353) in `extractionConfigFingerprint`, pinned in `CacheSoundnessSpec`; a `graphos` run on a cache written by the previous binary re-extracted `h.ts` (its `handlers` node gained both keys), and a second run kept them

## 3. Integration

- [x] 3.1 Document `declared_type`, `initializer_kind` and the vocabulary in `docs/reference/graph-json.md` with the family query example; verify the page renders the table — section "Declaration shapes in node `extra`"; the `jq` query was run on the tmux graph
- [x] 3.2 Run the pipeline on tmux and verify one `struct cmd_entry` `Constant` per `cmd-*.c` file, including `cmd-attach-session.c`, `cmd-bind-key.c` and `cmd-list-commands.c` — tmux `264e749`: all 61 command files (the 63 `cmd-*.c` less `cmd-find.c` and `cmd-queue.c`, which define no command) hold their entries, 92 in all, matching a `grep` of the sources; the three named files each hold one with `declared_type = "struct cmd_entry"`, `initializer_kind = "aggregate"`
- [x] 3.3 Run `devenv shell -- cabal build --flag dev && devenv shell -- cabal test` and verify both pass — `cabal build all` and `cabal test graphos-test` with `flags: +dev` from `cabal.project.local`

## 4. Review follow-ups (#353)

- [x] 4.1 Name C/C++ declarators through the declarator chain only (reference, parenthesised, function, pointer declarators), never the initialiser; verify `int &ref = x` gives `ref`, two function-pointer globals get distinct ids, and fmt `test/format-test.cc:2933` gives `external_instance` — `cDeclaratorName`; `GrammarsSpec` cases; fmt checked
- [x] 4.2 Skip declarations with a parse error outside their initialisers or named by a keyword; verify fmt `core-test.cc:316`, `core.h:348`, `format.h:2217`, `format-impl-test.cc:48` give no node — fmt Constant/Variable nodes 138 → 98, the 40 removed being misparses (32 typed by an `FMT_*` macro); tmux keeps its 92 command entries (an error inside the initialiser does not count) and loses 6 macro-typed declarations
- [x] 4.3 Drop the `satisfies` claim (not parsed by the pinned TS grammars) — `Shape.hs`, `graph-json.md`, design
- [x] 4.4 `*const` on the pointer nearest the name gives `Constant`; `const char *p` stays `Constant`; documented in the spec delta and `graph-json.md`
- [x] 4.5 `declared_type` of a specifier with a body is its header (`struct pt`, `struct <anonymous>`)
- [x] 4.6 TS/JS shapes only outside blocks; Go `&T{…}` looked through — `moduleLevelBindings`, `Shape.initializerKindOf`; `declShapes` bumped to 2
