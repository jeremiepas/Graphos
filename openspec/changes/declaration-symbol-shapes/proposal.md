## Why

GitHub issue #164, section 3 (sections 1 and 2 are covered by `python-import-resolution` and
`function-call-graph`). Code bases that register commands, handlers or plugins as *data* — one file
per command, each defining a table entry — have no symbol that tells a consumer the files belong
together. tmux declares one command per file, `cmd-<name>.c`, each defining
`const struct cmd_entry cmd_<name>_entry = { … }`; 62 files are entry points, and a per-file
classifier rejected 49 of 59 because nothing in the graph links them. The signal that would let one
accepted file vouch for its siblings is the *shape* of the symbols a file declares: a top-level
constant named `cmd_*_entry`, of type `struct cmd_entry`, initialised with an aggregate. Today the
graph holds no such symbol: C is a bare node (fixed by `tree-sitter-missing-grammars`), and even with
a C grammar a top-level `declaration` is not in the emitted node types, while for the languages that
do emit module-level constants (TS/JS, Go, Rust) nothing records what they are initialised with.

**Depends on `tree-sitter-missing-grammars`** (the C grammar and `.h` routing); this change cannot be
applied before it.

## What Changes

- **C/C++ top-level declarations with an initialiser become nodes.** At function granularity, a
  translation-unit-level (or namespace-level) declaration with an initialiser yields one node per
  declarator: kind `Constant` when `const`/`constexpr`-qualified, `Variable` otherwise. Declarations
  without an initialiser (prototypes, `extern`) stay out.
- **Shape metadata on module-level constants and variables.** Every top-level `Constant`/`Variable`
  node of C, C++, TypeScript/JavaScript, Go and Rust carries `extra.declared_type` (the written type,
  when present) and `extra.initializer_kind`, from one cross-language vocabulary: `aggregate`,
  `array`, `string`, `number`, `boolean`, `function`, `call`, `reference`, `other`.
- **Documentation.** `docs/reference/graph-json.md` documents the two keys and the vocabulary, with
  the tmux grouping query as an example.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: top-level C/C++ declarations with initialisers as symbol nodes; declared-type and
  initialiser-kind metadata on module-level constants and variables.

## Impact

- Code: `Infrastructure/Extract/TreeSitter/Convert.hs` (C/C++ `declaration` handling, an
  initialiser classifier per grammar), tests in `GrammarsSpec`, `docs/reference/graph-json.md`.
- Graphs of C/C++ corpora gain constant/variable nodes (tmux: one per `cmd-*.c` at least); other
  languages gain two `extra` keys on existing nodes, no new nodes. Cache fingerprint bumps once.
- Out of scope: grouping files into families inside Graphos (consumers do it), Python module-level
  assignments, values of designated fields (`.name = "attach-session"`).
