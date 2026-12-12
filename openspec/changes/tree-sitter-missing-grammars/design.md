## Context

See proposal.md for the motivation. State of `main` (re-verified, the line numbers in #158 are
older):

| Table | Where | `.c` | `.h` | Scala / Elixir / Svelte / Vue |
|---|---|---|---|---|
| `defaultExtractors` | `Domain/Config/Extraction.hs` | `c` | `c` | absent |
| `knownExtensions` | `Infrastructure/Extract/TreeSitter/Grammar.hs` | `c` | `cpp` | absent |
| `getGrammarPtr` | `Infrastructure/Wiring.hs` | not linked | (via config: not linked) | not linked |
| `fecCode` (detection) | `Domain/Config/Extraction.hs` | yes | yes | yes |

So `.c`/`.h` reach tree-sitter and fail per file; `.scala`, `.ex`, `.exs`, `.svelte`, `.vue` are
detected as code and fall to `ExtractStub` (`.sbt` is not in `fecCode` today and is
added). The runtime links tree-sitter 0.9, which accepts grammar ABI 9–11 only; `vendor/README.md`
documents how cpp, yaml, sql, c-sharp, perl and tsx were vendored. `preproc_include` is already
mapped to `Import` in `Convert.hs`, and `GrammarsSpec` asserts the C++ `Import` node exists — but
nothing turns it into an edge (`docs/reference/supported-file-types.md`: "isn't resolved").

## Goals / Non-Goals

**Goals:**
- C, Scala and Elixir compiled in; Svelte and Vue without a new grammar.
- `#include` edges for C and C++ through one resolver.
- A test that keeps `defaultExtractors` and `getGrammarPtr` consistent.

**Non-Goals:**
- Nix: no ABI-11 grammar has been identified; it stays listed with the startup warning (existing
  "Known Limitation" of the `extraction` spec).
- Swift, Dart, Lua, Zig, Julia, Objective-C, PowerShell: stay stubs.
- Macro expansion, compile_commands.json, CMake include paths.
- Top-level declaration shapes (`declaration-symbol-shapes`, which builds on the C grammar here).
- `<template>`/`<style>` structure of components.

## Decisions

### D1. Vendor C, Scala and Elixir (Infrastructure)

| Option | Verdict |
|---|---|
| Vendor `src/parser.c` (+ scanner) at an ABI-11 revision, as for cpp/sql | **Chosen**: same recipe, offline, no runtime dependency |
| Hackage `tree-sitter-c` package | Rejected: none compatible with `tree-sitter-0.9` |
| Runtime `.so` grammar (custom-extractors, #119) | Rejected as default: users would have to build grammars; stays the escape hatch |
| Regenerate `parser.c` from `grammar.js` with CLI 0.16.9 when no ABI-11 revision exists | Fallback per grammar, as done for sql |

tree-sitter-c is older than ABI 12, so an ABI-11 revision exists. For Scala and Elixir the vendoring
task first records the chosen revision and its `LANGUAGE_VERSION`; Elixir's `def`/`defmodule` are
`call` nodes, so `Convert.hs` gains a target-name rule (`defmodule` → module, `def`/`defp`/`defmacro`
→ Function, `alias`/`import`/`require`/`use` → Import) instead of node-type matches.

### D2. `.h` uses the C++ grammar (Domain config)

| Option | Verdict |
|---|---|
| `.h` → `cpp` | **Chosen**: C++ parses C headers well enough for declarations; header-only C++ libraries (fmt) are the dominant `.h` case |
| `.h` → `c` | Rejected: templates, namespaces and classes would parse to `ERROR` |
| Sniff each header for C++ tokens | Rejected: a heuristic per file for little gain |

### D3. One include resolver for C and C++ (Infrastructure, `Imports.hs`)

A new `ImportLang` case reads the `path` child of `preproc_include` (`string_literal` or
`system_lib_string`) as an import site; `resolveImportSites` resolves it against the including
directory and the include roots (spec: "C and C++ include resolution"). Include roots are computed
once per build from the detected file list.

| Option | Verdict |
|---|---|
| Resolver in `Imports.hs`, like Go/Rust/Ruby/Java/Kotlin | **Chosen**: existing seam, existing statistics |
| Quoted-specifier path in `Convert.hs` (TS rules) | Rejected: `.js`→source rewrites and `index.<ext>` make no sense for headers |
| Read `compile_commands.json` / CMake | Rejected for now: build-system coupling; heuristic roots cover the issue's corpora |

C++ is included because its `Import` nodes are orphans today, a violation of "Cross-file
connectivity"; the resolver is the same.

### D4. Svelte and Vue via script blocks (UseCase dispatch + Infrastructure)

| Option | Verdict |
|---|---|
| Cut `<script>` blocks, parse with the vendored tsx/typescript grammar, shift line numbers | **Chosen**: no new grammar, imports resolve like TS for free |
| Vendor tree-sitter-svelte / tree-sitter-vue | Rejected: they only split the file; the script still needs the TS parser (injection), which the 0.9 runtime does not do |
| Leave as stubs | Rejected: #158 lists 74 component files with nothing |

The block locator is a pure function (Domain or UseCase) returning `(offset, lang, text)` triples;
the Infrastructure parser runs on each block and the converter adds the line offset. The module node
id stays the component path, so imports *to* a component (`import Cart from './Cart.vue'`) already
resolve.

### D5. Consistency test (tests)

`GrammarsSpec` enumerates `defaultExtractors` and checks each tree-sitter grammar against
`getGrammarPtr` or the built-in set (`markdown`, `svelte`, `vue`), with `nix` as the only listed
exception.

## Risks / Trade-offs

- [No ABI-11 revision of tree-sitter-scala or tree-sitter-elixir builds with CLI 0.16.9] → the task
  stops and records it; that language moves to the runtime-grammar path (#119) and this change's
  spec is amended for it before apply continues. C, Svelte and Vue are unaffected.
- [Old grammar revisions miss recent syntax (Scala 3 indentation, Elixir sigils)] → files still get
  a module node and partial symbols; `ERROR` subtrees are already tolerated by `Convert.hs`.
- [Heuristic include roots resolve a quoted include to the wrong same-named header] → directory of
  the including file wins first; ambiguity is counted, not guessed silently.
- [Graph shape changes on existing C++ corpora (new `imports` edges)] → expected; noted in release
  notes.

## Migration Plan

Additive. The extraction cache fingerprint changes for `.c`, `.h`, `.cpp` family, `.scala`, `.sbt`,
`.ex`, `.exs`, `.svelte`, `.vue`, so cached extractions of those files are redone once. Rollback is
reverting the change; no stored format changes.

## Verification

`devenv shell -- cabal build --flag dev` (warnings as errors) and `devenv shell -- cabal test`
(GrammarsSpec, ImportsSpec, the new component-block spec). End to end on ugrep `f2cc252`, fmt
`4ed3535`, scala-play-realworld `4dffcb6`, elixir-phoenix-realworld `8620fb2`, sveltejs/realworld
`df79670`, nuxt/movies `4d05739`: zero `No grammar for` lines and the stub-coverage section of
`GRAPH_REPORT.md` lists none of the touched extensions.

## Implementation notes (deviations found while applying)

- **Elixir revision (D1).** No published revision of `tree-sitter-elixir` is
  at ABI 11 (elixir-lang starts at 13, the older ananthakumaran grammar at
  12), so the D1 fallback applies: `parser.c` is regenerated from upstream
  `549a016` with CLI 0.16.9. CLI 0.16.9 rejects Unicode property classes
  (`\p{ID_Start}`, `\p{ID_Continue}`, `\p{Ll}…`), so three regular expressions
  of `grammar.js` are narrowed to Latin ranges (recorded in
  `vendor/README.md`, the patched `grammar.js` is vendored). Identifiers
  outside those ranges parse as `ERROR`. C is `99151b1` and Scala `211bb72`,
  the last upstream revisions at ABI 11.
- **Elixir and C specifiers through one pre-pass.** The type-driven tables of
  `Convert.hs` cannot tell `def` from any other `call`, nor a struct
  definition from a reference, so `Convert.normalizeTree` renames the nodes
  before the walk: Elixir `call`s whose `target` is a definition macro become
  synthetic types with a leading `name` child, and a C/C++
  `struct`/`union`/`enum` specifier without a `body` becomes
  `<type>_reference`. The latter also applies to C++ files: a body-less
  `struct x` there stops being a `Struct` node. Elixir's root `source` is a
  module type.
- **Include context (D3).** The include roots and the C/C++ file index are
  two new `ImportContext` fields (read back as empty from a context saved
  before them), so resolution is a pure lookup in the detected file list
  rather than a disk probe. Because a new header can change where an
  unchanged file's include resolves, the cache key of every C/C++ file
  carries a digest of that context: adding or removing a C/C++ file
  re-extracts the C/C++ files. Watch mode resolves against the context of the
  last full build. The resolution statistics are a `c_includes` count on each
  module node, summed into a `[resolve] c/c++ includes` build log line.
- **Components (D4).** The block locator is `Graphos.Domain.ComponentScript`;
  `Infrastructure.Extract.TreeSitter.Component` gathers the shifted top-level
  nodes of every block under one synthetic `program` root, so the component
  has a single module node. `.svelte`/`.vue` are `tree-sitter` entries with
  grammar `svelte`/`vue`, served by the port like `markdown`
  (`builtInExtractorGrammars`); they are also listed in `knownExtensions`.
  Imports keep the TypeScript shape and are bound to `store.ts` by the
  existing corpus pass (`ImportResolution`, which already treats `.vue` and
  `.svelte` as importers).

### Review of PR #351 (second round)

- **C/C++ node ids include the extension.** `Core.sourceStem` keeps the full
  file name for the C/C++ family, so `foo.c` / `foo.h` (and `foo.cpp` /
  `foo.h`) in one directory no longer share node ids; other languages keep the
  extension-less stem, so their ids are unchanged. The fingerprint token
  `idScheme` moves to 4.
- **Include lookup order.** The including file's nearest enclosing `include/`
  directories are searched right after its own directory (step 2), then the
  repository root and `src/`; the remaining `include/` directories are
  searched together, and two or more hits make the include *ambiguous*: it is
  counted (`c_includes.ambiguous`, the `[resolve] c/c++ includes` log line)
  and points to `external:<path>` instead of a guessed header
  (`IncludeResolution`). `includeResolutionVersion` is 2.
- **External header ids carry the language** (`External:c:<path>`); the
  `external:<path>` label and `source_file` are unchanged. Python's ids are
  untouched.
- **Scala and Elixir imports get edges** (import-resolution, "Cross-file
  connectivity"). Scala joins the JVM resolver (`LangScala`: `.scala` then
  `.java`, `src/main/scala` roots), with selector and `_` wildcard expansion.
  Elixir resolves a module name by the Mix convention to the `defmodule` node
  of `lib/<underscored>.ex` (or `test/support`) under the nearest `mix.exs`,
  else `external:<module>` with an `elixir:`-qualified id. Like the Go, Ruby
  and JVM resolvers, these look on disk.
- **Forward declarations.** `class_specifier` joins the body-less rule, so
  `class Fwd;` and `struct fwd;` behave alike.
- **Watch mode** prunes the C/C++ files deleted since the last full build
  from the saved include index.
- `.inl`, `.ipp`, `.tpp` are C++ files (cpp grammar, include targets).
- Not done: the extra empty `Module` node of a Scala `package` clause (shared
  with Go's `package_clause`), and keeping every directive's `via` on a merged
  edge (the first one is kept).
