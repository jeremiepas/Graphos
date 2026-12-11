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
