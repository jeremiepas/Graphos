## Why

GitHub issue #158 lists the languages that tree-sitter mode leaves as bare nodes. PHP, Perl, C#,
Kotlin and Java are done (PR #134, #256), but the rest still empties real code bases: `.c` and `.h`
route to a grammar named `c` that `getGrammarPtr` does not link, so every C file logs
`No grammar for c` and becomes one node with no kind (ugrep: 0 of 25 `.c` parsed; fmtlib/fmt is
header-only and invisible). Scala (171 files on scala-play-realworld), Elixir (70), Svelte (24) and
Vue (50) have no default extractor at all. And `#include` never becomes an `imports` edge, so C and
C++ repositories have no import graph (#164, "Expected"). Graphos now has the vendoring recipe
(`vendor/README.md`), the stub-coverage report and the call graph; the missing grammars are the
remaining gap.

## What Changes

- **C grammar.** Vendor `tree-sitter-c` at ABI 11, link it as `c`; `.c` files produce function,
  struct, enum, typedef and include nodes.
- **`.h` routes to the C++ grammar.** The default extractor for `.h` uses `cpp` (which parses C
  headers), matching the grammar registry that already says `cpp`; the two tables stop disagreeing.
- **`#include` resolution.** Quoted includes (`#include "x.h"`) of C and C++ files resolve to the
  repository file they name (relative to the including file, then to include roots found in the
  tree); angle includes (`#include <stdio.h>`) become external nodes. One `imports` edge per
  including file and target. The `Import` nodes C++ already emits stop being orphans.
- **Scala and Elixir grammars.** Vendor `tree-sitter-scala` and `tree-sitter-elixir` at ABI 11;
  register `.scala`, `.sbt`, `.ex`, `.exs` as tree-sitter extensions.
- **Svelte and Vue.** Extract the `<script>` blocks of `.svelte` and `.vue` files with the existing
  TypeScript/TSX parser, with line numbers of the original file; the component file is the module
  node, its script imports resolve like TypeScript imports.
- **No warning storm.** Every extension in `defaultExtractors` resolves to a linked grammar; a test
  enforces it.
- **Documentation.** `docs/reference/supported-file-types.md` and `vendor/README.md` updated.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: grammar bindings for C, Scala and Elixir; default extractors for `.c`, `.h`,
  `.scala`, `.sbt`, `.ex`, `.exs`, `.svelte`, `.vue`; script-block extraction for single-file
  components; every default extractor resolves to a linked grammar.
- `import-resolution`: C/C++ `#include` resolution to repository files and external headers.

## Impact

- Code: `vendor/` (three grammars), `graphos.cabal` (`c-sources`), `Extract/TreeSitter/Vendored.hs`,
  `Infrastructure/Wiring.hs` (`getGrammarPtr`), `Domain/Config/Extraction.hs` (`defaultExtractors`),
  `Extract/TreeSitter/Grammar.hs` (`knownExtensions`), `Extract/TreeSitter/Convert.hs` (node types),
  `Extract/TreeSitter/Imports.hs` (an include resolver).
- Graphs of C, C++, Scala, Elixir, Svelte and Vue corpora gain symbols and `imports` edges;
  community structure and query answers change on those corpora. The extraction cache fingerprint
  changes for the affected extensions.
- Binary size grows by three compiled parsers. No new Hackage dependency.
- Out of scope: Nix (still a declared missing grammar, see design), Swift, Dart, Lua, Zig and the
  other code extensions without a grammar; declaration-symbol shapes (`declaration-symbol-shapes`,
  which depends on this change).
