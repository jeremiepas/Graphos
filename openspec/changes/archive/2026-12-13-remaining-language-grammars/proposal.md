## Why

Issue #158 is down to its last extensions. `.nix` is routed to a `nix` grammar that is not linked, so
every Nix file logs a `No grammar for nix` warning and becomes a bare node, and `.swift`, `.dart`,
`.lua`, `.zig`, `.m`, `.mm`, `.jl` and `.ps1` are listed as code but have no extractor at all: without
their language server on `PATH` each file is a bare stub with no symbol. Repositories in these
languages (iOS/macOS apps, Flutter apps, Neovim plugins, Julia packages, Zig libraries, PowerShell
modules, Nix flakes) come out as a list of file names. The workflow these files enter is the
full-pipeline extraction (`docs/workflows/01-full-pipeline`, extract stage).

Every one of these grammars can be brought to the ABI the embedded runtime accepts (9–11): with the
tree-sitter CLI 0.16.9 the current upstream `grammar.js` of each of them generates at ABI 11, a few
after the same narrowing of Unicode property classes that Elixir and HCL already carry. So the issue
can close with every extension resolved to a linked grammar and none left as a stub.

## What Changes

- Vendor eight tree-sitter grammars under `vendor/` at ABI 11, regenerated with CLI 0.16.9 from
  pinned upstream revisions, compiled into the library and bound in `Vendored.hs`:
  `tree-sitter-nix`, `tree-sitter-lua`, `tree-sitter-zig`, `tree-sitter-julia`,
  `tree-sitter-swift`, `tree-sitter-dart`, `tree-sitter-objc` (serving `.m` and `.mm`) and
  `tree-sitter-powershell` (serving `.ps1` and `.psm1`).
- Route the new extensions to tree-sitter in `defaultExtractors` and the grammar registry; `.nix`
  keeps its route and now resolves.
- A per-grammar reshaping pass turns each grammar's definitions into the existing node kinds
  (`Function`, `Method`, `Class`, `Struct`, `Enum`, `Interface`, `Impl`, `Type`, `Module`,
  `Variable`, `Constant`, `Import`, `Macro`), with imports where the specifier is a literal:
  `require` (Lua), `@import` (Zig), `import` / `using` / `include` (Julia), `import` (Swift, Dart),
  `#import` / `#include` / `@import` (Objective-C, resolved like C includes), `Import-Module` /
  `using module` / dot-sourcing (PowerShell), `import <path>` (Nix).
- The `nix` exception disappears from the "every default extractor resolves to a linked grammar"
  requirement; a code extension with no extractor must be a declared file-level stub that logs no
  per-file warning.
- Extraction cache fingerprint gains the new grammar revisions, so cached stubs of these files are
  not reused.

## Capabilities

### New Capabilities

(none)

### Modified Capabilities

- `extraction`: one requirement per newly linked grammar (Nix, Lua, Zig, Julia, Swift, Dart,
  Objective-C, PowerShell); the linked-grammar requirement loses its `nix` exception; a new
  requirement that a code extension without an extractor is a declared stub with no per-file
  warning; the FFI-bindings requirement no longer lists `nix` as a known limitation.

## Impact

- `vendor/tree-sitter-{nix,lua,zig,julia,swift,dart,objc,powershell}/` (generated `parser.c`, the
  upstream `scanner.c` where there is one, the regenerated `grammar.js`, `LICENSE`), `vendor/README.md`.
- `graphos.cabal` (`c-sources`, `extra-source-files`), `Vendored.hs`, `Wiring.getGrammarPtr`.
- `Graphos.Domain.Config.Extraction` (`defaultExtractors`, `defaultFileExtensions`),
  `Extract/TreeSitter/Grammar.hs`, a new `Extract/TreeSitter/Reshape.hs`, `Convert.hs` tables,
  `Imports.hs` (Objective-C includes through the C resolver), `UseCase/Extract/Core.hs`
  fingerprint.
- Library size: the generated parsers add about 110 MB of C source (Julia 44 MB, Objective-C 23 MB,
  Swift 22 MB); each compiles in under 5 s and under 500 MB of resident memory with `gcc -O2`.
- Docs: `docs/reference/supported-file-types.md`, `CHANGELOG.md`.
