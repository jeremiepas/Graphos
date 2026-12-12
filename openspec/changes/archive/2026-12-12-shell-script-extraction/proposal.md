## Why

GitHub issue #160 (split from #158, tier C): shell scripts never enter the graph — no node, no
warning. On nvm-sh/nvm `5e38bc0c` the 8 `.sh` files and 392 extensionless scripts (`nvm-exec`,
`bash_completion`, the urchin tests) are absent; the graph is 318 nodes of which 317 come from
markdown and text, and the project's three entry points (`nvm.sh`, `install.sh`, `nvm-exec`) are not
in it. `.sh`/`.bash` are in no extension list, and detection looks at extensions only, so an
executable `#!/usr/bin/env bash` file is invisible even once `.sh` is registered. Shell is the glue of
most repositories (install, CI, release scripts), so the gap hides entry points everywhere, not only
in shell projects.

## What Changes

- **Detection.** `.sh`, `.bash` and `.zsh` are code extensions. A file with no extension whose first
  line is a shell shebang (`sh`, `bash`, `zsh`, `dash`, `ksh`, directly or through `env`) is detected
  as a shell script.
- **Grammar.** Vendor `tree-sitter-bash` at ABI 11, link it as `bash`, route `.sh`, `.bash`, `.zsh`
  and shebang-detected scripts to it.
- **Symbols.** `function_definition` (both `f() {}` and `function f {}`) becomes a Function node.
- **Edges.** `source FILE` and `. FILE` with a literal path become `imports` edges to the sourced
  repository file; a command whose name is a function defined in the same file or in a sourced file
  becomes a `calls` edge.
- **Shebang mechanism, reusable.** Other interpreters (`python`, `node`, `ruby`, `perl`) are mapped
  through the same table to their existing grammars, so an extensionless `#!/usr/bin/env python3`
  script is also extracted.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `multi-format-input`: detection classifies extensionless files by shebang.
- `extraction`: bash grammar binding, default extractors for `.sh`/`.bash`/`.zsh`, shell function
  nodes and `calls` edges.
- `import-resolution`: `source` / `.` commands resolve to repository files.

## Impact

- Code: `vendor/tree-sitter-bash`, `graphos.cabal`, `Extract/TreeSitter/Vendored.hs`,
  `Infrastructure/Wiring.hs` (`getGrammarPtr`), `Domain/Config/Extraction.hs` (`fecCode`,
  `defaultExtractors`), `Extract/TreeSitter/Grammar.hs`, `UseCase/Detect.hs` (shebang
  classification, already reading leading lines for provenance), `UseCase/Extract/Core.hs`
  (dispatch by effective language instead of raw extension), `Extract/TreeSitter/Convert.hs`,
  `Extract/TreeSitter/Imports.hs`.
- Graphs gain shell nodes on nearly every repository; extraction of a large extensionless test tree
  (nvm: 444 files) adds work proportional to its size.
- No new Hackage dependency. Related: #158, #119 (runtime grammars as an alternative to vendoring).
