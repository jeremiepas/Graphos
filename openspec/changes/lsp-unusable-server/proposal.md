# lsp-unusable-server

## Why

Field feedback (2026-12-16): with only TypeScript 7 installed, `typescript-language-server`
answers `initialize` with no capability. Graphos logs
`documentSymbol=False references=False callHierarchy=False workspaceSymbol=False`, extracts zero
symbols from every file, writes a one-node graph and exits 0. Nothing tells the user the build
is empty because of the server. A connection that fails outright is already reported and its
files fall back (`lsp-extraction`: "the caller SHALL fall back to tree-sitter or stub
extraction"); a connection that succeeds without `documentSymbolProvider` is not treated as a
failure, although no LSP extraction can come out of it.

## What Changes

- After `initialize`, a session whose server does not advertise `documentSymbolProvider` is
  unusable. Graphos shuts it down and logs a WARN naming the command, the server's
  `serverInfo.name`/`version` when given, the extensions it was started for, and the missing
  capability.
- The files of that session take the same path as files whose server is missing. They get
  tree-sitter extraction when a grammar exists for the extension. Otherwise they get the stub
  node, with an `ExtractionError` of source `lsp` that says the server advertised no
  `documentSymbol`.
- At the end of the build, one summary line counts the files that fell back from LSP and why.
  When every code file of the build fell back, the summary is a WARN and the run ends with
  exit code 3, a new code. `--allow-lsp-fallback` keeps exit 0.
- `graphos lservers` marks such a server `unusable (no documentSymbol)`.
- Docs: the TypeScript LSP how-to states that `typescript-language-server` needs the `typescript`
  package (tsserver) at 5.x or 6.x, and how to check it with `graphos lservers`.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `lsp-session`: a session without `documentSymbolProvider` is refused and its files fall back.

## Impact

- `UseCase/Extract/LSP.hs`: the post-connect check and the fallback path (shared with
  "connection failed").
- `graphos-lsp-extract`: parse `serverInfo` from the `initialize` result (additive, patch release).
- `app/Main.hs` / CLI: exit code 3 and `--allow-lsp-fallback`; documented in the CLI reference.
- `graphos lservers` output column.
