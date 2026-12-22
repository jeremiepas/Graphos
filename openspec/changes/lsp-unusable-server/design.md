## Context

`UseCase/Extract/LSP.hs` connects one session per server command. `Left err` from
`epConnectLSP` marks every file with `lspFailure`; `Right handle` proceeds to `workspace/symbol`
or per-file `documentSymbol` whatever the capabilities say. A server that advertises nothing
returns no symbols, so each file becomes an empty extraction without error.

## Goals / Non-Goals

**Goals:** an empty LSP build is never silent; files still get the best extraction available.

**Non-Goals:** supporting the TypeScript 7 native server (`tsgo --lsp`); it can be configured as
any `lsp:` command once it advertises `documentSymbol`. Probing capabilities per request.

## Decisions

### D1. Decide on the advertised capability, not on empty results

A file can legitimately have no symbols; a server that does not advertise `documentSymbol`
cannot produce any. Rejected: "zero symbols in every file" as the signal. It needs the whole
build and misfires on tiny projects.

### D2. Reuse the missing-server path

The fallback already exists for a missing command (tree-sitter or stub). The new reason joins
it, so behaviour is the same whatever the cause. Rejected: failing the build at once. A mixed
project would lose its other languages.

### D3. Exit 3 only when nothing used LSP

A CI job asked for LSP and got none: that should fail visibly. A partial fallback is reported
but does not fail, since tree-sitter gives a usable graph. Exit 3 is unused today (1: pre-flight
and errors, 2: heap exhaustion). The flag covers users who accept the fallback.

## Risks / Trade-offs

- [A CI that ran LSP mode without a server now fails] → the CHANGELOG names the flag; the
  failure is the point.
- [Servers that support `documentSymbol` without advertising it] → none known; `call_hierarchy:
  on` already exists for the call case, and a similar override can follow if one appears.

## Implementation notes (deviations and readings)

- **"Every code file" (D3, exit code 3).** The verdict counts the code files routed to a
  structural extractor (tree-sitter, LSP or command), except the data formats read as one node at
  file granularity (`.json`, `.yaml`, …) and the files of the stub route. Without that exclusion a
  TypeScript project with a `package.json`, a `tsconfig.json` or its own `graphos.yaml` could never
  reach exit 3. `.py` files extracted by tree-sitter still count, so the partial scenario exits 0.
  Implemented by `lspVerdictFiles` / `lspFallbackTotal` in `UseCase/Extract/Core.hs`; the pipeline
  reads it from the files carrying an `lsp` extraction error (`prLspFallbackTotal`).
- **Reasons.** `not found` covers the group of an extension in `mode: lsp` that no server is known
  for (it used to give silent stubs) and a server that disappears between grouping and connecting.
  A configured command that is not on `PATH` still fails at process start, so it is counted as
  `connection failed`, with the spawn error as message.
- **Same path for every reason (D2).** Connection failures and dead servers used to give stub nodes
  with an `lsp` error; they now get the tree-sitter fallback too, with the same error. The fallback
  grammar is the one the `extractors` entry names, else the built-in entry's grammar for the
  extension (a `.ts: { mode: lsp }` entry names none and falls back to `typescript`). Fallback
  extractions are not written to the extraction cache.
- **Library.** `serverInfo` is parsed into a new `ServerInfo` type and a new `LSPClient` field
  (`lspServerInfo`), not into `ServerCapabilities`, so code that builds `ServerCapabilities`
  positionally keeps compiling (graphos-lsp-extract 0.2.2.0).
- **`graphos lservers`.** It now starts each server found on `PATH` once (30 s for `initialize`),
  one row per command with all its extensions, and prints `usable (…)`,
  `unusable (no documentSymbol)` or `not started: <reason>`.
- **Single-file extraction** (`extractFromFile`) refuses a session without `documentSymbol` the
  same way and returns a stub with the `lsp` error.
- **How-to.** No TypeScript LSP how-to existed; it is new as `docs/workflows/20-typescript-lsp.md`.
