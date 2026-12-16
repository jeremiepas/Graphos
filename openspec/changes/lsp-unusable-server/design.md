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
