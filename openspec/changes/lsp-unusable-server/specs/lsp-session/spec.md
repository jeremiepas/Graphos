## ADDED Requirements

### Requirement: A server without documentSymbol is unusable

After a successful `initialize`, when the parsed capabilities have `documentSymbol=False`,
Graphos SHALL shut the session down and SHALL NOT send `textDocument/didOpen` for any file. It
SHALL log one WARN naming the server command, the `serverInfo` name and version when the server
sent them, the extensions of the session and the missing capability `documentSymbol`. Each file
of the session SHALL then be extracted as if no server were configured for its extension:
through tree-sitter when a grammar exists for it, otherwise as a stub node. In both cases each
file SHALL carry an `ExtractionError` with source `lsp` stating that the server advertised no
`documentSymbol`.

At the end of the build, Graphos SHALL log one line with the number of files that fell back from
LSP, grouped by reason (`not found`, `connection failed`, `no documentSymbol`, `server died`).
When every code file of the build fell back, that line SHALL be a WARN and the process SHALL exit
with code 3 after writing its outputs, unless `--allow-lsp-fallback` is given, in which case it
SHALL exit 0.

#### Scenario: Capability-less TypeScript server falls back to tree-sitter
- **GIVEN** `.ts` in `mode: lsp` and a server that answers `initialize` with `capabilities: {}`
- **WHEN** Graphos builds a project of three `.ts` files
- **THEN** a WARN SHALL name the command and `documentSymbol`, the three files SHALL be extracted by the built-in TypeScript grammar, each SHALL carry an `ExtractionError` with source `lsp`, and the process SHALL exit 3

#### Scenario: Fallback accepted explicitly
- **GIVEN** the same project and `--allow-lsp-fallback`
- **WHEN** Graphos builds it
- **THEN** the graph SHALL be the same and the process SHALL exit 0

#### Scenario: Partial fallback does not fail the run
- **GIVEN** `.ts` files served by a capability-less server and `.py` files extracted by tree-sitter
- **WHEN** Graphos builds the project
- **THEN** the summary line SHALL count the `.ts` files under `no documentSymbol` at INFO and the process SHALL exit 0

#### Scenario: lservers reports the server as unusable
- **WHEN** `graphos lservers` runs with a server that advertises no `documentSymbolProvider`
- **THEN** its row SHALL read `unusable (no documentSymbol)`
