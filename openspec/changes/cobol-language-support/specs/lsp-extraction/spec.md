## ADDED Requirements

### Requirement: Default language server for COBOL

The LSP server map SHALL map `.cob`, `.cbl` and `.cpy` to the SuperBOL language server: command
`superbol-free`, arguments `lsp`, language id `cobol`. The mapping SHALL be used when an extractor
entry for one of these extensions sets `mode: lsp` and `graphos.yaml` has no `lsp:` entry for it;
an `lsp:` entry SHALL override it, and an empty `command` SHALL disable it, as for every other
extension. When the command is not on `PATH`, the files SHALL fall back as they do for any missing
server, and the log SHALL name `superbol-free` and the extension. The three extensions SHALL share
one server session per build.

#### Scenario: LSP mode needs no lsp entry
- **WHEN** `graphos.yaml` sets `extractors: { ".cob": { mode: lsp, language_id: cobol } }`, has no `lsp:` section, and `superbol-free` is on `PATH`
- **THEN** Graphos starts `superbol-free lsp`, opens `.cob` files with language id `cobol`, and the connect-time capability line is logged

#### Scenario: Server not installed
- **WHEN** the same configuration runs and `superbol-free` is not on `PATH`
- **THEN** the build completes, each `.cob` file falls back to the non-LSP path, and one log line names `superbol-free` and `.cob`

#### Scenario: User entry overrides the default
- **WHEN** `graphos.yaml` sets `lsp: { ".cob": { command: my-cobol-ls, args: ["--stdio"], language_id: cobol } }`
- **THEN** Graphos starts `my-cobol-ls --stdio` for `.cob` files

#### Scenario: Programs and copybooks share a session
- **WHEN** a build in LSP mode holds `.cob` and `.cpy` files
- **THEN** one `superbol-free` process serves both extensions
