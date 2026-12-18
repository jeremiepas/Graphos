## ADDED Requirements

### Requirement: Call hierarchy coverage is reported per session

At the end of an LSP session's extraction, Graphos SHALL log one line per server command with:
the number of symbols asked for incoming calls, the number of files whose symbol list was cut by
`call_hierarchy_max_symbols`, the number of symbols not asked because of the cap, and the number
of `prepareCallHierarchy` or `callHierarchy/incomingCalls` requests that timed out. The line SHALL
be INFO when no file was cut and no request timed out, and WARN otherwise; a WARN caused by the
cap SHALL name the option `call_hierarchy_max_symbols` and the `lsp:` extension that set it.

#### Scenario: Uncapped session reports full coverage

- **GIVEN** the 30-method port repro (one interface, one implementation, 30 callers in another file) and no `call_hierarchy_max_symbols` key
- **WHEN** Graphos builds it in LSP mode
- **THEN** the graph SHALL contain 60 `calls` edges from 30 distinct callers, and the coverage line SHALL be INFO with 0 files cut and 0 symbols not asked

#### Scenario: Capped session warns

- **GIVEN** the same repro with `call_hierarchy_max_symbols: 5` for `.ts`
- **WHEN** Graphos builds it in LSP mode
- **THEN** the graph SHALL contain 10 `calls` edges, and a WARN line SHALL report 2 files cut, 50 symbols not asked, and name `call_hierarchy_max_symbols` and `.ts`

#### Scenario: Timeouts are counted

- **GIVEN** a server that never answers `callHierarchy/incomingCalls`
- **WHEN** a file with 3 symbols is extracted
- **THEN** the coverage line SHALL be WARN and report 3 timed-out requests
