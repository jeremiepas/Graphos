## 1. Library

- [ ] 1.1 Parse `serverInfo` (`name`, `version`) from the `initialize` result into `ServerCapabilities` or the client. Verify: unit test on a recorded response with and without `serverInfo`.

## 2. Graphos

- [ ] 2.1 After connect, refuse a session with `documentSymbol=False`: shut it down, WARN, route its files to the missing-server fallback with an `ExtractionError` of source `lsp`. Verify: unit test with a fake `ExtractionPort` returning empty capabilities.
- [ ] 2.2 Count fallbacks by reason and log the end-of-build line. Verify: log-capture test for the partial and total cases.
- [ ] 2.3 Exit code 3 when every code file fell back; `--allow-lsp-fallback` flag in the CLI parser and reference. Verify: CLI test on a fixture with a fake server script that answers `capabilities: {}`.
- [ ] 2.4 `graphos lservers`: `unusable (no documentSymbol)`. Verify: unit test of the row rendering.
- [ ] 2.5 TypeScript LSP how-to: required `typescript` version, checking with `graphos lservers`. CHANGELOG entry naming exit code 3. Verify: docs reviewed.
