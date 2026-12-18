# lsp-call-hierarchy-coverage

## Why

Field feedback (solario-core, 317 TypeScript files, Graphos v0.3.5, 2026-12-16): the use case is a
blast radius at symbol level, "who calls this port method". LSP mode already finds the edge the
other extractors miss (a caller linked to both the interface method and its implementation), but
on the real tree only 1 of 40 sampled call sites of a port method was linked.

The cause is the session option `call_hierarchy_max_symbols`, default 5: for each file, only the
first five symbols in kind-priority order are asked `callHierarchy/incomingCalls`. A port with 30
methods gets callers for 5 of them. Reproduced on 2026-12-16 with the reporter's 30-method repro
(`typescript-language-server` 6.1.0, TypeScript 5.9.3):

| `call_hierarchy_max_symbols` | `calls` edges | callers |
|---|---|---|
| 5 (default) | 10 | 5 |
| 0 (no cap) | 60 | 30 |

The option exists and is documented in `graphos init` and `docs/explanation/architecture.md`, but
nothing in a run says the cap cut anything, so the result looks complete. The default favours build
time over a correct call graph, and the call graph is what LSP mode is chosen for.

## What Changes

- **BREAKING (build time):** the default of `call_hierarchy_max_symbols` becomes `0` (every
  symbol). A set value keeps its meaning; `5` restores the old behaviour.
- Each LSP session logs one summary line at the end of extraction: symbols asked, files whose
  symbols were cut by the cap, symbols not asked, and requests that timed out.
- When the cap cut at least one file, the summary is a WARN that names the option.
- `graphos init` comments and the LSP docs explain the cost trade-off and the timeout behaviour.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `lsp-session`: the default of `call_hierarchy_max_symbols` changes from 5 to 0.
- `lsp-edge-extraction`: the calls-edge requirement takes the new default and adds the coverage
  summary.

## Impact

- `graphos-lsp-extract` (`Graphos.LSP.Settings.defaultCallHierarchyMaxSymbols`,
  `Graphos.LSP.Extraction.extractCallHierarchyWith`): new default, counters per session. Released
  as `graphos-lsp-extract` 0.1.2 and pinned in `cabal.project`.
- Graphos: `Domain/Config/Extraction.hs` (default re-exported), `Infrastructure/Config.hs` (init
  text), `docs/explanation/architecture.md`, `docs/` LSP how-to, CHANGELOG.
- Build time of LSP mode grows with the number of symbols: two requests per symbol, each bounded
  by the existing 5 s timeout.
