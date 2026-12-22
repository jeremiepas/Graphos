## MODIFIED Requirements

### Requirement: Infrastructure.LSP.Extraction — extract reference and call edges (was: only Contains edges)

Module `Graphos.Infrastructure.LSP.Extraction` SHALL extract three types of edges from LSP:

1. **Contains edges**: from the file's `Module` node to each top-level symbol, and from each symbol to every symbol nested in it (see "LSP files and nesting are complete").
2. **References edges**: After extracting document symbols, send `textDocument/references` requests for up to 10 top-level symbols per file (sorted by kind priority: Class=5, Function=12, Method=6, then others). Each location of a response SHALL become a pending reference carrying the location's file, line and character and the asked symbol's node id. Once every LSP file of the build is extracted, each pending reference SHALL be resolved to the innermost node of the location's file whose line span contains the location's line, or to that file's `Module` node when no symbol span contains it, and SHALL produce a `References` edge from that node to the asked symbol's node with `edgeConfidence = Confidence 0.8`. A location that is the asked symbol's own declaration SHALL produce no edge. A location in a file that is not part of the build SHALL produce no edge and SHALL be counted in the build log.
3. **Calls edges** (via call hierarchy): When call hierarchy is enabled for the session (see the next requirement), send `textDocument/prepareCallHierarchy` then `callHierarchy/incomingCalls` for the first `call_hierarchy_max_symbols` symbols of the file in kind-priority order (0 means every symbol). Each incoming call SHALL produce a `Calls` edge with `edgeConfidence = Confidence 0.9`, whose target is the node of the asked symbol and whose source is the node id built from the file named by the incoming call's `from.uri` and the name in `from.name`. The source file MUST NOT be assumed to be the file being extracted. When `from.uri` is absent or is not a `file://` URI, no edge SHALL be produced for that call.

All edges SHALL have unique `EdgeId` composed as `EdgeId (source <> "->" <> target <> ":" <> relationToText relation)`. (PRD §6.1)

#### Scenario: References extraction produces cross-file edges
- **GIVEN** `src/contracts/ports.ts` declares `findThingNumber07` and `src/services/service.ts` calls it inside function `use07`
- **WHEN** an LSP build processes both files
- **THEN** the graph SHALL contain a `References` edge from the node of `use07` in `service.ts` to the node of `findThingNumber07` in `ports.ts`

#### Scenario: Reference outside any symbol goes to the module
- **GIVEN** a top-level statement of `main.ts`, outside every symbol span, references `start` of `app.ts`
- **WHEN** the reference is resolved
- **THEN** the `References` edge SHALL start at the `Module` node of `main.ts`

#### Scenario: Reference into a file outside the build
- **GIVEN** a reference location in `node_modules/x/index.d.ts`, which is ignored by the build
- **WHEN** the reference is resolved
- **THEN** no edge SHALL be produced and the build log SHALL count it as a reference outside the build

#### Scenario: References request skipped when capability unavailable
- **GIVEN** an LSP server with `referencesProvider = false`
- **WHEN** `extractViaLSP` processes a file
- **THEN** no `references` requests SHALL be sent; only `Contains` edges SHALL be produced

#### Scenario: Top-10 symbols limit per file
- **GIVEN** a file with 50 top-level symbols
- **WHEN** `extractViaLSP` processes it
- **THEN** references SHALL be requested for at most 10 symbols, prioritized by kind (Class > Function > Method > others)

#### Scenario: Unique EdgeId for every edge
- **GIVEN** two Contains edges from different parent symbols to the same child
- **WHEN** edges are added to an Extraction
- **THEN** each SHALL have a unique EdgeId based on source, target, and relation

#### Scenario: Cross-file caller is attributed to its own file
- **GIVEN** symbol `verdict` defined in `/work/p/src/retry.ts` and an incoming call whose `from` is `{ name: "wrap", uri: "file:///work/p/src/factory.ts" }`
- **WHEN** the incoming calls response is converted to edges while extracting `src/retry.ts`
- **THEN** the `Calls` edge source SHALL be the node id of `wrap` in `src/factory.ts` and its target SHALL be the node id of `verdict` in `src/retry.ts`

#### Scenario: Incoming call without a file URI produces no edge
- **GIVEN** an incoming call whose `from` has a name and no `uri`
- **WHEN** the response is converted to edges
- **THEN** no `Calls` edge SHALL be produced for that call

#### Scenario: Symbol cap follows the session option
- **GIVEN** a file with 12 top-level functions and `call_hierarchy_max_symbols = 0`
- **WHEN** `extractViaLSP` processes it with call hierarchy enabled
- **THEN** `prepareCallHierarchy` SHALL be requested for all 12 symbols

## ADDED Requirements

### Requirement: LSP files and nesting are complete

For every file extracted through LSP, the extraction SHALL contain one `Module` node whose id is
the module id the tree-sitter extractors give the same file, and one `Contains` edge from it to
each symbol that no other symbol of the file encloses. Each symbol enclosed by another SHALL have
exactly one `Contains` edge, from the innermost symbol whose range encloses its range. Every
`Contains` edge of an LSP extraction SHALL have both endpoints among the extraction's nodes.

#### Scenario: Port repro builds without unknown endpoints
- **GIVEN** the 30-method port repro (an interface with 30 methods in `ports.ts`, an object literal implementing them in `thing-repository.ts`, 30 caller functions in `service.ts`)
- **WHEN** Graphos builds it in LSP mode with `typescript-language-server`
- **THEN** the build SHALL report 0 edges with unknown endpoints, and the graph SHALL contain 3 `Module` nodes and 30 `Contains` edges from `ThingRepository` to its methods

#### Scenario: Every sibling gets its parent
- **GIVEN** document symbols `Outer` (lines 0–20) with children `a` (2–4), `b` (6–8) and `c` (10–12)
- **WHEN** hierarchy edges are built
- **THEN** there SHALL be `Contains` edges `Outer→a`, `Outer→b` and `Outer→c` and no other parent edge for `a`, `b` or `c`
