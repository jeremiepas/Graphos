## MODIFIED Requirements

### Requirement: MCP tool select_context
Tool `select_context` SHALL accept `question :: String`, `budget :: Int` (default 3000), `include_history :: Bool` (default false), `verbose :: Bool` (default false), and an optional `maxRequestNodes :: Int`. SHALL call `UseCase.SelectContext.selectContextBounded` and `UseCase.FormatContext.formatContextForLLM` to produce compact markdown context, expanding at most the request node cap of candidate nodes, and SHALL report `truncated` and `expansion_omitted` for the expansion. (PRD §8.2 tool #9)

The tool SHALL also accept `differential :: Bool` (default false) and `reset :: Bool` (default false). The server SHALL keep, for the lifetime of the MCP session, the set of node ids and edges already returned by `select_context`. When `reset` is true, that set SHALL be cleared before selection. When `differential` is true, the result SHALL contain only the selected nodes and edges absent from that set, SHALL report `strategy = "differential_context"` and `omitted_known` (the number of selected nodes skipped as already sent), and SHALL begin with one reference line naming the communities of the skipped nodes, whose tokens SHALL be reserved out of the formatter's token budget. After every completed call, whatever its mode, the nodes and edges rendered in the returned context (those the token budget kept) SHALL be added to the set; a call that fails or times out SHALL add nothing. Nodes deleted from the graph SHALL be removed from the set, and a node or edge whose value changed since it was sent SHALL count as not sent. Without `differential`, the response SHALL be the one the tool returned before this change.

#### Scenario: Select context with history excluded
- **WHEN** client calls `select_context` with `include_history=false`
- **THEN** result SHALL NOT include community 0 conversation nodes

#### Scenario: Select context with verbose metadata
- **WHEN** client calls `select_context` with `verbose=true`
- **THEN** result SHALL include per-node metadata (kind, signature, line range, community_id, degree, is_bridge)

#### Scenario: Mega-community expansion capped
- **WHEN** client calls `select_context` for a node in a 40,000-member community with a cap of 5000
- **THEN** result SHALL set `truncated: true` and `expansion_omitted: 35000`

#### Scenario: Repeated question in differential mode
- **WHEN** client calls `select_context` with `question="parseConfig"`, whose answer the token budget does not cut (`omitted = 0`), and then the same call again with `differential=true`
- **THEN** the second result SHALL contain no nodes, SHALL report `omitted_known` equal to the first call's `nodes_selected`, and SHALL contain the reference line

#### Scenario: Follow-up question returns a smaller context
- **WHEN** client calls `select_context` for `"parseConfig"` and then with `differential=true` for `"parseConfig error handling"`
- **THEN** the second result's `nodes_selected` SHALL be smaller than a non-differential call for the same second question, and every returned node SHALL be absent from the first result

#### Scenario: Reset restores a full context
- **WHEN** client calls `select_context` for a question, then calls it again with `differential=true` and `reset=true`
- **THEN** the second result SHALL equal a non-differential selection for the same question, with `omitted_known = 0`

#### Scenario: Deleted node is not reported as known
- **WHEN** a node returned by an earlier `select_context` is deleted with `cypher_mutate` and a later differential call selects a node with the same id recreated in between
- **THEN** that node SHALL be returned, not skipped

#### Scenario: Changed node is sent again
- **WHEN** a node returned by an earlier `select_context` has a property changed with `cypher_mutate` and a later differential call selects it
- **THEN** that node SHALL be returned, not skipped

#### Scenario: Nodes cut by the token budget are not known
- **WHEN** a `select_context` answer is cut by the token budget and the same question is then asked with `differential=true`
- **THEN** the cut nodes SHALL be returned, and `omitted_known` SHALL equal the number of nodes the first answer rendered
