## Why

Issue #12: `SelectionStrategy` in `Domain.Context` has had a
`DifferentialContext` constructor since the context-selection work, but no code
produces it: every `select_context` call recomputes and resends the full
context, even when an agent's previous calls in the same session already
delivered most of those nodes and edges. On follow-up questions about the same
area, most of the returned tokens are repeats the agent already holds.

This change depends on `mcp-mutable-graph-state` (#5): the per-session record of
what was already sent lives in the live server state, and must be pruned when
mutations delete nodes.

## What Changes

- `select_context` accepts `differential :: Bool` (default `false`) and
  `reset :: Bool` (default `false`).
- The server keeps, per MCP session (one stdio server process), the set of node
  ids and edge keys already returned by `select_context`.
- With `differential=true`, the result contains only nodes and edges not
  already sent, carries `scStrategy = DifferentialContext`, and starts with a
  short reference line naming how many previously sent nodes were omitted and
  in which communities ("assumes you still hold community 3 ...").
- Every `select_context` call, differential or not, adds what it returned to
  the sent set; `reset=true` clears the set before selecting.
- Nodes deleted by a mutation are removed from the sent set, so they are never
  reported as "already known".
- Response gains `omitted_known` (count of previously sent nodes skipped).

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: `select_context` gains the `differential` and `reset`
  arguments.
- `context-selection`: adds the differential selection strategy.

## Impact

- `src/Graphos/UseCase/SelectContext.hs`: pure differential subtraction.
- `src/Graphos/UseCase/FormatContext.hs`: reference line for omitted
  communities.
- `src/Graphos/Infrastructure/Server/MCP.hs`: sent-set in the state, arguments,
  response field.
- Depends on `mcp-mutable-graph-state`.
