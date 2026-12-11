## Why

MCP tools hang or fail on large graphs. This session saw `get_community` and
`select_context` return `-32001 Request timed out`, and a `get_neighbors` call
abort, whenever they touched a hub or mega-community. A single pathological node
should degrade gracefully — return a bounded, truncated result — never hang the
whole MCP session.

## What Changes

- Add a **per-request node/expansion cap** to MCP tools that expand neighborhoods
  or communities (`get_community`, `get_neighbors`, `select_context`).
- Add a **per-request timeout** with a partial, well-formed result on expiry
  rather than a hard `-32001`.
- When a request hits a cap or timeout, return results plus a `truncated: true`
  flag and an `omitted` count instead of failing.
- **BREAKING**: `get_neighbors` returns an object with the (capped) neighbours and
  truncation metadata instead of a bare array.
- Make caps and timeout configurable (config + MCP tool params).

## Capabilities

### New Capabilities
- `mcp-request-limits`: bound node expansion and wall-clock time per MCP request,
  returning partial results with truncation metadata instead of errors.

### Modified Capabilities
- `mcp-server`: **breaking** for `get_neighbors`, which now returns an object
  `{node_id, neighbors, returned, truncated, omitted}` instead of a bare array and
  lists at most `maxRequestNodes` neighbours. `get_community`, `select_context`,
  `god_nodes`, `query_graph`, `cypher_query`/`cypher_mutate` and
  `conversation_history` gain caps and truncation fields (additive for callers
  within the caps). `cypher_mutate` evaluates under the timeout and applies
  outside it.

## Impact

- **Infrastructure/Server (MCP)**: enforce caps/timeouts, add truncation metadata.
- **UseCase/SelectContext**: honor a node budget during expansion.
- **Domain/Graph query**: bounded neighborhood expansion helper.
- Complements the community-size cap and query-budget changes.
