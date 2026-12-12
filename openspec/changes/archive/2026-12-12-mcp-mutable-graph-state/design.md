## Context

See proposal.md for the motivation. Current `main`
(`src/Graphos/Infrastructure/Server/MCP.hs`):

| Value | Where it lives today | Updated by |
| --- | --- | --- |
| `Graph` | `IORef McpState` (`mcpGraph`) | `cypher_mutate` only |
| `GraphIndex`, `CachedFGL` | `requestLoop` arguments | never |
| `CommunityMap`, `Analysis` | `requestLoop` arguments | never |
| conversations | `memory/conv_*.md` on disk; ids only in community 0 | never in memory |

The request loop is sequential today (`getLine` → handle → loop), but the
in-flight `mcp-request-resilience` change adds per-request timeouts, which run
handlers on worker threads; the state design must stay correct once requests
can overlap.

Agent memory is also handled by the separate mnemo tool; this change stays in
Graphos' MCP server because the conversations it makes visible are linked to
code nodes of the graph the server already holds, which mnemo does not load.

## Goals / Non-Goals

**Goals:**

- One state value; every derived structure consistent with the graph it was
  derived from.
- Conversations visible in-session without disturbing code-structure metrics.
- Writers serialized, readers never blocked by a writer.

**Non-Goals:**

- Reloading conversations from disk at startup into the live state
  (`mcp-conversation-persistence`).
- Community assignment and re-clustering for nodes created by `cypher_mutate`
  (`mcp-graph-mutation-tools`). Until then a created node has no community and
  `get_community` reports that, as it does today.
- Incremental index maintenance: derived structures are rebuilt, then optimised
  later if `context-selection-performance` measures a need.

## Decisions

### D1 — One state record behind one STM `TVar` (Infrastructure)

| Option | Verdict |
| --- | --- |
| One immutable `McpState` record (graph, index, FGL cache, community map, analysis, conversation overlay, mutation counter) in a single `TVar`, replaced whole | **Chosen** |
| One `TVar` per field (the issue's `MemoryAgentState`) | Rejected: graph and index must change together; every reader would need a multi-`TVar` transaction to avoid a torn view, and forgetting one is a silent bug |
| Keep `IORef` and pass derived values separately | Rejected: that is the current bug |

Readers take `readTVarIO` once per request and pass the snapshot to pure
handlers. Writers run under a server-wide `MVar ()` write lock: compute the new
state purely, then `atomically (writeTVar ...)`. Rebuilding the index can be
slow on large graphs, so it happens outside any STM transaction, which keeps
transactions tiny and retry-free.

### D2 — Conversations live in an overlay, not in the code graph (Domain/UseCase)

| Option | Verdict |
| --- | --- |
| Keep conversations in an overlay inside `McpState` (conversation nodes, their one-way edges, community 0 membership) and build a *history view* (code graph plus overlay) used only by history-aware reads | **Chosen** |
| Insert conversation nodes and edges into `gNodes`/`gEdges` (the issue's approach) | Rejected: `degree` is computed from `neighbors` (forward and backward adjacency), so one-way edges still raise the code node's degree, and the nodes would surface in `cypher_query`, `god_nodes`, articulation points and `persist` write-back |
| Leave conversations on disk only | Rejected: that is the current behaviour |

The history view is a union of persistent maps, so it shares structure with the
code graph; it is rebuilt only on `add_conversation`. `select_context
include_history=true`, `conversation_history` and (later)
`conversation-reverse-index` read the history view; every other tool reads the
code graph. A new pure UseCase function `addConversationToState` returns the
new overlay and community map; the IO handler only stamps the timestamp and
writes the file.

### D3 — Rebuild derived state on every structural mutation (UseCase)

After `cypher_mutate` changes nodes or edges, the writer rebuilds the index
(`buildIndex`), the FGL cache and the analysis from the new graph, and prunes
deleted node ids from the community map. A property-only mutation (the summary
reports only `properties_set`/`properties_removed`) rebuilds the index alone.

| Alternative | Why not |
| --- | --- |
| Lazy rebuild on the next read | Moves the cost into an arbitrary read request and needs a dirty flag readers must check |
| Incremental index patching | More code and more ways to drift; deferred until a benchmark shows rebuild cost matters |

### D4 — File first, then state, for `add_conversation`

The conversation file is written before the state is published. If the write
fails the tool returns an error and the state is unchanged, so memory and disk
never disagree in the direction of "visible but not saved".

## Risks / Trade-offs

- [Analysis rebuild runs articulation points, slow on large graphs] → cache the
  previous analysis for property-only mutations (D3); the remaining cost is
  bounded by `context-selection-performance`.
- [Two graph views can drift] → both are derived from the same state value in
  one pure function; a QuickCheck property asserts that the history view minus
  the overlay equals the code graph.
- [Write lock serializes slow mutations] → acceptable: mutations are rare
  compared with reads, and readers never take the lock.

## Migration Plan

Internal refactor of the server; the tool list and response shapes are
unchanged except `in_chat_community`, which now reports `true`. Rollback is a
revert of the change.

## Verification

`devenv shell -- cabal build --flag dev` and `devenv shell -- cabal test
graphos-test`, with the new MCP state spec covering each scenario of
`specs/mcp-server/spec.md`.
