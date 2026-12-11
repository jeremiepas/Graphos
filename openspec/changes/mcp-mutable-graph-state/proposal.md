## Why

Issue #5: the MCP server's derived state is frozen at startup, so what an agent
writes during a session is invisible to the rest of that session. On current
`main` the graph itself already lives in an `IORef McpState` (added for
`cypher_mutate`), but only the graph is swapped: the `GraphIndex`, cached FGL,
`CommunityMap` and `Analysis` are captured once and passed to every handler, so
after a `cypher_mutate` the index-backed tools (`query_graph`, `cypher_query`,
`shortest_path`) and `get_community` read stale structures. `add_conversation`
writes `memory/conv_<id>.md` but touches no in-memory state at all:
`conversation_history` only finds the new exchange through its disk re-scan,
`select_context include_history=true` never sees it, and the response's
`in_chat_community` is always `false`. Every other memory-agent issue (#6, #10,
#11, #12) needs one consistent, mutable server state first.

## What Changes

- Replace the split "graph in an IORef, everything else captured at startup"
  with a single live server state holding the graph, its index, cached FGL,
  community map, analysis and the session's conversations, swapped atomically
  as one value.
- Every MCP tool reads one consistent snapshot of that state per request; writes
  (`cypher_mutate`, `add_conversation`) are serialized and rebuild the derived
  structures they invalidate before the new state is published.
- `add_conversation` inserts the conversation into the live state (community 0,
  one-way edges) in addition to writing its file, so `conversation_history` and
  `select_context include_history=true` return it immediately and
  `in_chat_community` reports `true`.
- Conversation nodes stay out of every code-structure computation: code node
  degree, god nodes, bridges and Cypher queries over code are unchanged by them.
- Already on `main` and out of scope: the in-memory graph swap for
  `cypher_mutate` and its `persist` write-back.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: the `add_conversation` requirement gains in-session visibility;
  a new requirement makes every tool observe the same post-mutation state.

## Impact

- `src/Graphos/Infrastructure/Server/MCP.hs`: state record, request loop and
  handler signatures (handlers take a state snapshot instead of startup values).
- `src/Graphos/UseCase/Conversation.hs` and `src/Graphos/Domain/Context.hs`: a
  pure "add conversation to state" function reusing `chatEdgesForConversation`
  and `conversationNodeToNode`.
- Tests: `tests/Graphos/Infrastructure/Server/MCPQuerySpec.hs` and a new MCP
  state spec.
- Prerequisite for `mcp-conversation-persistence`, `mcp-graph-mutation-tools`,
  `conversation-reverse-index` and `differential-context-selection`.
- No new dependency (`stm` is already used by the watcher).
