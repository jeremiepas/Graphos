## Why

Issue #11: conversation edges point one way, conversation → code, by design
(community 0 must not inflate code degrees). So "which conversations discussed
this node?" has no answer short of scanning every conversation: on `main`,
`nodeToConversation` even rebuilds a conversation's references by scanning the
whole edge map. An agent looking at a function cannot see that it was discussed
yesterday, and `select_context` cannot favour code that keeps coming up.

This change depends on `mcp-mutable-graph-state` (#5), which keeps
conversations in a live overlay the index can be maintained in, and on
`temporal-context-scoring` (#9), whose recency boost weights the discussed-node
signal. Cross-session completeness comes with `mcp-conversation-persistence`
(#6).

## What Changes

- Maintain a reverse index from code node id to the conversations that
  reference it, updated in the same atomic state change as `add_conversation`
  and rebuilt when conversations are restored at startup.
- `conversation_history` accepts an optional `node_id` and then returns the
  conversations referencing that node, newest first; `query` becomes optional
  when `node_id` is given.
- With `include_history=true`, `select_context` multiplies a code node's
  relevance by a discussed-node boost:
  `min(cap, 1 + weight * sum of the recency boosts of its conversations)`,
  defaults `weight = 0.25`, `cap = 2.0`, under `history_boost` in
  `graphos.yaml`. With `include_history=false` selection is unchanged.
- Code node degrees stay untouched: the index is not graph edges.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: `conversation_history` gains the `node_id` lookup.
- `context-selection`: adds the discussed-node boost for history-aware
  selection.

## Impact

- `src/Graphos/UseCase/Conversation.hs`: index maintenance and
  `conversationsForNode`.
- `src/Graphos/UseCase/SelectContext.hs`: boost when history is included.
- `src/Graphos/Infrastructure/Server/MCP.hs`: `conversation_history` argument.
- `src/Graphos/Domain/Config*`: `history_boost` section.
- Depends on `mcp-mutable-graph-state` and `temporal-context-scoring`.
