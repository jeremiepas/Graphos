## MODIFIED Requirements

### Requirement: MCP tool add_conversation
Tool `add_conversation` SHALL accept `question :: String`, `answer_summary :: String`, `source_nodes :: [String]`. SHALL create a `ConversationNode` in community 0, create one-way edges from conversation to each `source_node`, persist to `graphos-out/memory/conv_<id>.md`. Code node degrees SHALL NOT change. (PRD §8.2 tool #10)

The conversation SHALL also be inserted into the server's live state before the tool returns, so that every later request in the same session observes it: `conversation_history` SHALL return it from the in-memory search, `select_context` with `include_history=true` SHALL be able to select it, and the response field `in_chat_community` SHALL be `true`. Inserting a conversation SHALL NOT change any code node's degree, the god-node ranking, the bridge-node set, or the rows returned by `cypher_query` for code labels.

#### Scenario: Add conversation preserves code degrees
- **WHEN** client calls `add_conversation` with `source_nodes=["node_X"]`
- **THEN** node_X's degree SHALL remain unchanged in the graph; a community 0 node SHALL be created with one-way edge to node_X

#### Scenario: New conversation visible in the same session
- **WHEN** client calls `add_conversation` with `question="how is auth wired"` and then calls `conversation_history` with `query="auth"` in the same session
- **THEN** the `in_memory` list SHALL contain the new conversation, and the `add_conversation` response SHALL have reported `in_chat_community = true`

#### Scenario: New conversation reachable by select_context with history
- **WHEN** client calls `add_conversation` with `source_nodes=["node_X"]` and then `select_context` with a question matching that conversation and `include_history=true`
- **THEN** the selected context SHALL be able to include the new conversation node, and the same call with `include_history=false` SHALL NOT include it

#### Scenario: Code structure unchanged by conversations
- **WHEN** client records the `god_nodes` and `bridge_nodes` results, calls `add_conversation` referencing a god node, then repeats both calls
- **THEN** both results SHALL be identical before and after the conversation was added

## ADDED Requirements

### Requirement: Consistent live MCP server state
The MCP server SHALL hold one live state comprising the graph, its lookup index, its traversal cache, the community map, the analysis, and the session's conversations. Each tool call SHALL read a single consistent snapshot of that state, and a mutating call (`cypher_mutate`, `add_conversation`) SHALL publish its result as one atomic replacement, after rebuilding every derived structure the mutation invalidates. Mutating calls SHALL be applied one at a time; a concurrent reader SHALL observe either the full state before a mutation or the full state after it, never a mix.

#### Scenario: Index-backed tools see a Cypher mutation
- **WHEN** client calls `cypher_mutate` with `query="CREATE (n:Function {id: 'f_new', label: 'brandNewHelper'})"` and then `query_graph` with `question="brandNewHelper"`
- **THEN** `query_graph` SHALL return `f_new` among its matched nodes, and `get_node` with `node_id="f_new"` SHALL return the node

#### Scenario: Deleted node disappears from every tool
- **WHEN** client calls `cypher_mutate` with `query="MATCH (n) WHERE n.id = 'f1' DETACH DELETE n"` and then calls `get_node`, `get_neighbors`, `query_graph` and `shortest_path` involving `f1`
- **THEN** none of these calls SHALL return `f1`, and `graph_stats` SHALL report the node count reduced by one

#### Scenario: Failed mutation leaves state unchanged
- **WHEN** client calls `cypher_mutate` with a statement that fails evaluation (for example `CREATE` of an existing node id)
- **THEN** the tool SHALL return an error and a following `graph_stats` call SHALL report the same counts as before the failed call
