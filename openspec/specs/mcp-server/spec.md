# mcp-server Specification

## Purpose
Serve the code graph to agents over MCP stdio: graph, community, path and context tools plus conversations, with stdout reserved for JSON-RPC and every tool's response shape and limits specified.

## Requirements

### Requirement: Infrastructure.Server.MCP — stdio JSON-RPC 2.0 server
Module `Graphos.Infrastructure.Server.MCP` SHALL export `startMCPServer :: LabeledGraph -> CommunityMap -> CohesionMap -> Analysis -> IO ()` and `startMCPServerFromFile :: FilePath -> IO ()`. Transport: stdin/stdout, one JSON object per line (JSON-RPC 2.0). Protocol version: 2024-11-05. Startup sequence: (1) load graph.json, (2) load conversations from `graphos-out/memory/`, (3) build community 0 from conversations, (4) run analysis, (5) enter request loop. Shutdown: flush pending conversations, no explicit shutdown message required. (PRD §8.1)

#### Scenario: MCP server starts from graph.json
- **WHEN** `startMCPServerFromFile "graphos-out/graph.json"` is called
- **THEN** the server SHALL load the graph, rebuild community 0 from `graphos-out/memory/`, compute analysis, and listen on stdin for JSON-RPC requests

#### Scenario: MCP server responds to initialize
- **WHEN** an MCP client sends a JSON-RPC `initialize` request
- **THEN** the server SHALL respond with protocol version 2024-11-05 and a tools list containing 11 tool definitions

### Requirement: MCP tool query_graph
Tool `query_graph` SHALL accept `question :: String`, `mode :: String` ("bfs"/"dfs"), `budget :: Int`. SHALL perform BFS or DFS on the graph starting from nodes matching the question terms, returning results within the token budget. (PRD §8.2 tool #1) The number of returned nodes SHALL NOT exceed the request node cap (`maxRequestNodes`, capability `mcp-request-limits`); an explicit `max_nodes` MAY lower it, and `max_nodes=0` or an absent `max_nodes` means the cap.

#### Scenario: BFS query with budget
- **WHEN** client calls `query_graph` with `question="config"`, `mode="bfs"`, `budget=2000`
- **THEN** server SHALL return node list from BFS traversal matching "config" within 2000 tokens

#### Scenario: node count clamped to the cap
- **WHEN** client calls `query_graph` with `max_nodes=100000` and the configured cap is 5000
- **THEN** server SHALL return at most 5000 nodes and report the rest in `omitted`

### Requirement: MCP tool get_node
Tool `get_node` SHALL accept `node_id :: String`. SHALL return all metadata for the specified node: id, label, kind, signature, source_file, lines, community_id, degree, is_bridge. (PRD §8.2 tool #2)

#### Scenario: Get node details
- **WHEN** client calls `get_node` with a valid `node_id`
- **THEN** server SHALL return full node metadata as JSON

### Requirement: MCP tool get_neighbors
Tool `get_neighbors` SHALL accept `node_id :: String` and an optional `maxRequestNodes :: Int`. SHALL return an object `{node_id, neighbors, returned, truncated, omitted}` where `neighbors` lists the neighboring nodes (both forward and backward edges), in ascending id order, at most the request node cap of them; `omitted` counts the neighbors left out and `truncated` is true when that count is positive. (PRD §8.2 tool #3)

#### Scenario: Get all neighbors of a node
- **WHEN** client calls `get_neighbors` for a node with 5 connections
- **THEN** server SHALL return 5 neighbor entries with `truncated: false` and `omitted: 0`

#### Scenario: Hub neighbors capped
- **WHEN** client calls `get_neighbors` with `maxRequestNodes=10` for a node with 200 connections
- **THEN** server SHALL return 10 neighbor entries with `truncated: true` and `omitted: 190`

### Requirement: MCP tool get_community
Tool `get_community` SHALL accept `node_id :: String` and an optional `maxRequestNodes :: Int`. SHALL return the community ID, the full member count, a member list, `truncated`, `omitted` and whether the node is a bridge, for the community containing the specified node. The member list SHALL hold 20 members unless `maxRequestNodes` asks for more, and never more than the request node cap. The lookup SHALL use indexes built once per session, not a pass over the graph. (PRD §8.2 tool #4)

#### Scenario: Get community membership
- **WHEN** client calls `get_community` for a node in community 3
- **THEN** server SHALL return community 3's ID, member count and member list, with `truncated` and `omitted` describing any members left out

### Requirement: MCP tool god_nodes
Tool `god_nodes` SHALL accept `top_n :: Int` (default 10). SHALL return the N nodes with highest degree sorted descending, N clamped to the request node cap. (PRD §8.2 tool #5)

#### Scenario: Get top 5 god nodes
- **WHEN** client calls `god_nodes` with `top_n=5`
- **THEN** server SHALL return 5 nodes sorted by descending degree

### Requirement: MCP tool graph_stats
Tool `graph_stats` SHALL accept no parameters. SHALL return: total nodes, total edges, total communities, average degree, max degree, number of bridge nodes. (PRD §8.2 tool #6)

#### Scenario: Get graph statistics
- **WHEN** client calls `graph_stats`
- **THEN** server SHALL return a JSON object with node_count, edge_count, community_count, avg_degree, max_degree, bridge_count

### Requirement: MCP tool shortest_path
Tool `shortest_path` SHALL accept `from :: String`, `to :: String`. SHALL return the shortest path between two named nodes as an ordered list of node IDs, or an error if no path exists. (PRD §8.2 tool #7)

#### Scenario: Shortest path between connected nodes
- **WHEN** client calls `shortest_path` with two connected node names
- **THEN** server SHALL return the ordered path as `[nodeId1, nodeId2, ..., nodeIdN]`

### Requirement: MCP tool bridge_nodes
Tool `bridge_nodes` SHALL accept no parameters. SHALL return all articulation points in the graph (nodes whose removal disconnects the graph). (PRD §8.2 tool #8)

#### Scenario: Get bridge nodes
- **WHEN** client calls `bridge_nodes`
- **THEN** server SHALL return a list of node IDs that are articulation points

### Requirement: MCP tool select_context
Tool `select_context` SHALL accept `question :: String`, `budget :: Int` (default 3000), `include_history :: Bool` (default false), `verbose :: Bool` (default false), and an optional `maxRequestNodes :: Int`. SHALL call `UseCase.SelectContext.selectContextBounded` and `UseCase.FormatContext.formatContextForLLM` to produce compact markdown context, expanding at most the request node cap of candidate nodes, and SHALL report `truncated` and `expansion_omitted` for the expansion. (PRD §8.2 tool #9)

#### Scenario: Select context with history excluded
- **WHEN** client calls `select_context` with `include_history=false`
- **THEN** result SHALL NOT include community 0 conversation nodes

#### Scenario: Select context with verbose metadata
- **WHEN** client calls `select_context` with `verbose=true`
- **THEN** result SHALL include per-node metadata (kind, signature, line range, community_id, degree, is_bridge)

#### Scenario: Mega-community expansion capped
- **WHEN** client calls `select_context` for a node in a 40,000-member community with a cap of 5000
- **THEN** result SHALL set `truncated: true` and `expansion_omitted: 35000`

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

### Requirement: MCP tool conversation_history
Tool `conversation_history` SHALL accept `query :: String`, `limit :: Int` (default 10, clamped to the request node cap). SHALL search past conversation nodes by matching `query` against `convQuestion` and `convSummary` fields. Return matching conversations sorted by `convTimestamp` descending. (PRD §8.2 tool #11)

#### Scenario: Search conversation history
- **WHEN** client calls `conversation_history` with `query="auth"`, `limit=5`
- **THEN** server SHALL return up to 5 conversations whose question or summary matches "auth", newest first

### Requirement: MCP tool cypher_mutate

Tool `cypher_mutate` SHALL accept `query :: String` and `persist :: Bool` (default
false). SHALL parse the query as an openCypher statement, evaluate read statements
normally and mutation statements against the in-memory graph (capability
`cypher-mutation`), and return the mutation summary JSON. When `persist` is true,
the mutated graph SHALL be written back to the loaded `graph.json` with a
timestamped backup. The existing `cypher_query` tool SHALL remain strictly
read-only. The row budget of both tools SHALL be clamped to the request node cap.
The evaluation SHALL run under the request timeout; applying the result (the live
graph update and the optional persist) SHALL run outside it, so a timed-out call
changes nothing and reports `applied: false`.

#### Scenario: mutate node property

- **WHEN** client calls `cypher_mutate` with `query="MATCH (n:Function) WHERE n.id = 'f1' SET n.review_status = 'approved'"`
- **THEN** the result contains `summary.properties_set = 1` and the node is queryable by the new property via `cypher_query`

#### Scenario: persist writes back

- **WHEN** client calls `cypher_mutate` with `query="MERGE (n:Module {id: 'm9'})"`, `persist=true`
- **THEN** `graph.json` contains `m9` and a timestamped backup of the original file exists

#### Scenario: write clause rejected on cypher_query

- **WHEN** client calls `cypher_query` with `query="CREATE (n)"`
- **THEN** the tool returns an error naming `CREATE` and pointing at `cypher_mutate`, and the graph is unchanged

#### Scenario: timed-out mutation not applied

- **WHEN** client calls `cypher_mutate` with `requestTimeoutMs=0`
- **THEN** the result has `timed_out: true` and `applied: false`, and the graph is unchanged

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
