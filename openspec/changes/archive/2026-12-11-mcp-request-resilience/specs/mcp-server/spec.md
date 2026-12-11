## MODIFIED Requirements

### Requirement: MCP tool query_graph
Tool `query_graph` SHALL accept `question :: String`, `mode :: String` ("bfs"/"dfs"), `budget :: Int`. SHALL perform BFS or DFS on the graph starting from nodes matching the question terms, returning results within the token budget. (PRD §8.2 tool #1) The number of returned nodes SHALL NOT exceed the request node cap (`maxRequestNodes`, capability `mcp-request-limits`); an explicit `max_nodes` MAY lower it, and `max_nodes=0` or an absent `max_nodes` means the cap.

#### Scenario: BFS query with budget
- **WHEN** client calls `query_graph` with `question="config"`, `mode="bfs"`, `budget=2000`
- **THEN** server SHALL return node list from BFS traversal matching "config" within 2000 tokens

#### Scenario: node count clamped to the cap
- **WHEN** client calls `query_graph` with `max_nodes=100000` and the configured cap is 5000
- **THEN** server SHALL return at most 5000 nodes and report the rest in `omitted`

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
