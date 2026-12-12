# mcp-server Specification

## Purpose
Serve the code graph to agents over MCP stdio: graph, community, path and context tools plus conversations, with stdout reserved for JSON-RPC and every tool's response shape and limits specified.

## Requirements

### Requirement: Infrastructure.Server.MCP — stdio JSON-RPC 2.0 server
Module `Graphos.Infrastructure.Server.MCP` SHALL export `startMCPServerFromFile :: FilePath -> IO ()` and `startMCPServerFromFileWith :: MCPConfig -> TemporalConfig -> FilePath -> Handle -> FilePath -> IO ()`, whose third argument is the conversation memory directory. Transport: stdin/stdout, one JSON object per line (JSON-RPC 2.0). Protocol version: 2024-11-05. Startup sequence: (1) load graph.json, (2) run analysis, (3) restore the conversations of the memory directory (`<effective output directory>/memory`, `graphos-out/memory/` for `startMCPServerFromFile`) into the live state, (4) enter request loop. Shutdown: nothing to flush (a conversation is on disk when `add_conversation` returns), no explicit shutdown message required. (PRD §8.1)

#### Scenario: MCP server starts from graph.json
- **WHEN** `startMCPServerFromFile "graphos-out/graph.json"` is called
- **THEN** the server SHALL load the graph, compute analysis, restore the conversations of `graphos-out/memory/` as community 0 conversation nodes, and listen on stdin for JSON-RPC requests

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
Tool `conversation_history` SHALL accept `query :: String`, `limit :: Int` (default 10). SHALL search past conversation nodes by matching `query` against `convQuestion` and `convSummary` fields. Return matching conversations sorted by `convTimestamp` descending. (PRD §8.2 tool #11)

The tool SHALL also accept an optional `node_id :: String`. When `node_id` is given, the tool SHALL return the conversations whose referenced nodes include `node_id`, sorted by `convTimestamp` descending and capped at `limit`; when `query` is also given, only those conversations that also match `query` SHALL be returned. `query` SHALL be required only when `node_id` is absent. The lookup by `node_id` SHALL use a reverse index maintained with the conversations, so its cost depends on the number of matching conversations, not on the total number of conversations or edges.

#### Scenario: Search conversation history
- **WHEN** client calls `conversation_history` with `query="auth"`, `limit=5`
- **THEN** server SHALL return up to 5 conversations whose question or summary matches "auth", newest first

#### Scenario: Conversations that discussed a node
- **WHEN** two conversations reference `node_X`, one conversation does not, and client calls `conversation_history` with `node_id="node_X"`
- **THEN** server SHALL return exactly the two referencing conversations, newest first

#### Scenario: Index follows add_conversation
- **WHEN** client calls `add_conversation` with `source_nodes=["node_Y"]` and then `conversation_history` with `node_id="node_Y"` in the same session
- **THEN** the new conversation SHALL be returned

#### Scenario: Neither query nor node_id
- **WHEN** client calls `conversation_history` with neither `query` nor `node_id`
- **THEN** server SHALL return an error naming both arguments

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

### Requirement: Conversations restored into the live state at startup
When the MCP server starts, it SHALL load every conversation file from its effective memory directory into the live state as community 0 conversation nodes with one-way edges to the code nodes they reference, before the first request is answered. Edges whose target node id is absent from the loaded graph SHALL be left out of the history view and counted on stderr; the conversation itself SHALL still be restored with its reference list unchanged, so the edge appears if that node is re-created. A file that cannot be parsed, or whose front matter lacks `timestamp` or `relevant_nodes`, SHALL be skipped and named on stderr without stopping the server. `conversation_history` SHALL answer from the live state and SHALL NOT re-read the memory directory per call.

#### Scenario: Conversation from a previous session is selectable
- **WHEN** a session calls `add_conversation` with `source_nodes=["node_X"]`, the server is restarted on the same graph and memory directory, and the new session calls `select_context` with a matching question and `include_history=true`
- **THEN** the restored conversation SHALL be selectable, and `conversation_history` with a matching query SHALL list it in `in_memory`

#### Scenario: Dangling reference after re-extraction
- **WHEN** a stored conversation references `node_gone`, which no longer exists in `graph.json`, and the server starts
- **THEN** the conversation SHALL be restored without an edge to `node_gone`, and stderr SHALL report one dropped conversation edge

#### Scenario: Corrupt conversation file
- **WHEN** the memory directory contains one valid conversation file and one file without front matter, and the server starts
- **THEN** the valid conversation SHALL be restored, the invalid file SHALL be named on stderr, and the server SHALL answer `initialize`

### Requirement: Single effective conversation memory directory
The MCP server SHALL read and write conversations in one memory directory, `<effective output directory>/memory`, for startup restore, `add_conversation` and `conversation_history` alike. The effective output directory SHALL be the one the rest of the artifacts use, honouring a configured `output:`.

#### Scenario: Configured output directory
- **WHEN** `graphos.yaml` sets `output: build/graph` and the MCP server is started on that graph
- **THEN** `add_conversation` SHALL write `build/graph/memory/conv_<id>.md`, and a restart SHALL restore it from that directory

### Requirement: Durable conversation files
Each conversation file SHALL be written atomically, so that the final path holds either the complete previous content or the complete new content. Every front-matter value SHALL be escaped so that a question, summary or node id containing quotes, backslashes or newlines loads back equal to the value saved. Conversation ids SHALL be unique: two `add_conversation` calls in the same second SHALL produce two ids and two files, and a new conversation file SHALL be created exclusively, never replacing a file that already exists (another process's included). A file written before escaping (no format marker) SHALL be read with the previous writer's rules, keeping backslashes literally.

#### Scenario: Round-trip of awkward text
- **WHEN** a conversation whose question is `say "hi"\nthen leave` is saved and the memory directory is loaded again
- **THEN** the loaded conversation SHALL equal the saved one in every field

#### Scenario: Two conversations in one second
- **WHEN** `add_conversation` is called twice within the same second
- **THEN** the two responses SHALL carry different `conversation_id` values and the memory directory SHALL contain two files

### Requirement: MCP tool search_semantic
Tool `search_semantic` SHALL accept `query :: String` (required), `mode :: String` (`hybrid`, `text` or `embedding`; default `hybrid`) and `limit :: Int` (default 10). SHALL rank nodes with the `semantic-node-search` capability and return at most `limit` entries, each with `id`, `label`, `kind`, `source_file`, `community_id`, `score`, `text_score`, `embedding_score` and `community_score`, plus top-level `mode_used` and, when a fallback happened, `fallback_reason`. An unknown `mode` or a missing `query` SHALL return an error naming the argument.

#### Scenario: Hybrid search through MCP
- **WHEN** client calls `search_semantic` with `query="authentication"` and `limit=5` on a graph with embeddings and a reachable embedding provider
- **THEN** the server SHALL return at most 5 ranked nodes with per-component scores and `mode_used = "hybrid"`

#### Scenario: Fallback reported through MCP
- **WHEN** client calls `search_semantic` with `mode="embedding"` while the embedding provider is unreachable
- **THEN** the server SHALL return text-ranked nodes with `mode_used = "text"` and `fallback_reason = "provider_error"`, not a JSON-RPC error

#### Scenario: Provider slower than the request deadline
- **WHEN** client calls `search_semantic` in `hybrid` mode with `requestTimeoutMs=200` while the embedding provider does not answer within that time
- **THEN** the server SHALL answer once the deadline passes with `timed_out = true` and a `partial` holding the text-mode ranking with `fallback_reason = "embedding_timeout"`

#### Scenario: Invalid mode
- **WHEN** client calls `search_semantic` with `mode="fuzzy"`
- **THEN** the server SHALL return an error naming `mode` and the accepted values

### Requirement: Conversation summary generation
Tool `add_conversation` SHALL accept an optional `answer :: String` in addition to `question`, `answer_summary` and `source_nodes`. The stored summary SHALL be chosen in this order: (1) `answer_summary` when non-empty (`summary_source = "provided"`); (2) when `answer` is non-empty and a summarisation provider is configured, the summary returned by that provider for the question and answer, trimmed and capped at the configured `max_tokens` (`summary_source = "llm"`); (3) when `answer` is non-empty, its first 200 characters (`summary_source = "answer_excerpt"`); (4) otherwise the question text (`summary_source = "question"`). A provider failure or a call exceeding `timeout_seconds` SHALL fall through to the next rule and SHALL NOT fail the tool call. The response SHALL include `summary_source` and the chosen `summary`, plus `summary_fallback_reason` (`provider_error`, `timeout` or `empty_reply`) when the provider was asked but its reply was not used, and the stored conversation file SHALL hold the chosen summary. The provider call SHALL be bounded by the shorter of `timeout_seconds` and the call's request timeout. The summarisation provider SHALL be configured under `summarization` in `graphos.yaml`, with `provider: none` as the default; with `provider: none` no question or answer text SHALL be sent.

#### Scenario: Provided summary wins
- **WHEN** client calls `add_conversation` with a non-empty `answer_summary` and a non-empty `answer` while a provider is configured
- **THEN** the stored summary SHALL equal `answer_summary`, no provider call SHALL be made, and `summary_source` SHALL be `"provided"`

#### Scenario: LLM summary
- **WHEN** client calls `add_conversation` with an empty `answer_summary` and an `answer`, and the configured provider returns `Auth goes through LoginService.`
- **THEN** the stored summary SHALL be `Auth goes through LoginService.` and `summary_source` SHALL be `"llm"`

#### Scenario: No provider configured
- **WHEN** `summarization.provider` is `none` and client calls `add_conversation` with an empty `answer_summary` and an `answer` of 500 characters
- **THEN** the stored summary SHALL be the first 200 characters of the answer and `summary_source` SHALL be `"answer_excerpt"`

#### Scenario: Provider failure
- **WHEN** the configured provider returns an error or exceeds `timeout_seconds` for a call with an empty `answer_summary` and an `answer`
- **THEN** the tool SHALL still succeed, with `summary_source = "answer_excerpt"`

#### Scenario: Question-only conversation
- **WHEN** client calls `add_conversation` with only `question`
- **THEN** the stored summary SHALL equal the question and `summary_source` SHALL be `"question"`

### Requirement: Community assignment for nodes created at runtime
When `cypher_mutate` creates a node, the server SHALL assign it to exactly one community before the response is sent: the community that holds the largest summed edge weight among the node's neighbours (both directions), ties broken by the lower community id; when the node has no neighbour in any code community, a new community whose id is greater than every existing id. Only code nodes count as neighbours, so a conversation node is never a candidate; community 0 SHALL be assigned to a code node only when it holds the largest weight through neighbours that are code nodes in it (a code community numbered 0 by the pipeline), and a new community SHALL never be community 0. A node alone in a community created this way SHALL be re-assigned by the same rule when a later mutation gives it its first neighbour. Deleting a node SHALL remove it from its community, and an emptied community SHALL be removed. The `cypher_mutate` response SHALL list each created node with its assigned community id under `assigned_communities`. A node's `community` property (Cypher `n.community`, the `community_id` of `get_node`) SHALL equal its live community, and a `cypher_mutate` statement that writes it (`SET` or `REMOVE n.community`, or a `community` property on a created node) SHALL be rejected without applying anything.

#### Scenario: Node joins its neighbour's community
- **WHEN** client calls `cypher_mutate` with `query="MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"` and `f1` is in community 4
- **THEN** `get_community` for `f_new` SHALL return community 4, and the response SHALL contain `assigned_communities = {"f_new": 4}`

#### Scenario: Node joins its neighbour's code community 0
- **WHEN** client calls the same statement and `f1` is a code node in community 0
- **THEN** the response SHALL contain `assigned_communities = {"f_new": 0}`

#### Scenario: Community property follows the live community
- **WHEN** client creates `f_new` next to community 4 and then calls `cypher_query` with `query="MATCH (n) WHERE n.id = 'f_new' RETURN n.community"`
- **THEN** the row SHALL be `[4]`, and `get_node` for `f_new` SHALL report `community_id = 4`

#### Scenario: Writing the community property is rejected
- **WHEN** client calls `cypher_mutate` with `query="MATCH (n) WHERE n.id = 'f1' SET n.community = 12"`
- **THEN** the call SHALL fail with an error naming the community property, and the communities SHALL be unchanged

#### Scenario: Isolated node gets its own community
- **WHEN** client calls `cypher_mutate` with `query="CREATE (n:Concept {id: 'c_new'})"` on a graph whose highest community id is 12
- **THEN** `c_new` SHALL be assigned community 13, not community 0

#### Scenario: Singleton joins a community when connected
- **WHEN** `c_new` from the previous scenario later gains an edge to a node of community 4 through `cypher_mutate`
- **THEN** `get_community` for `c_new` SHALL return community 4 and community 13 SHALL no longer exist

### Requirement: Periodic re-clustering after structural mutations
The server SHALL count structural mutations (any `cypher_mutate` call that creates or deletes nodes or relationships). When the count reaches the configured `recluster_after` (default 50; 0 disables; a negative value SHALL be rejected at configuration load), the server SHALL re-cluster the code graph with the project's clustering configuration without blocking request handling. It SHALL publish the new partition over the current graph: nodes deleted while it ran SHALL be left out, and nodes created while it ran SHALL be placed by the runtime assignment rule, so that a stream of mutations cannot prevent a re-cluster from being published. The count SHALL then restart at the number of structural mutations the re-clustered snapshot did not include, and a further re-cluster SHALL run while it is at the threshold. A re-cluster whose clusterer fails SHALL publish nothing, and the next structural mutation SHALL start a new one. The conversation members of community 0 SHALL be preserved unchanged across a re-cluster, and the new partition SHALL place no code node in community 0. The `cypher_mutate` response that reaches the threshold SHALL report `recluster_scheduled = true`.

#### Scenario: Threshold triggers a re-cluster
- **WHEN** `recluster_after` is 3 and client sends three structural `cypher_mutate` calls
- **THEN** the third response SHALL report `recluster_scheduled = true`, and once the re-cluster completes every code node SHALL belong to exactly one community of the new partition

#### Scenario: Reads continue during a re-cluster
- **WHEN** a re-cluster is running and client calls `get_node`
- **THEN** the call SHALL be answered from the current state without waiting for the re-cluster

#### Scenario: Re-cluster overtaken by a mutation
- **WHEN** `recluster_after` is 1 and a structural mutation creating `helper2` next to `f1` is applied while a re-cluster is running
- **THEN** the running re-cluster's partition SHALL be published with `helper2` in the community of `f1`, and a new re-cluster SHALL run over the graph that includes `helper2`

#### Scenario: Mutations faster than clustering
- **WHEN** structural mutations keep arriving faster than one clustering completes
- **THEN** re-clustered partitions SHALL still be published while the mutations continue

#### Scenario: Conversation recorded during a re-cluster
- **WHEN** client calls `add_conversation` while a re-cluster is running
- **THEN** after the re-cluster the conversation SHALL be in community 0 and `select_context include_history=true` SHALL select it

### Requirement: Persistence carries live communities
When `cypher_mutate` persists with `persist=true`, the written `graph.json` SHALL contain the server's live community assignment, including runtime-assigned and re-clustered communities, and SHALL NOT contain community 0 conversation nodes.

#### Scenario: Persisted runtime node keeps its community
- **WHEN** client creates `f_new` next to community 4 and then calls `cypher_mutate` with `persist=true`
- **THEN** reloading `graph.json` SHALL show `f_new` as a member of community 4
