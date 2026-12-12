# 08 — MCP Server

> `graphos --mcp graphos-out/graph.json`

Expose the knowledge graph as an MCP (Model Context Protocol) server, allowing AI agents to query, explore, and persist conversation memory via JSON-RPC over stdio.

---

## Architecture

```
┌──────────────────────────────────────────────────────────────┐
│                    MCP SERVER                                │
│                                                              │
│  Protocol: JSON-RPC 2.0 over stdio                         │
│  Version: 2024-11-05                                       │
│  Transport: stdin/stdout — one JSON object per line         │
│                                                              │
│  Startup:                                                   │
│  1. Load graph.json (nodes, edges, communities, cohesion) │
│  2. Run analysis (god nodes, bridges, suggestions)       │
│  3. Restore <output>/memory/conv_*.md into the live state │
│     (community 0 nodes + one-way edges; dangling edges    │
│     dropped, unreadable files skipped, counts on stderr)  │
│     (graphos-out/memory/ unless output: is configured)    │
│  4. Enter JSON-RPC request loop                            │
│                                                              │
│  Shutdown:                                                  │
│  - Nothing to flush: a conversation is on disk when         │
│    add_conversation returns                                  │
│  - No explicit shutdown message required                     │
└──────────────────────────────────────────────────────────────┘
```

---

## Chat History Architecture

```
┌──────────────────────────────────────────────────────────────┐
│           CONVERSATION MEMORY DESIGN                         │
│                                                              │
│  During Leiden:    Communities 1..N (pure code clusters)    │
│  After Leiden:     Community 0 = synthetic chat community   │
│                                                              │
│  Edges are ONE-WAY:                                        │
│  conversation ──▶ code node  (chat references code)         │
│  code ──/▶▶ conversation  (degree stays pure)              │
│                                                              │
│  select_context:                                            │
│    Default: EXCLUDES community 0 (no pollution)             │
│    include_history=true: INCLUDES community 0               │
│                                                              │
│  Storage: <output>/memory/conv_*.md (atomic writes)         │
│  Format: YAML frontmatter (JSON-escaped values) + body      │
│  Restored at every startup; history reads the live state    │
└──────────────────────────────────────────────────────────────┘
```

**Why this design**: Code node degrees are never affected by conversations. Community detection is never influenced by chat history. Chat memory is optional and non-polluting.

**Code → conversations without back-edges**: the server keeps a reverse index from each node id to the conversations that reference it, beside the conversations (not in the code graph). `conversation_history node_id=<id>` reads it to answer "which conversations discussed this node?", newest first, and `select_context include_history=true` uses it to boost the code nodes that keep coming up: `min(cap, 1 + weight * sum of their conversations' recency boosts)`, tuned under `history_boost:` in `graphos.yaml`:

```yaml
history_boost:
  weight: 0.25   # >= 0, finite
  cap: 2.0       # >= 1, finite; 1 disables the boost
```

A conversation whose timestamp does not parse counts 1.0 in the sum.

---

## Tool Inventory (12 Tools)

| # | Tool | Purpose | Key Params |
|---|------|---------|------------|
| 1 | `query_graph` | BFS/DFS graph traversal | question, mode, budget |
| 2 | `get_node` | Node details by ID | node_id |
| 3 | `get_neighbors` | Neighbors of a node, capped at `maxRequestNodes` (object with `truncated`/`omitted`) | node_id, maxRequestNodes |
| 4 | `get_community` | Community membership (20 member ids by default, `truncated`/`omitted`) | node_id, maxRequestNodes |
| 5 | `god_nodes` | Highest-degree hub nodes | top_n |
| 6 | `graph_stats` | Graph statistics | (none) |
| 7 | `shortest_path` | Path between two nodes | from, to |
| 8 | `bridge_nodes` | Articulation points | (none) |
| 9 | `select_context` | LLM context selection | question, budget, include_history, verbose |
| 10 | `add_conversation` | Persist exchange memory | question, answer_summary, answer, source_nodes |
| 11 | `conversation_history` | Search past exchanges, or the ones that discussed a node | query, node_id, limit |
| 12 | `search_semantic` | Hybrid text + embedding node search, text fallback | query, mode, limit |

---

## Tool Groups

### Read-Only Graph Navigation

`query_graph`, `get_node`, `get_neighbors`, `get_community`, `god_nodes`, `graph_stats`, `shortest_path`, `bridge_nodes`, `search_semantic`

These tools are safe, idempotent, and never modify the graph. `search_semantic` sends one request to the configured embedding endpoint per call in `hybrid` or `embedding` mode when the graph has embeddings; see [the reference](../reference/mcp-tools.md#14-search_semantic).

### Context Selection

`select_context` — the core tool for LLM context optimization. See [07 — Context Selection](07-context-selection.md).

### Conversation Memory

`add_conversation`, `conversation_history` — write and read persistent cross-session memory.

A conversation stored without `answer_summary` no longer keeps a placeholder: pass the full `answer` and the server stores a summary, from the `summarization:` provider when one is configured (opt-in, default `provider: none`, bounded by `timeout_seconds`), else the first 200 characters of the answer, else the question. The response says which (`summary_source`). See [the tool reference](../reference/mcp-tools.md#12-add_conversation).

### Recording Knowledge

`cypher_mutate` — record nodes and relationships an agent learns, for example
`MATCH (a {id: 'f1'}) CREATE (n:Concept {id: 'c_new', label: 'Retry policy'})-[:References]->(a)`.
Each created node joins the community of its most-connected neighbours (or a
new community when it has none) and the response lists it under
`assigned_communities`, so `select_context` reaches it immediately. After
`recluster_after` structural mutations the server re-clusters in the
background with the project's clustering configuration:

```yaml
mcp:
  recluster_after: 50   # structural cypher_mutate calls between re-clusters; 0 disables
```

`persist=true` writes `graph.json` with the live communities. See
[the reference](../reference/mcp-tools.md#3-cypher_mutate).

---

## Typical Agent Workflow

```
1. User asks: "How does authentication work?"
2. Agent calls select_context(question="how does authentication work")
3. Agent receives compact markdown context (~1500 tokens)
4. Agent includes context in prompt to LLM
5. LLM generates answer using graph context
6. Agent calls add_conversation(question, summary or answer, source_nodes)
7. Next session: the server restores the exchange as a graph node, so
   conversation_history and select_context(include_history=true) find it
```

---

## Node Metadata

Each node carries metadata from LSP extraction:

| Field | Description | LLM Value |
|-------|-------------|-----------|
| `kind` | Function, Class, Method, Interface, etc. | Changes reasoning completely |
| `line_start` + `line_end` | Exact code range | Enables `read_file("Auth.hs", 42, 58)` |
| `signature` | Type signature | Understand without reading file |
| `community_id` | Which community | "This belongs to Parser community" |
| `degree` | Number of connections | High = important hub |
| `is_bridge` | Connects communities | Cross-cutting concern |

---

## Prerequisite

Requires a pre-built `graph.json`. Run the full pipeline first.