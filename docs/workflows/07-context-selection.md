# 07 — Context Selection

> `graphos query <question>` (via MCP `select_context`)

Select a minimal, high-signal subgraph from the knowledge graph for LLM consumption. This is the core of Graphos's value proposition: instead of sending raw files to an LLM, send only what matters.

---

## Why This Workflow Exists

LLMs have limited context windows. Sending an entire codebase wastes tokens on irrelevant code. Context selection acts as a **context compressor**: given a question, it finds the smallest subgraph that answers it.

```
 WITHOUT context selection              WITH context selection
 ┌─────────────────┐                   ┌─────────────────┐
 │  Entire codebase │                   │  Relevant       │
 │  500k tokens    │                   │  subgraph       │
 │                 │                   │  1.5k tokens   │
 │  Most tokens   │                   │  Every token   │
 │  wasted on     │                   │  relevant      │
 │  irrelevant    │                   │                 │
 │  code          │                   │                 │
 └─────────────────┘                   └─────────────────┘
```

---

## Flow

```
┌──────────────────────────────────────────────────────────────────┐
│               CONTEXT SELECTION PIPELINE                         │
│                                                                  │
│  User Question                                                   │
│      │                                                           │
│      ▼                                                           │
│  ┌─────────────────────────┐                                     │
│  │  COMPLEXITY CLASSIFIER  │                                     │
│  │  (UseCase/SelectContext)│                                     │
│  │                         │                                     │
│  │  Analyzes: number of    │                                     │
│  │  terms, specificity,   │                                     │
│  │  scope breadth          │                                     │
│  └──────────┬──────────────┘                                     │
│              │                                                    │
│              ▼                                                    │
│  ┌────────────────────────────────────────────────────────┐      │
│  │  CLASSIFICATION RESULT                                │      │
│  │                                                        │      │
│  │  Focused       → single function/class                │      │
│  │  ModuleLevel  → one community                        │      │
│  │  CrossModule   → spans multiple communities           │      │
│  │  Architectural → system-wide structure                 │      │
│  │  Exploratory   → broad, unclear scope                  │      │
│  └──────────┬────────────────────────────────────────────┘      │
│             │                                                    │
│             ▼                                                    │
│  ┌────────────────────────────────────────────────────────┐      │
│  │  STRATEGY SELECTION                                  │      │
│  │                                                      │      │
│  │  Focused/Module  → Community-aware                   │      │
│  │  CrossModule     → Path-based                        │      │
│  │  Architectural  → God nodes + bridges + structure     │      │
│  │  Exploratory     → Relevance-weighted BFS             │      │
│  └──────────┬───────────────────────────────────────────┘      │
│             │                                                    │
│             ▼                                                    │
│  ┌─────────────────────────┐                                    │
│  │  BUDGET ALLOCATION     │                                     │
│  │                         │                                     │
│  │  Focused:     500 tok   │                                     │
│  │  Module:    1500 tok   │                                     │
│  │  CrossMod:  2500 tok   │                                     │
│  │  Architect: 3000 tok   │                                     │
│  │  Exploratory: 2000 tok │                                     │
│  └──────────┬──────────────┘                                    │
│              │                                                    │
│              ▼                                                    │
│  ┌─────────────────────────────────────────────────────┐        │
│  │  COMPACT MARKDOWN OUTPUT                            │        │
│  │                                                     │        │
│  │  Each node: id, kind, signature, line range        │        │
│  │  Each edge: from → to, relation, confidence        │        │
│  │  Communities: label, size, cohesion               │        │
│  │  Bridge nodes flagged                              │        │
│  └─────────────────────────────────────────────────────┘        │
│                                                                  │
└──────────────────────────────────────────────────────────────────┘
```

---

## Five Selection Strategies

### Strategy 1: Community-Aware (Focused / Module-Level)

Best for: "How does the parser work?", "What does AuthModule do?"

```
1. Find best-matching node in graph
2. Get that node's community
3. Include ALL nodes from that community
4. Include bridge nodes connecting to adjacent communities
5. Exclude all other communities
```

Token savings: 80–95% for focused queries.

### Strategy 2: Path-Based (Cross-Module)

Best for: "How does authentication connect to the database?"

```
1. Find two best-matching nodes (source, target)
2. Compute shortest_path between them
3. Include: all nodes on the path + their immediate neighbors
4. Include: communities of path nodes
5. Budget determines neighbor depth
```

### Strategy 3: Architectural (System-Wide)

Best for: "What are the main modules and how do they connect?"

```
1. Include all god nodes (highest-degree hubs)
2. Include all bridge nodes (articulation points)
3. Include community structure (labels, sizes, cohesion)
4. Include inter-community edges
5. Minimal per-node detail — focus on structure
```

### Strategy 4: Relevance-Weighted BFS (Exploratory)

Best for: "Tell me about error handling" (broad, unclear scope)

```
1. Start from best-matching nodes
2. BFS with token budget
3. Score each visited node:
   - Label similarity to query: +3
   - Same community as start: +2
   - Edge confidence EXTRACTED: +2
   - Edge confidence INFERRED: +1
   - Bridge node: +2
   - God node (high degree): +1
4. Sort by score, include top-N within budget
```

### Strategy 5: Differential (within one MCP session)

Differential is not a fifth way to pick nodes: it runs on top of whichever
strategy the question gets. The MCP server remembers every node and edge
`select_context` rendered in the session (one stdio server process = one
client), with the value each was sent with. With `differential=true` the
normal selection runs, then everything already sent is subtracted:

```
Call 1: "parseConfig"                 → community 1, 6 nodes (all recorded)
Call 2: "parseConfig" differential    → 0 nodes, "Already provided: 6 nodes in communities 1, 2"
Call 3: "parseConfig error handling"
        differential                  → only the 2 error-handling nodes not sent before
Call 4: any question, reset=true      → record cleared first: a full answer again
```

- The result is always a subset of the non-differential answer, marked
  `strategy = differential_context`, and starts with an `Already provided`
  line naming how many selected nodes were skipped and their communities;
  `omitted_known` carries the count.
- A node deleted (and possibly re-created) or changed by a mutation is no
  longer "known": every state change prunes the record to the nodes and
  edges the graph still holds with the same value, so the record never
  outgrows the graph.
- Nodes the token budget cut from the markdown, and calls that failed or
  timed out, are not recorded.
- The server cannot see the client's context window: if earlier answers were
  dropped, call with `reset=true`.

---

## Budget Allocation

| Query Type | Graph Context | Source Code | Headroom |
|-----------|--------------|-------------|----------|
| Focused | 500 tokens | 2000 tokens | 75% |
| Module-level | 1500 tokens | 4000 tokens | 55% |
| Cross-module | 2500 tokens | 3000 tokens | 55% |
| Architectural | 3000 tokens | 1000 tokens | 70% |
| Exploratory | 2000 tokens | 2000 tokens | 65% |

---

## Chat History Filtering

Context selection excludes the synthetic chat community (community 0) by default. This prevents conversation memory from polluting code structure context. Opt in with `include_history=true` to include past conversation nodes.

### Recency weighting

`select_context` multiplies the relevance of every node that carries a capture timestamp (conversation nodes) by a recency boost:

```text
boost = max(min_boost, max_boost * exp(-ln 2 * age_hours / (half_life_days * 24)))
```

`age_hours` runs from the capture time to the moment of the call (a future timestamp counts as age 0, so it gets `max_boost`). Nodes without a timestamp, which today means every code node, keep a factor of exactly 1.0, so code-only selection is unchanged. Timestamps are read in ISO 8601 (`2026-04-17T18:00:00Z`) and in the compact form `add_conversation` writes (`2026-04-17T180000Z`); a timestamp that does not parse counts as undated.

With the defaults the boost is 2.0 at capture, about 1.81 after a day, 1.0 after a week, about 0.10 after 30 days and 0.1 (the floor) beyond that. Tune it in `graphos.yaml`:

```yaml
temporal:
  half_life_days: 7   # must be > 0
  max_boost: 2.0      # boost at age 0
  min_boost: 0.1      # floor; 0 <= min_boost <= max_boost
```

An invalid `temporal:` section fails config loading.

> **Scope today.** Recency weighting applies to every conversation in the history view that `select_context` reads with `include_history=true`: those recorded with `add_conversation` in this session and those from earlier sessions, which the server restores from `<output>/memory/` as graph nodes at startup (mcp-conversation-persistence). Graphs built from code carry no capture timestamps, so code nodes always keep a factor of 1.0.

### Discussed-node boost

With `include_history=true`, a code node referenced by past conversations (their `source_nodes`) has its relevance multiplied by `min(cap, 1 + weight * S)`, where `S` is the sum of those conversations' recency boosts at the call's reference time (an undated conversation counts 1.0). A heavily and recently discussed node therefore ranks higher, but never by more than `cap`. Nodes no conversation references keep 1.0, and with `include_history=false` no boost applies at all. Tune it in `graphos.yaml`:

```yaml
history_boost:
  weight: 0.25   # >= 0, finite
  cap: 2.0       # >= 1, finite
```

An invalid `history_boost:` section (a negative or infinite `weight`, `cap < 1` or infinite) fails config loading.

In the relevance-weighted (exploratory) strategy, the reported `match_score` is the sum of the top three weighted relevance scores. The community-aware and path-based strategies still report the raw match-score sum, and only their ranking is weighted.

### Performance

Everything selection reads that does not depend on the query is prepared once
per graph state: lowercased labels, parsed capture timestamps, node →
community maps (with and without the chat community), bridges from the
precomputed analysis, one representative per community and a successor table
for shortest paths. The MCP server keeps two prepared contexts in its live
state, one over the code graph and one over the history view, and rebuilds
them on every mutation or recorded conversation; each structure is built on
first use. A call then makes one pass over the labels — shared by
classification and selection — and otherwise works on its candidates: edges
come from the selected nodes' key ranges, and the path-based strategy runs a
breadth-first search that returns the same path the FGL search did.

Library callers that select repeatedly over one graph can do the same with
`prepareSelection` and `selectContextPrepared` (`Graphos.UseCase.SelectContext`);
the graph-taking functions prepare a context per call and return the same
results.

`cabal bench select-context-timing` times every complexity class on synthetic
10k, 50k and 100k-node graphs (`--graph FILE` adds a real `graph.json`); the
recorded results are in
`openspec/changes/context-selection-performance/BENCHMARK.md`. On the
reference machine a call stays under 50 ms at 100k nodes for every class.

---

## Prerequisite

Requires an existing `graph.json` with community assignments. Run the full pipeline first.