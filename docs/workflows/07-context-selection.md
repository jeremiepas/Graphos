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

### Strategy 5: Differential (Cross-Session Memory)

Across multiple exchanges in the same conversation:

```
Exchange 1: Include community A + bridges (1000 tokens)
Exchange 2: Query matches community A → reuse context
           + expand to community B via bridges (+300 tokens)
Exchange 3: Topic shifted to community C
           → Drop community A context
           → Keep community B bridges
           → Add community C
```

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

> **No runtime effect yet.** The MCP server reads past conversations from `memory/` into community 0 but does not insert them into the graph as nodes, and graphs built from code carry no capture timestamps. Until conversations are inserted as graph nodes (the `mcp-mutable-graph-state` change), every node selected at runtime gets a factor of 1.0, so `select_context` ranks exactly as before. The weighting applies as soon as dated nodes are present in the loaded graph.

In the relevance-weighted (exploratory) strategy, the reported `match_score` is the sum of the top three weighted relevance scores. The community-aware and path-based strategies still report the raw match-score sum, and only their ranking is weighted.

---

## Prerequisite

Requires an existing `graph.json` with community assignments. Run the full pipeline first.