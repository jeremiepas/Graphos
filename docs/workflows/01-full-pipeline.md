# 01 — Full Pipeline

> `graphos <path>`

The primary Graphos workflow. Scans a directory, extracts code structure via LSP, builds a knowledge graph, detects communities with Leiden, infers additional edges, analyzes the result, and exports in multiple formats.

---

## Stages

```
┌──────────┐   ┌──────────┐   ┌──────────┐   ┌──────────┐
│  DETECT  │──▶│ EXTRACT  │──▶│  BUILD   │──▶│ CLUSTER  │
│    1     │   │    2     │   │    3     │   │    4     │
└──────────┘   └──────────┘   └──────────┘   └────┬─────┘
                                                   │
                                                   ▼
┌──────────┐   ┌──────────┐   ┌──────────┐   ┌──────────┐
│  EXPORT  │◀──│ ANALYZE  │◀──│RE-CLUSTER│◀──│  INFER   │
│    7     │   │    6     │   │    5b    │   │    5    │
└──────────┘   └──────────┘   └──────────┘   └──────────┘
```

---

## Stage 1: Detect

**Module**: `UseCase/Detect.hs`

**Input**: Filesystem path

**Process**:
- Recursively scan directory for files by extension
- Categorize into: CodeFiles, DocFiles, PaperFiles, ImageFiles, VideoFiles
- Respect `.gitignore` patterns and sensitive file exclusion rules

**Output**: `Detection { fileCategories, totalFiles, warnings }`

**Why**: Determines which extractors to run. Code files go to LSP, docs to LLM, papers to PDF mining, images to vision, video/audio to transcription.

---

## Stage 2: Extract

**Module**: `UseCase/Extract.hs`

**Input**: Detection + PipelineConfig

**Process** (parallel per language, `cfgThreads`):

```
Code Files ──┬─▶ LSP Extraction      (Infrastructure/LSP/*.hs)
             │    Spawn server → initialize → documentSymbol → references → shutdown
             │
             ├─▶ Tree-sitter Extraction (Infrastructure/Extract/TS/*.hs)
             │    Built-in or runtime grammar → parse CST → convert to Domain types
             │
             ├─▶ Command Extraction (Infrastructure/Extract/Command.hs)
             │    Spawn declared argv → decode graph.json-shaped stdout → qualify ids
             │    (no shell; {file}/{files}; timeout; per-file error isolation)
             │
             └─▶ Stub Extraction (one node per file, last resort)

.hs Files  ──▶ UseCase/Extract/Haskell.hs (specialized import/decl parsing)
.md Files  ──▶ UseCase/Extract/Markdown.hs (headings + wiki-links)
Papers     ──▶ PDF citation mining + concept extraction
Images     ──▶ LLM vision (descriptions + relationships)
Video/Audio▶ Whisper transcription → LLM extraction
```

### Custom extractors

Per extension, `graphos.yaml` can replace the compiled-in binding:

- **`mode: command`** runs an external argv (never a shell string) and reads
  graph.json-shaped `nodes`/`edges` from stdout. `{file}` is substituted with
  the file being extracted; `{files}` splices every batch input as its own argv
  element. `batch: true` makes one invocation serve all files of that
  extension, and `timeout` caps each invocation (60 s by default). Output is
  schema-validated, node ids are prefixed with a per-file directory bucket, and
  the extraction merges like any other.
- **`mode: tree-sitter` + `grammar_path`** loads a user-supplied grammar `.so`
  at runtime (tree-sitter ABI 9-11) and optionally applies
  `definitions.scm` / `imports.scm` / `calls.scm` from `queries`.
- **`resolve:`** maps an extension to a built-in import resolver (`package`,
  `psr4`, `module-path`, `path-prefix`), replacing hardcoded per-language
  import handling. A config entry overrides the built-in resolver for that
  extension and logs a warning.

Every command/grammar failure is recorded as an `ExtractionError` and the file
is stub-extracted; other files and the rest of the pipeline continue. Command
extractors are gated by `allow_command_extractors` (on in the CLI, off in the
library; `--no-command-extractors` disables them) and are never spawned for
sensitive or ignored paths.

**SHA256 Cache**: Each file's hash is checked. If unchanged since last run, extraction is skipped.
The config fingerprint also covers command argv/batch/timeout, the command
gate, runtime grammar library size and mtime, query stamps, and `resolve:`
entries, so changing any of them invalidates cached extractions.

**Output**: `Extraction { nodes: [Node], edges: [Edge], errors: [ExtractionError] }`

---

## Stage 3: Build

**Module**: `UseCase/Build.hs`

**Input**: List of Extractions + directed flag

**Process**:
- Merge all extractions into a single graph
- Deduplicate nodes by NodeId, edges by (source, target)
- Build forward and backward adjacency maps

**Output**: `LabeledGraph { gNodes: Map NodeId Node, gEdges: Map (NodeId,NodeId) Edge }`

**Checkpoint**: Saved to `graphos-out/cache/graph.checkpoint.json` for resume capability.

**Why separate from extract**: Build is pure — testable without any IO. Extraction is IO-heavy (LSP servers, LLM calls). Separating them keeps the pure logic isolated.

### Troubleshooting: Build drops

Build drops every edge whose source or target is not a node of the merged
extraction. The log says how many, out of how many edges it was handed, and
then which kinds, largest group first (at most 10 groups), each with one
example edge id:

```
  Build drops: 162 edges with unknown endpoints (of 1904 handed to Build), 12 collapsed duplicate (source,target) keys
    contains / source missing: 92 (e.g. …)
    references / target missing: 70 (e.g. …)
```

The line is a WARN when more than half of the edges were dropped: at that
rate an extractor is usually broken, not merely pointing outside the corpus.
What each group usually means:

| Group | Usual cause |
|-------|-------------|
| `… / target missing` | The edge points at a symbol or file outside the corpus: a dependency (`node_modules`, the standard library), an ignored or excluded file, or a definition the language server returned outside the input root. Often expected. |
| `… / source missing` | The extractor emitted an edge from a node it never emitted, typically a file or container node built under a different id than the one the node itself got (for example a `contains` edge whose source is the bare file stem `ports` instead of the file node's id). This is an extractor bug worth reporting. |
| `… / both missing` | Neither end is a node: the edge came from a file whose nodes were all discarded (a placeholder dropped by import resolution, a collapsed or failed file). |

`--verbose` logs every dropped edge at DEBUG, one line each, with its id,
relation, source, target and source file. Every build also writes the full
list to `graphos-out/cache/build-drops.jsonl`, one JSON object per line, and
removes the file when nothing was dropped, so it always describes the last
build (a `--watch` tick refreshes it too):

```json
{"id":"…","relation":"contains","source":"…","target":"…","missing":"source","source_file":"src/a.ts"}
```

`missing` is `source`, `target` or `both`. `source_file` is the source file
of the endpoint that exists; when both are missing it is the file part of the
edge id when the id has one, else `unknown`. To count the groups yourself:

```bash
jq -r '"\(.relation) / \(.missing)"' graphos-out/cache/build-drops.jsonl | sort | uniq -c | sort -rn
jq -r '.source_file' graphos-out/cache/build-drops.jsonl | sort | uniq -c | sort -rn | head
```

Duplicate (source,target) keys are not listed: they collapse into one edge and
lose no connection.

---

## Stage 4: Cluster

**Module**: `UseCase/Cluster.hs` + `Domain/Community.hs`

**Input**: LabeledGraph + Resolution

**Process**:
1. Convert to FGL graph (`Domain.Graph.Analysis.toCachedFGL`, sequential node indices)
2. Run Leiden community detection (3 phases: local moving → refinement → aggregation)
3. Merge small communities below `resMinSize` using `resMergeInto` strategy
4. Compute cohesion scores for all communities

**Output**: `(CommunityMap, CohesionMap)`

**Resolution (`--resolution`, Leiden gamma)**: higher gamma gives more, smaller
communities; lower gamma gives fewer, larger ones. Without the flags, the Leiden
parameters are tuned by graph size (community-detection, PRD §5.2):

| Nodes | gamma | min size (`--min-comm-size`) | max iterations (`--max-leiden-iterations`) |
|-------|-------|------------------------------|--------------------------------------------|
| < 1k | 1.0 | 3 | 50 |
| 1k–10k | 0.8 | 5 | 30 |
| 10k–100k | 0.5 | 10 | 20 |
| ≥ 100k | 0.4 | 15 | 12 |

Each flag overrides only its own value, and the run logs the effective gamma at
INFO before clustering. Lowering gamma on a large graph does not shrink its
biggest community; it grows it. The lower auto-tuned gamma of the larger bands
therefore makes the biggest community larger, and the community-size cap then
splits it (see the caveat below). Measured with `--cluster-only
--no-community-cap` on a 23,253-node graph:

| gamma | communities | largest community |
|-------|-------------|-------------------|
| 0.25 | 128 | 13,469 |
| 0.5 | 197 | 12,404 |
| 1.0 | 401 | 8,992 |
| 2.0 | 1,054 | 2,019 |
| 4.0 | 1,278 | 355 |

**Caveat — dense subgraphs**: raising gamma can break up a loosely connected
giant community, but no resolution value splits a densely-connected subgraph;
Leiden keeps a dense blob together at any gamma. The remedy is the
post-Leiden community-size cap (`--max-community-fraction FRAC`, default 0.05
of all nodes; `--no-community-cap` disables it), which splits any community
above the cap.

---

## Stage 5: Infer

**Module**: `UseCase/Infer.hs`

**Input**: EdgeDensity + LabeledGraph + CommunityMap

**Process**: Add edges based on density setting:

| Density | What Gets Inferred |
|---------|-------------------|
| Sparse | No inferred edges |
| Normal | Bridge edges + transitive dependencies |
| Dense | + shared context edges |
| Maximum | + lower thresholds for shared context |

**Output**: Enriched LabeledGraph (original + inferred edges)

**Why**: Raw LSP extraction misses relationships that are structurally implied. Inference recovers bridge edges between communities and transitive dependencies that LSP doesn't report.

---

## Stage 5b: Re-Cluster

**Process**: Run Leiden again on the enriched graph. Inferred edges can shift community boundaries.

---

## Stage 6: Analyze

**Module**: `UseCase/Analyze.hs` + `Domain/Analysis.hs` + `Domain/Graph/Analysis.hs`

**Input**: Enriched graph + CommunityMap + CohesionMap

**Process**:
- Compute community statistics (size, density, cohesion)
- Identify **god nodes**: highest-degree nodes per community
- Find **surprising connections**: edges between distant communities
- Detect **bridge nodes**: articulation points between communities
- Generate **suggested questions** for LLM exploration

**Output**: `Analysis { godNodes, surprisingConnections, suggestedQuestions, bridgeNodes, communityStats }`

**Scoring backend**: the surprise score is computed by the Haskell reference by default. A build with the `lean-critique` Cabal flag can score it with the Lean 4 library instead, selected by `GRAPHOS_CRITIQUE_BACKEND` and logged at the start of this stage; see [Lean critique backend](../reference/lean-critique-backend.md).

**Why**: Analysis turns raw graph data into human- and LLM-consumable insights. God nodes tell you what matters. Bridge nodes tell you what connects modules. Surprising connections reveal hidden coupling.

---

## Stage 7: Export

**Module**: `UseCase/Export.hs` + `Infrastructure/Export/*.hs`

**Input**: Graph + Analysis + Config + Detection

**Process**: Generate all requested output formats.

**Always produced**:
| Format | File | Purpose |
|--------|------|---------|
| JSON | `graph.json` | Persistent, queryable knowledge graph |
| Report | `GRAPH_REPORT.md` | Human-readable audit |
| HTML | `graph.html` | Interactive vis.js visualization (unless `--no-viz`) |

**Optional formats**:
| Format | Flag | Purpose |
|--------|------|---------|
| Community graph | `--community-graph` | Community-level graph for LLM navigation |
| Obsidian vault | `--obsidian` | Markdown files with wiki-links |
| Neo4j Cypher | `--neo4j` | Graph database push |
| Memgraph | `--memgraph` | In-memory graph database push |
| SVG | `--svg` | Static visualization |
| GraphML | `--graphml` | Gephi/yEd format |

**Post-export**: Checkpoint file is removed. `graph.json` is the authoritative artifact.

---

## Skip-Clustering Mode

With `--no-cluster`, the pipeline runs stages 1–3, skips 4–5, and goes directly to report + export. Useful when only the raw graph structure is needed without community assignments.

---

## Configuration

| Flag | Default | Affects |
|------|---------|--------|
| `--directed` | undirected | Build stage: preserve edge direction |
| `--no-viz` | viz on | Export stage: skip HTML generation |
| `--no-cluster` | cluster on | Skip stages 4–5 |
| `--resolution N` | auto by size (1.0 below 1k nodes … 0.4 from 100k) | Cluster stage: Leiden gamma (higher = more, smaller communities; lower = fewer, larger) |
| `--max-community-fraction FRAC` | 0.05 | Cluster stage: post-Leiden community-size cap (splits dense blobs resolution cannot) |
| `--no-community-cap` | cap on | Cluster stage: keep raw Leiden communities |
| `--min-comm-size N` | auto by size (3 … 15) | Cluster stage: minimum community size |
| `--max-leiden-iterations N` | auto by size (50 … 12) | Cluster stage: max iterations |
| `--community-count-target N` | N/1000 from 100k nodes | Cluster stage: community-count target of the shape post-pass |
| `--no-community-merge` | merge on | Cluster stage: skip the merge-to-target half of the shape post-pass |
| `--no-seeded-recluster` | seeding on | Cluster stage: from 100k nodes, re-cluster Step 5 from singletons |
| `--community-graph` | off | Export stage: community-level graph |
| `--edge-density DENSITY` | normal | Infer stage: edge inference density, one of `sparse`, `normal`, `dense`, `maximum` |
| `--obsidian` | off | Export stage: Obsidian vault |
| `--neo4j` | off | Export stage: Neo4j push |
| `--svg` | off | Export stage: SVG export |
| `--graphml` | off | Export stage: GraphML export |
| `--label` | off | Post-cluster: LLM community labeling |