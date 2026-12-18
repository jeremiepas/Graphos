# CLI Reference

The `graphos` binary has one implicit pipeline command (`graphos [PATH]`) and 22
subcommands. This page is the single source of truth for the command surface; run
`graphos <command> --help` for the complete flag list.

## Pipeline (default command)

```bash
graphos [PATH] [options]
```

Builds the knowledge graph for `PATH` (default: `.`), then clusters, analyzes,
and exports to `graphos-out/`.

| Flag | Default | Description |
|------|---------|-------------|
| `--output, -o DIR` | `graphos-out` | Output directory |
| `--directed` | off | Preserve edge direction |
| `--deep` | off | Deep extraction mode |
| `--no-viz` | off | Skip `graph.html` |
| `--html-mode MODE` | `embedded` | `graph.html` data mode: `embedded` always embeds the payload; opt-in `auto` embeds below `--html-embed-threshold` and otherwise writes a remote document, `remote` never embeds (the document names `graphos serve`'s `api/payload` and slice API; open it through `graphos serve`) |
| `--html-embed-threshold BYTES` | `33554432` | Estimated payload (200 B/node + 24 B/edge) above which `--html-mode auto` emits a remote-mode document |
| `--update` | off | Incremental update from the last checkpoint |
| `--cluster-only` | off | Re-run clustering from a checkpoint without re-extracting |
| `--no-cluster` | off | Skip clustering entirely |
| `--fresh`, `--no-checkpoint` | off | Ignore any existing checkpoint and re-extract |
| `--watch` | off | Keep watching and re-run on file changes |
| `--community-graph` | off | Write `community_graph.json` |
| `--obsidian [DIR]` | off | Write an Obsidian vault |
| `--neo4j`, `--neo4j-push URI` | off | Emit Cypher or push to Neo4j |
| `--neo4j-push-mode MODE` | `subgraph` | `full`, `subgraph`, `community` |
| `--memgraph`, `--memgraph-push URI` | off | Emit Cypher or push to Memgraph |
| `--memgraph-push-mode MODE` | `subgraph` | `full`, `subgraph`, `community` |
| `--label` | off | LLM-label communities |
| `--embed` | off | Generate node embeddings |
| `--svg`, `--graphml`, `--wiki` | off | Additional exports |
| `--mcp GRAPH_JSON` | — | Start the MCP server instead of running the pipeline |
| `--granularity LEVEL` | `function` | `fine`, `function`, or `file` |
| `--detect-mode MODE` | `exclude` | Generated/vendored/minified files: `exclude`, `collapse`, `off` |
| `--threads, -j N` | CPU count | Parallel extraction threads |
| `--edge-density DENSITY` | `normal` | `sparse`, `normal`, `dense`, `maximum` |
| `--resolution FLOAT` | auto: `1.0` / `0.8` / `0.5` / `0.4` | Leiden resolution (higher = more, smaller communities; lower = fewer, larger); auto by graph size (< 1k, < 10k, < 100k, ≥ 100k nodes). No value splits a densely-connected subgraph: the size cap does |
| `--min-comm-size N` | auto: `3` / `5` / `10` / `15` | Merge communities smaller than this |
| `--max-leiden-iterations N` | auto: `50` / `30` / `20` / `12` | Leiden iteration cap |
| `--max-community-fraction FRAC` | `0.05` (config file) | Post-Leiden community-size cap as a fraction of all nodes (`clustering.max_community_fraction`) |
| `--no-community-cap` | cap on | Keep raw Leiden communities (disable the size cap) |
| `--community-count-target N` | `N/1000` from 100k nodes, none below | Merge the smallest communities until this many remain, never above the cap (`clustering.count_target`) |
| `--no-community-merge` | merge on | Skip the merge-to-target half of the community-shape post-pass (`clustering.merge_to_target: false`) |
| `--no-seeded-recluster` | seeding on | From 100k nodes, re-cluster Step 5 from singletons instead of the Step 4 partition (`clustering.seeded_recluster: false`) |
| `--cluster-algorithm ALGO` | `leiden` | `leiden`, `bunch`, `agglomerative`, or `auto` |
| `--linkage LINKAGE` | `single` | Agglomerative linkage: `single`, `average`, `complete` |
| `--distance DISTANCE` | `cosine` | Agglomerative distance: `euclidean`, `manhattan`, `cosine` |
| `--bunch-levels N\|auto` | `1` | Bunch: build up to `N` levels of clusters of clusters (level `k+1` is a Bunch search on the graph of the clusters of level `k`); `auto` goes on until a level has at most `--bunch-target-clusters` clusters or no longer coarsens. Config key `clustering.bunch.levels` |
| `--bunch-target-clusters K` | `8` | Bunch: the stop rule of `--bunch-levels auto`. Config key `clustering.bunch.target_clusters` |
| `--cluster-level L` | `1` | Bunch: the level whose clusters become the communities; beyond the last kept level, the last one is used and the log says so. Config key `clustering.bunch.level` |
| `--ignore GLOB` | — | Extra ignore pattern (repeatable) |
| `--no-command-extractors` | command extractors on | Disable external `mode: command` extractors declared in `graphos.yaml` |
| `--allow-lsp-fallback` | off | Exit 0 instead of 3 when every code file fell back from LSP (see [Exit codes](#exit-codes)) |
| `--verbose, -v`, `--debug` | off | DEBUG / TRACE logging |

Without the flags, the Leiden parameters are tuned by graph size
(gamma / minimum community size / maximum iterations):

| Nodes | gamma | min size | max iterations |
|-------|-------|----------|----------------|
| < 1k | 1.0 | 3 | 50 |
| 1k–10k | 0.8 | 5 | 30 |
| 10k–100k | 0.5 | 10 | 20 |
| ≥ 100k | 0.4 | 15 | 12 |

### Exit codes

| Code | Meaning |
|------|---------|
| 0 | The build succeeded |
| 1 | An error, or a pre-flight check failed (`--fail-on-low-memory`, a corrupt `graph.json`, an invalid config) |
| 2 | The heap budget was exhausted |
| 3 | Every code file fell back from LSP; the outputs are written. `--allow-lsp-fallback` exits 0 instead |

A file in `mode: lsp` falls back to the extraction it would get with no server
configured (tree-sitter when a grammar exists for its extension, otherwise a
stub node) when its server is not found, does not answer `initialize`,
advertises no `documentSymbol`, or dies with no restart left. Each such file
carries an `lsp` extraction error, and one line at the end of the LSP pass
counts the files by reason, for example
`[lsp] 3 files fell back from LSP to tree-sitter or stub (no documentSymbol: 3)`.
The line is an INFO when other code files were extracted (for example `.py`
files by tree-sitter next to `.ts` files in LSP mode), and a WARN followed by
exit code 3 when no code file was. Data files read as one node (`.json`,
`.yaml`, …) are not counted as code files. Exit code 3 applies to the one-shot
pipeline, not to `--watch` updates.

Each flag overrides only its own value. The effective gamma is logged at INFO
before clustering. Higher gamma gives more, smaller communities, and lower gamma
fewer, larger ones. Lowering gamma makes the biggest community larger, not
smaller. The lower auto-tuned gamma on larger graphs therefore makes their
biggest community larger, and the community-size cap splits it when it goes
above `--max-community-fraction`. Raising gamma can break up a loosely connected
giant community, but no value splits a densely-connected subgraph. Use the
community-size cap (`--max-community-fraction`) to break up an oversized
community.

Enum-valued options accept exactly the tokens listed above, in any letter
case; an unknown value is rejected with the list of accepted tokens. Numeric
options are range-checked when parsed: counts such as `--threads` and the
subgraph sizes must be at least 1, ports lie in 1..65535, `--resolution` must
be greater than 0, and `--budget`, `--max-nodes`, `--max-label-chars`,
`--context`, `--hops`, `--max-rows`, `--html-embed-threshold` and the `--depth`
of `neighbors`, `callers` and `callees` accept 0; `around --depth` lies in
1..10.

## Subcommands

### `query`

`graphos query QUESTION` — keyword/traversal search over node labels with a token
budget. Flags: `--dfs`, `--budget N` (default 2000), `--graph FILE`, `--json`,
`--label-width N`, `--edges MODE`, `--max-nodes N`, `--max-label-chars N`,
`--path GLOB`.

### `cypher`

`graphos cypher QUERY [--write]` — run an openCypher/GQL statement. Reads with
`MATCH`/`WHERE`/`RETURN`; mutations (`CREATE`/`MERGE`/`SET`/`REMOVE`/`DELETE`)
require `--write`. Flags: `--graph FILE`, `--budget N`, `--json`,
`--format FORMAT` (`text`, `json`, `csv` or `tsv`).

Output: `text` (default) is the historical human table (summary line,
two-space columns, JSON-quoted values, `--budget` output truncation);
`--format json` (or `--json`) prints one JSON document (`columns`, `rows`,
`truncated`, plus the mutation `summary`); `--format csv` prints RFC 4180 CSV
(header record, CRLF line breaks, fields with `,`/`"`/newlines quoted);
`--format tsv` prints a header line and one line per row of tab-joined plain
values (strings raw, null empty, other values compact JSON; `\`, tab, LF and
CR escaped as `\\`, `\t`, `\n`, `\r`), with no summary line. `--json` with a different
`--format` is rejected. In every format the result is the only stdout content:
errors, the truncation warning and `--write` persistence notes go to stderr,
and errors exit non-zero.

### `path`

`graphos path FROM TO` — shortest path between two nodes (exact resolution:
node id or identifier). Flags: `--graph FILE`, `--budget N`, `--json`,
`--label-width N`, `--edges MODE`.

### `explain`

`graphos explain NODE` — show a node and all its connections. Same options as
`path`.

### `symbols`

`graphos symbols NAME` — look up an exact symbol by name. Flags: `--graph FILE`,
`--budget N`, `--json`, `--label-width N`, `--edges MODE`.

### `neighbors`

`graphos neighbors NODE` — expand the neighborhood around a node id or display
name. Flags: `--depth N`, `--graph FILE`, `--budget N`, `--json`,
`--label-width N`, `--edges MODE`.

A display name resolves by exact node id, then exact label, then
case-insensitive label. A C/C++ function or variable whose other nodes of the
same name are declarations linked to it (an `implements` edge from it to each
prototype or `extern` declaration) resolves to that definition, so
`graphos callers window_find_by_id` names the function of `window.c`, not its
prototype in `tmux.h`; any other name with several nodes is ambiguous.

### `around`

`graphos around NODE` — a node's structural neighbourhood in one document: the
node, its in-edges and out-edges with the node at the far end of each, its
community (id, label, composition, size) and the community's bridges
(articulation points of the subgraph induced by its members). NODE resolves like
`neighbors`; an unknown or ambiguous node exits non-zero with the reason on
stderr. `--depth N` (1-10, default 1) follows edges N hops backwards for the
in-edges and forwards for the out-edges; each edge carries its `distance`.
`--max-nodes N` caps each list (default 500; `truncated` says when a list was
cut), `--edges semantic` (the default) drops noise `contains` edges and does not
traverse them. Also `--graph FILE`, `--budget N`, `--json`, `--label-width N`
and the explorer filters below, which keep only the edges whose far node
matches. With `--json` the document has `node`, `in_edges`, `out_edges`,
`community` (`null` when the node has none; its `composition` is `null` on a
graph without compositions), `bridges`, `bridges_skipped`, `depth`, `truncated`.
The same document is served at `GET /api/around?node=NODE&depth=N` by
`graphos serve`.

### `cluster`

`graphos cluster ID` — one community in detail: label, composition, members
grouped by kind (kind-less members under `unknown`), bridges, and the
`references` edges between a code member and a doc-like member
(`cross_type_edges`). An unknown community exits non-zero. `--max-nodes N`
caps each list (default 500; `omitted` counts what was cut). At most 200 000
members and adjacency entries are examined per call (`omitted.unscanned_members`,
`omitted.edge_scan_truncated`). The explorer filters narrow the members, and
the cross-type edges and bridges are taken over the kept members only;
`--mixed-only` is accepted and ignored. Served at
`GET /api/cluster?id=ID`.

### Explorer filters

`query`, `symbols`, `neighbors`, `around` and `cluster` accept post-filters that
narrow the returned nodes without changing the search: `--filetype TYPE`
(`code`, `doc`, `paper`, `image`, `video`, `audio` or `office`), `--kind KIND` (exact node kind),
`--mixed-only` (drop nodes whose community has `mixed_ratio` 0; ignored with a
warning on a graph without compositions), `--code-only` (`--filetype code`) and
`--doc-only` (`--filetype doc`). Edges touching a dropped node are dropped too.
`path` and `explain` accept the flags and ignore them. Contradictory flags
(`--code-only --filetype paper`) exit 2.

### `callers`

`graphos callers NODE` — list the nodes that call NODE, following `calls` edges
in the incoming direction. The node is resolved like `neighbors`; an ambiguous
name lists the candidates (id, kind, source file) and exits non-zero. Each row
gives the distance from NODE, the label, kind, source file and line range, and
the confidence of the edge that reached it. Edges of any other relation are
ignored. Flags: `--depth N` (hops to follow, default 1), `--graph FILE`,
`--budget N`, `--json`, `--label-width N`, `--edges MODE` (`semantic`, the
default, ignores edges under confidence 0.7; `all` keeps them), `--max-nodes N`, `--path GLOB`
(keep rows whose source file matches).

A graph that holds no `calls` edge cannot answer the question: the command says
so and exits non-zero; with `--json` it prints
`{"error":"no_call_edges",...}`. A node nobody calls in a graph that has call
edges is an empty, successful result. Graphs built at `function` granularity
hold the calls made inside function bodies, and a call to an imported name ends
on the imported definition when the corpus declares exactly one.

### `callees`

`graphos callees NODE` — list the nodes NODE calls, following `calls` edges in
the outgoing direction. Same flags, output and outcomes as `callers`.

### `source`

`graphos source NODE` — print the source lines of a node from disk, numbered,
under a header `<id>  <file>:<start>-<end>`. The node is resolved like
`neighbors` (id, then exact label, then case-insensitive label); an ambiguous
name lists the candidates and exits non-zero. Flags: `--root DIR` (the
directory the graph was built from; source paths are relative to it, default
`.`), `--context N` (lines before and after, clipped to the file), `--graph FILE`,
`--json` (one object with `id`, `label`, `kind`, `source_file`, `line_start`,
`line_end`, `text`, `stale`, or `error` and `message`).

The command exits non-zero, naming the cause, when the node has no line range,
the file is missing under `--root`, or the file is shorter than the node. When
the node carries a `body_hash` that no longer matches the lines, they are still
printed, with a warning that the file changed since the graph was built. Rebuild
the graph after editing the sources.

### `push`

`graphos push` — push an existing `graph.json` to Neo4j without re-extracting.
Flags: `--graph FILE`, `--uri URI`, credentials, `--mode MODE` (`full`,
`subgraph`, `community`; default `subgraph`), `--subgraph-size N`.

### `push-memgraph`

`graphos push-memgraph` — push an existing `graph.json` to Memgraph over Bolt.
Same shape as `push`.

### `merge`

`graphos merge A B -o DIR` — merge two `graph.json` files and re-cluster. Flags:
`--edge-density`, `--resolution`, `--min-comm-size`, `--max-leiden-iterations`,
`--directed`.

### `ingest`

`graphos ingest FILE` — ingest a single file or URL into the knowledge graph,
optionally with embeddings. Flags: `--embed`, `--no-embed`, `--output, -o DIR`.

### `subgraph`

`graphos subgraph [PATTERN...]` — extract a sub-graph from an existing graph.

Seed mode: seeds are the nodes whose `source_file` matches a pattern given as
arguments or `--path PATTERN` (repeatable), listed in `--seeds FILE` (one per
line, `#` comments ignored; `--seeds -` reads the same list from stdin, which
is read only then). Patterns
are case-insensitive globs: `*` stays within a path segment, `**` crosses
segments, a relative pattern matches at any depth (graphs often store absolute
paths), a leading `/` anchors it, and a plain directory selects everything
under it. The seeds grow by `--hops N` (default 1) undirected hops over every
edge; the output keeps those nodes and their induced edges.

Subsystem mode: `--config CONFIG` (named subsystems of path patterns), with
`--boundary-hops N` over imports edges and `--no-derive`.

Output: a contract-shaped `graph.json` at `--out, -o FILE` (default
`graphos-out/subgraph.json`, loadable with `--graph` by every command);
`--graphml` adds the same sub-graph as GraphML next to it; `--canvas FILE`
adds an Obsidian canvas (one node per file, colored by category). The last
stdout line is the summary: nodes, edges, output path and the percentage of
source nodes retained. The run is refused when two outputs (`-o`, the
`--graphml` file, `--canvas`) resolve to the same path.

```bash
graphos subgraph --path "src/domain/design/*" --hops 1 -o plan-sub.json --canvas plan.canvas
echo "src/domain/design/plan-runner.ts" | graphos subgraph --seeds - --hops 1
```

### `diff`

`graphos diff OLD NEW` — compare two graph.json files: added, removed and
changed symbols (same id, different label, kind, signature or line span),
plus added/removed edges, rolled up per source file. Flags: `--scope PATTERN`
(repeatable, same glob syntax as `subgraph --path`; an edge is kept when
either endpoint is in scope), `--json` (one document: `summary`, `files`,
`edges`), `--canvas FILE` (the changed files, colored green added / red
removed / yellow changed), `--max-rows N` (markdown rows per file before an
"and N more" line; 0 = no cap; default 50). The default output is a markdown
report. Unreadable or non-contract inputs exit 1 with the error on stderr and
nothing on stdout. Both graphs are held in memory (two 25k-node / 48 MB graphs
peak at about 250 MB residency).

```bash
graphos diff main-out/graph.json branch-out/graph.json --scope "src/domain/**" --json
```

### `migrate-graph`

`graphos migrate-graph GRAPH` — upgrade a legacy `graph.json` to the JGF
envelope (in place unless `--output`).

### `speccheck`

`graphos speccheck --specs openspec` — verify spec artifacts: dependency cycles,
contradiction candidates, coverage, stale ADRs. Flags: `--json`, `--gate`.

### `intentcheck`

`graphos intentcheck --specs specs.json --graph graph.json` — verify intent
specs against a graph. A violated spec exits non-zero.

### `impact`

`graphos impact --before before.json --after after.json [--gate]` — analyze
change-impact obligations and per-node discharge status.

### `view`

`graphos view changes|artifacts|diff|dashboard` — read-only views of an
OpenSpec workspace (`openspec/changes/` and `openspec/specs/`), read from disk
on every call. Every subcommand takes `--root ROOT` (default
`openspec/changes`); a missing root or change exits 1.

- `graphos view changes [--status S]... [--archived] [--json]` — one row per
  change: name, status (`in-progress`, `complete`, `archived`, `no-tasks`),
  completed/total tasks and `lastModified`, most recent first (ties by name).
  `--status` is repeatable; `--archived` (or `--status archived`) adds the
  changes under `archive/`, on top of any `--status` filter. A change with no
  file sorts last. `--json` prints the `changes` array of
  `openspec list --json`.
- `graphos view artifacts CHANGE [--depth DEPTH]` — the
  proposal, specs, design and tasks of one change, each `done`, `pending` or
  `not-applicable`. `CHANGE` is a path when it contains a `/` (`./docs`),
  otherwise a change name looked up under `ROOT`, then `ROOT/archive/` (with
  or without its `YYYY-MM-DD-` prefix). `summary`
  prints status and title, `full` (default) the whole files, `sections` the
  content grouped by `##` section.
- `graphos view diff DELTA MAIN` or `graphos view diff --change CHANGE
  [--specs-root openspec/specs]` — added, modified (line diff) and removed
  requirements with their ids (`R3`: position in the main spec), then a
  `Validation` section: `!` lines are mismatches `openspec archive` would
  refuse, `~` lines are no-ops it accepts (already synced: the block is
  identical once its ends are trimmed). `--strict` exits 1
  on a `!` line.
- `graphos view dashboard [--stale-days N]` — counts by status, delta specs,
  tasks and artifact completeness, a per-change table (tasks, artifacts,
  `lastModified`) and the risks (default staleness: 30 days).

#### OpenSpec conventions read by `view`

These conventions let `view` report a change's state without a separate
state file; follow them when writing a change.

- **Tasks.** Progress is the count of `- [x]` (or `- [X]`) over all `- [ ]` /
  `- [x]` checkboxes in `tasks.md`; nothing else counts. No checkbox means
  `no-tasks`, all checked means `complete`. Archiving (moving the change
  under `archive/`, `openspec archive`) is the only way to reach `archived`.
- **Capability linking.** List each capability under a heading containing
  `Capabilities` in `proposal.md` (sub-headings such as `### New
  Capabilities` included), as the first backticked name of a list item
  (``- `cap-name`: ...``) or a table row (``| 1 | `cap-name` | ... |``).
  Each named capability expects `specs/<cap-name>/spec.md`; until it exists
  the spec is `pending`.
- **Artifact status.** A non-blank file is `done`. `proposal.md` and
  `tasks.md` are required; `design.md` is optional (`not-applicable` when
  absent).
- **Delta specs.** Put requirements under `## ADDED Requirements`,
  `## MODIFIED Requirements`, `## REMOVED Requirements` or
  `## RENAMED Requirements` (`- FROM: ...` / `- TO: ...` pairs), each as
  `### Requirement: <name>` with at least one `#### Scenario:` (REMOVED
  excepted). REMOVED also takes bullets (``- `### Requirement: X` ``, with
  `-`, `*` or `+`). Names match the main spec exactly (trimmed); one that
  differs only in case or spacing is reported as a near-miss. A MODIFIED
  requirement repeats the whole requirement under the main spec's name,
  every scenario included: dropping one is reported. Operations apply in the
  order RENAMED, REMOVED, MODIFIED, ADDED, as in OpenSpec 1.13.0. A delta
  without these sections is diffed as a full replacement and every main
  requirement it lacks is reported as dropped.
- **Risks.** The dashboard flags a change that has tasks but no proposal,
  design or spec; artifacts but no task; a pending artifact; no file
  modified for `--stale-days` days; or under 10% of its tasks done while in
  progress.

### `clustereval`

`graphos clustereval landscape` — run seeded Bunch searches and report basins,
edge similarity, a random baseline, and the Leiden point. Flags: `--graph`,
`--runs N`, `--random-graph SPEC`, `--json`.

### `lservers`

`graphos lservers` — list language servers detected on `PATH`. This is only
needed for `mode: lsp`; tree-sitter, runtime-grammar, and `mode: command`
extractors work without a language server. Each server is started once in the
current directory (30 s to answer `initialize`) and its row gives the
extensions it serves and one status: `usable (documentSymbol, …)` with the
capabilities it advertises, `unusable (no documentSymbol)` when it advertises
no `documentSymbolProvider` (an LSP build refuses its sessions and its files
fall back), or `not started: <reason>`. The server's `serverInfo` name and
version follow in brackets when it sends them. See
[TypeScript in LSP mode](../workflows/20-typescript-lsp.md).

### `serve`

`graphos serve` — serve the HTML viewer and JSON query API. Flags: `--dir DIR`,
`--frontend-dir DIR` (the `graphos-studio` bundle holding the Studio output and
the viewer assets; auto-detected from `graphos-studio/public` or
`../graphos-studio/public` when omitted), `--graph FILE`, `--port N`,
`--api-only`, `--no-api`.

How the served viewer is navigated (deep links, Back and Forward, breadcrumb,
keyboard, paths) is described in [HTML viewer navigation](html-viewer.md).

Besides the query family (`/api/query`, `/api/path`, `/api/explain`, `/api/symbols`,
`/api/neighbors`, `POST /api/cypher/mutate`), the API serves bounded slices for large
graphs and query groups. Every slice response is hard-capped and carries `graph_hash`,
totals and explicit `truncated` flags:

| Route | Returns |
|-------|---------|
| `GET /api/slice/overview` | community aggregates + node/edge/community totals; no node or edge objects |
| `GET /api/payload` | the whole interned viewer payload (the JSON an embedded `graph.html` inlines), not cached; a remote-mode `graph.html` boots the static viewer from it. One payload is built at a time (a request meanwhile gets 503 with `Retry-After`); a `Sec-Fetch-Site: cross-site` request or a refused `Origin` gets 403 (unless `GRAPHOS_SERVE_ALLOWED_ORIGINS=*`; an origin listed there by name is still cross-site and refused on this route only, so the payload goes to same-site pages such as graphos serve's own viewer; older browsers that send no `Sec-Fetch-Site` are not caught by this check, and the one-build slot bounds what they can cost); above 256 MiB of estimated payload (a tally of the ids, labels, paths and sources it would carry) it answers 413 with `estimated_bytes`, `cap_bytes` and a hint: open such a graph in graphos-studio. All three are decided before anything is built |
| `GET /api/slice/community?id=C&size=N&cursor=K` | one page of community `C`, hubs first (default 500, cap 2,000), internal edges, bridge counts per target community, `next_cursor` |
| `GET /api/slice/neighborhood?id=NODE&depth=D&limit=N` | BFS around `NODE` (depth default 1, cap 3; nodes default 200, cap 2,000), per-direction truncation flags; 404 names an unknown id |
| `GET /api/groups/evaluate?q=QUERY&scope=GLOB&size=N&cursor=K` | members of a query over the whole graph (default 1,000, cap 5,000), total and per-community counts |
| `POST /api/groups/resolve` | JSON body (`Content-Type: application/json`, at most 1 MiB) `{"groups":[{"name","query","color"}...],"node_ids":[...]}`: first-match-wins counts per group and the winning group of each submitted id; at most 16 groups and 5,000 ids, evaluation stops at a 500,000-match budget (`truncated.match_budget`) |
| `GET /api/groups`, `GET /api/groups/export` | the group set saved in `query-groups.json` beside `graph.json` (export as a download) |
| `PUT /api/groups` | save (import) a group set; token-gated like `/api/cypher/mutate` |

`graph_hash` covers every field a slice serves: node ids, labels, kinds, communities,
file types, source files, start lines and bridge flags, and edge endpoints, relations
and weights. A property-only mutation such as `SET n.label = …` therefore changes it.
Clients that key stored state by `graph_hash` (graphos-studio keys its groups, tuning and
edit log by it) lose that state after any such edit, as after a structural one
(jeremiepas/graphos-studio#34).
A cursor issued before the graph changed (e.g. by a mutation) is answered with 409.
Browser access follows one origin policy for reads, writes and the static files
(`graph.json` included). Allowed origins are loopback (`http(s)://localhost`, `127.0.0.1`,
`[::1]`, any port) and the comma-separated origins in `GRAPHOS_SERVE_ALLOWED_ORIGINS`
(for example `GRAPHOS_SERVE_ALLOWED_ORIGINS=https://studio.example,http://graphs.lan:8080`).
Listed origins are compared case-insensitively, trailing `/` ignored. An entry must be
`scheme://host[:port]` or `*`; others are ignored with a warning at startup. `null` is never
safe and is always ignored: it is the origin of every sandboxed iframe and `file://` page, on
any site, so listing it would let all of them read the graph.
Every response echoes an allowed `Origin` in `Access-Control-Allow-Origin` with
`Vary: Origin`; a request from any other origin gets its response without
`Access-Control-Allow-Origin`, so the browser does not let that page read it. No response
carries `Access-Control-Allow-Origin: *` by default. The `OPTIONS` preflight echoes an allowed
origin with `Access-Control-Allow-Methods: GET, POST, PUT, OPTIONS` and
`Access-Control-Allow-Headers: Content-Type, X-API-Key, X-Api-Token, Authorization`; any other
origin gets a 403 preflight. Without `GRAPHOS_API_KEY`, the `graphos-dev` token is refused on a
request from a non-allowed `Origin`; a configured token is accepted from any origin. Requests
without an `Origin` (curl, scripts, same-origin page loads) are served as before, minus the `*`.

Every request is also checked against its `Host` header, against DNS rebinding: the host must
be `localhost`, an IPv4 or bracketed IPv6 address, the `--host` bind name, or the host of an
origin listed in `GRAPHOS_SERVE_ALLOWED_ORIGINS`; any other host gets a 403 before any file or
API route runs. To serve under a hostname (LAN name, reverse proxy), list the origin browsers
use, e.g. `GRAPHOS_SERVE_ALLOWED_ORIGINS=http://graphs.lan:8080`.

`GRAPHOS_SERVE_ALLOWED_ORIGINS=*` (a `*` entry) is an explicit opt-in and is **unsafe**: read
responses then answer `Access-Control-Allow-Origin: *` and the `Host` check is off, so any web
page you visit can read the whole served graph (symbols, paths, signatures, saved groups). It
does not widen preflights (`OPTIONS`, on `/api/*` and static files) or writes. Use it only on a machine and network you trust, for
example to call the API from a `graph.html` opened from `file://`.
A community page that reaches the 20,000-edge cap ends at that member and its
`next_cursor` resumes there, so walking the cursors still yields every internal edge.

View files (see [19 — View files](../workflows/19-view-files.md)): the API also serves the
graph-description JSON files dropped in the `views/` sub-directory of `--dir`
(`graphos-out/views/` by default). Both routes are reads under the origin and `Host` policy
above, are served by default and with `--api-only`, and answer 404 with `--no-api`; any
method other than `GET`/`OPTIONS` gets 405. Graphos never writes into `views/`.

| Route | Returns |
|-------|---------|
| `GET /api/views` | `{"views":[{"id","title","source","bytes","valid","nodes","edges"}…],"truncated","limit":200}`, sorted by id; an invalid file is listed with `valid: false` and its `error` instead of counts; no `views/` directory gives an empty list |
| `GET /api/view?id=ID` | the view normalized to `{"id","title","nodes":[{"id","label",…}],"edges":[{"from","to","relation",…}]}` (a Cytoscape.js file is converted); 400 for a missing or invalid id, 404 for an unknown id, 413 over 8 MiB, 422 with a positioned message for a malformed file |

A view id is the file name without `.json`: 1 to 128 characters of `A-Z a-z 0-9 . _ -`, starting
with a letter or digit, without `..`. Only regular files directly inside `views/` are views:
symbolic links (whatever their target), sub-directories and other names are ignored by the
catalog and answered 404 by `/api/view`, so no request can read outside `views/`; a file is opened
without following links and checked on the opened descriptor, so swapping an entry for a link or
a FIFO is refused too. Node ids and edge endpoints must be JSON strings: numeric ids are refused
(422), not converted. A view file is
at most 8 MiB, nests arrays/objects at most 64 levels deep, and holds at most 20,000 nodes and
50,000 edges (ids up to 1,024 characters, labels up to 4,096). The catalog decodes a file again
only when its size, modification or status-change time, or inode changes. `graph.html` lists the views in its **View**
selector when served (graphos-studio `view-selector.js`); opened from `file://` it stays as before.

### `init`

`graphos init` — scaffold a documented `graphos.yaml`.

### `install-skill`

`graphos install-skill --target TARGET` — install user-level AI assistant
skills. Supported targets: `opencode`.

### `research`

`graphos research` — multi-query knowledge research with subgraph extraction.
Runs the scored query for each `TERM` (as `graphos query TERM --json` would),
takes the union of the matched nodes and the edges between them, and renders the
result as a self-contained HTML view and/or one `ResearchView` JSON document
(`terms`, `nodes`, `edges`, `communities`, `metadata`).

- `--subgraph TERM` (repeatable): add the term's matches, then grow the union by
  one hop.
- `--terms-file PATH`: newline-delimited terms appended to the positional ones.
- `--label TEXT`: HTML title and filename suffix (default: a timestamp).
- `--output PATH`: HTML path (default `<output-dir>/research-<label>.html`).
- `--json`: print the JSON document on stdout; alone it writes no HTML file, with
  `--html` it writes both.
- The common query options apply: `--graph`, `--budget`, `--label-width`,
  `--edges semantic|all`, `--strict-graph`, `--max-nodes`, `--max-label-chars`,
  `--path`.

`graphos serve` exposes the same document at
`GET /api/research?terms=a,b&subgraph=c&edges=semantic|all&budget=N`.
