# select-context-timing

Latency of context selection (`select_context` before formatting) for the
openspec change `context-selection-performance` (issue #13).

## What it measures

For each graph, one query per complexity class is classified and selected
with the recency boost on and the MCP default node cap (5000), in three arms:

- **before (reference)** — the pre-change implementation, kept verbatim as the
  test-only module `tests/Graphos/UseCase/SelectContextReference.hs`;
- **after, per call** — the graph-taking entry point
  (`selectContextBoundedAt`), which prepares a selection context per call;
- **after, prepared** — a `SelectionContext` prepared once per graph state,
  as the MCP server runs it (`selectContextClassified`).

The `same` column checks that the three arms return identical results. The
`prepare` line is the cost a fresh context pays once: its lazily built
structures, measured as the first call of every query.

Graphs: synthetic, fixed seed (splitmix64), 10k / 50k / 100k nodes, three
links per node (80% inside a planted community of 100 nodes, 20% by
preferential attachment), 1% of the nodes dated; rare words planted on 1, 8
and 6 + 6 nodes give the focused, module-level and cross-module queries.
Each size also times a brute-force embedding ranking (768-dimension cosine
against every node, top 10) for the `semantic-node-search` HNSW decision.
It then times the `search_semantic` ranking itself
(`Graphos.UseCase.SemanticSearch.semanticSearch`, semantic-node-search) in
hybrid and text mode, with a 768-dimension vector on every node and the
query vector given: the embedding request is outside the timed region.

Graph loading, analysis and output formatting are outside the timed region.
Each run forces the result; two warm-up runs precede the timed runs, and a GC
runs before each timed run.

## Run it

```bash
devenv shell -- cabal bench select-context-timing
devenv shell -- cabal bench select-context-timing --benchmark-options="--sizes 10000 --runs 21"
devenv shell -- cabal bench select-context-timing --benchmark-options="--graph graphos-out/graph.json"
```

Options: `--sizes N…`, `--runs K` (default 11), `--graph FILE`,
`--no-reference` (skip the slow pre-change arm), `--no-embedding` (skip both
embedding timings).

Not built by `cabal build all` or `cabal test`.
