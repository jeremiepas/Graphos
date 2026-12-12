## Why

One Bunch search gives clusters of about three files, whatever the size of the corpus. That is what
maximising MQ does: the measure rewards many small, tight modules and has no parameter to ask for
fewer. A partition that fine is not what a person, or an agent that plans work, needs: they want the
five to fifteen parts of a system, each made of the small clusters Bunch found.

Measured on 2026-12-01 with graphos 0.3.1.0 on three Python corpora (file granularity, imports
given by a command extractor), the first search and then two more searches run by a script outside
Graphos (`reference/bunch_levels.py`), each on the graph whose nodes are the clusters of the level
below:

| Corpus | Files | Level 1: clusters, mean size, largest, MQ | Level 2 | Level 3 |
|---|---|---|---|---|
| LangGraph engine (commit `3e3dbd4`) | 128 | 45, 2.8 files, 7, 10.5771 | 14, 9.1, 15, 3.8218 | 5, 25.6, 61, 1.3610 |
| LangGraph Postgres, SDK and CLI | 79 | 25, 3.2, 7, 9.5521 | 10, 7.9, 17, 4.4714 | 5, 15.8, 23, 3.0299 |
| langchain-core 1.8.6 (commit `b76f7c3`) | 188 | 65, 2.9, 6, 17.5682 | 22, 8.5, 16, 4.7267 | 7, 26.9, 42, 1.4951 |

Level 2 was the one that could be used: 32 work packages were cut from its 46 clusters. Getting
there took a script that, for every level, writes a synthetic corpus with one file per cluster,
declares the cluster-to-cluster weights through a second command extractor, and runs the whole
Graphos pipeline again. The real file names are lost in those runs, the levels are not in
`graph.json`, and nothing checks that a level only groups clusters of the level below.

The original Bunch tool builds this hierarchy itself: the clusters of one level are the nodes of the
next. Graphos has every piece for it. `mdgFromPairs` already sums the weights of repeated pairs, so
the cluster graph is one call away, and the search already runs on a weighted module dependency
graph.

## What Changes

- **Levels.** With `--bunch-levels N` (or `clustering.bunch.levels`), Bunch runs up to `N` levels.
  Level 1 is today's partition, unchanged. Level `k+1` is a Bunch search on the graph whose nodes are
  the clusters of level `k` and whose weights are the summed weights of the file pairs that cross two
  clusters. `--bunch-levels auto` goes on until a level has at most `--bunch-target-clusters K`
  clusters (default 8) or no longer coarsens.
- **Nesting, by construction.** A cluster of one level is wholly inside one cluster of the next. A
  level that does not have fewer clusters than the one below is dropped and ends the hierarchy.
- **Which level the communities are.** `--cluster-level L` (default 1) says which level the symbols
  receive as their community. The default keeps every output of today byte for byte.
- **Outputs.** `graph.json` gains an optional top-level section `community_hierarchy` (per level:
  the number of clusters, the quality measures, and for every cluster its parent at the next level).
  `GRAPH_REPORT.md` gains one line per level.
- **Determinism.** The same graph, configuration and seed give the same hierarchy, with clusters
  numbered by their smallest member file at every level.
- **Default: one level.** Nothing changes unless a level count is asked for.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `bunch-clustering`: new requirements for the hierarchy (levels, the cluster graph, nesting, the
  stop rules, the level given to the communities, determinism, the report).
- `graph-json-contract`: one new optional top-level section, `community_hierarchy`.

## Impact

- Code: `src/Graphos/Domain/Community/Bunch.hs` (the cluster graph and the level loop, pure),
  `src/Graphos/UseCase/Cluster.hs` (which level becomes the community map),
  `src/Graphos/Domain/Config/Clustering.hs` and `src/Graphos/CLI/Parser.hs` (three options),
  `src/Graphos/UseCase/Report.hs`, the JSON export and loader.
- Time: not measured inside Graphos yet. Each level is a search on a graph about three times
  smaller than the one below (45, 14 and 5 nodes on the first corpus), so the higher levels are
  expected to cost little next to level 1; task 5.2 measures it.
- No change for Leiden or the agglomerative algorithm, and no change at all with the default
  options.
- The stopgap scripts in `reference/` are not shipped; they are the behaviour to compare with.
