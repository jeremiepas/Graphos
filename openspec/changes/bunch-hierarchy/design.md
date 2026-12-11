## Context

`Graphos.Domain.Community.Bunch` folds a graph to a file-level module dependency graph (`FileMDG`:
files, undirected weighted pairs, adjacency), searches partitions of it by hill climbing from a
population of seeds, and keeps the partition of highest MQ. Above `--bunch-max-files-per-run` the
graph is split by directory sub-tree, searched per part and refined as a whole
(`bunchClusterPartitioned`). `UseCase.Cluster` pushes the file clusters back to the symbols.

Two facts make a hierarchy cheap:

- `mdgFromPairs :: [ShortText] -> [((Int, Int), Double)] -> FileMDG` normalises pairs, drops
  self-pairs and **sums the weights of repeated pairs**. Mapping every edge of the file graph to the
  pair of clusters of its ends and giving the result to `mdgFromPairs` is the cluster graph.
- The search reads the weights of the `FileMDG` it is given (`mdgEdgeW`, `mdgAdjW`). It does not
  care whether the nodes are files or clusters.

What exists outside Graphos is in `reference/`: `bunch_levels.py` runs the pipeline once per level
on a synthetic corpus, with `quotient_extractor.py` as a command extractor that declares the
weights. It is the behaviour to compare with on the three corpora of the proposal, not code to
ship.

## Goals / Non-Goals

**Goals:**

- A hierarchy of nested partitions from one build, with the real files at every level.
- Level 1 exactly as today; nothing changes with the default options.
- The levels readable from `graph.json` without running Graphos again.
- The same determinism as the single search.

**Non-Goals:**

- A new quality measure, or a resolution parameter for MQ.
- A hierarchy for Leiden or for the agglomerative algorithm. Leiden has its own aggregation phase
  and `community-shape-control` works on its community count; the dendrogram of the agglomerative
  algorithm already is a hierarchy.
- Showing the levels in the HTML viewer or in Graphos Studio. The section of `graph.json` is what
  they would read, in a later change.
- Labels for the clusters of the higher levels.
- Choosing "the right level" automatically. `auto` stops on a count, it does not judge.

## Decisions

### D1. The next level is the same search on the cluster graph

Level `k+1` = `bunchCluster` on `mdgFromPairs clusterNames crossingPairs`. The cluster graph is
built from the **file** graph and the level-`k` assignment each time, not from the cluster graph of
the level below, so a weight is always "the summed weight of the file pairs that cross", whatever
the level.

*Rejected: asking the single search for fewer clusters.* MQ has no such parameter; a penalty term
would be a different objective and would lose the comparison with the published results the
`modularization-quality` capability is checked against.

*Rejected: cutting the agglomerative dendrogram at K.* It exists (`clustering-evaluation-and-selection`)
and gives K clusters, but from another objective: on a dependency graph single linkage chains files
together. The point here is to keep Bunch's small clusters as the building blocks.

*Rejected: keeping it in scripts.* Two extra pipeline runs per level, file names replaced by
`c12.py`, no nesting check, nothing in `graph.json`.

### D2. Cluster graphs are always weighted

With unit weights on the cluster graph, two clusters joined by one import and two joined by thirty
would look the same, and the second level would be noise. `--bunch-weighted` keeps its meaning for
level 1 only (how file pairs are weighted); from level 2 the weights are the sums.

### D3. An isolated cluster stays alone

A node with no edge does not change MQ wherever it is put, so a search may leave it anywhere. The
level loop removes the isolated nodes of a cluster graph before the search and gives each a cluster
of its own afterwards. A file that nothing imports does not end up in an arbitrary part of the
system.

To check during the work: what level 1 does today with a file that has no edge. If it places them
arbitrarily, that is the existing behaviour and this change does not touch it.

### D4. A level must coarsen, or the loop ends

A search can return the partition where every node is alone. Keeping such a level would give two
identical levels. The rule "strictly fewer clusters, else stop" also guarantees termination: the
count is a positive integer that decreases.

### D5. `auto` stops on a cluster count

`--bunch-target-clusters` (default 8) is where the three measured corpora had a readable top level
(5, 5 and 7 clusters at level 3). It is a stop rule, not a promise: the last level can have fewer
clusters than the target, never a forced number.

*Rejected: stopping when MQ of the level drops below a threshold.* MQ values of different levels are
on different graphs and are not comparable.

### D6. The communities stay level 1 unless asked

`--cluster-level` defaults to 1, so every consumer of `communities` sees what it sees today. The
hierarchy rides beside it in `community_hierarchy`, as `parents` maps from one level to the next:
small (one integer per cluster), and enough to get the cluster of any file at any level from its
community id.

*Rejected: a `community_levels` list on every node.* It repeats the same integers on every symbol
of a file and grows `graph.json` with the node count.

### D7. One pure function, tested by properties

`bunchHierarchy :: BunchConfig -> HierarchyConfig -> FileMDG -> VU.Vector Int -> [BunchLevel]` in
`Domain.Community.Bunch` (or a sibling module if the file grows past what is comfortable), with no
IO. QuickCheck properties on random graphs: nesting, strictly decreasing counts, level 1 untouched,
determinism under node permutation, isolated nodes alone, weights of the cluster graph equal to the
counted crossing pairs.

*Not in this change: a Lean model.* The hierarchy composes a search that is already specified with
a graph construction; its properties are finite and checked by the generators. If the project wants
the nesting and termination arguments in Lean as for `community-shape-control`, that is a follow-up
with the `lean-proof-methodology` rules.

## Risks / Trade-offs

- **The partitioned search at level 1.** Level 1 may come from sub-tree searches plus refinement.
  The hierarchy starts from whatever level 1 is; cluster graphs are small (hundreds of nodes for
  thousands of files) and are searched whole. → A cluster graph above `--bunch-max-files-per-run`
  nodes uses the same partitioned search; noted, expected only on very large corpora.
- **Level counts depend on the seed.** Another seed can give 14 or 16 clusters at level 2. → Same
  property as level 1; `clustereval landscape` is the tool to look at it, and extending it to levels
  is left out.
- **A new section in `graph.json`.** Readers that enumerate top-level keys strictly would refuse
  it. → The scenario "An older reader and a newer graph" tests the Graphos reader. Graphos Studio
  and any other reader of `graph.json` have to be checked before the section is written by default
  (it is not: it appears only when levels are asked for).
- **Depends on dependencies existing.** On a corpus with no resolved import the cluster graph has
  no edge and the hierarchy has one level. → That is the stop rule working; `python-import-resolution`
  is the change that gives Python its edges.

## Migration Plan

None: the options are off by default and the new section is absent unless a hierarchy is built.
Rollback is reverting the change; a `graph.json` that has the section still loads.

## Open Questions

- Should `--bunch-levels auto` become the default once the levels are shown somewhere (the viewer,
  the report)? Not decided here.
- Should the report name, for each cluster of the top level, the directories its files come from?
  It would make the top level readable without labels; left for the change that shows the levels.
