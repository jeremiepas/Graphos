# bunch-clustering Specification

## Purpose
Modularize a codebase the Bunch way: build the file-level module dependency graph and search partitions of it (hill climbing, optional simulated annealing) for the best modularization quality, on real repositories without size caps or external workarounds.

## Requirements

### Requirement: File-level module dependency graph

The system SHALL fold a graph of any granularity to a module dependency graph
whose nodes are the system's code files, and whose undirected
edges join two files when an edge whose relation is in the Bunch relation
allowlist links a node of one file to a node of the other. The allowlist SHALL
be `clustering.bunch.relations`, default `imports`, `calls`, `references`,
`extends`, `implements`. A code file is a `nodeSourceFile` with at least one
`CodeFile` node that is not an import-target placeholder (kind `External`, or
kind `Module` with no line span). Packages, builtins, paths outside the
corpus, and documentation, image or office files SHALL NOT be MDG nodes, and
edges into them add no pair. After the search, the nodes of such a file SHALL
join the module holding most of their neighbours over the allowlisted
relations and `documents`, ties to the lowest module id; a file with no such
neighbour SHALL form a module of its own. It SHALL NEVER admit `contains`, `documents`,
`depends_on`, `inferred` or any relation produced by edge inference. Self-pairs
SHALL be dropped. The weight of a file pair SHALL be 1, or the sum of the
folded edges' `edgeWeight` when `--bunch-weighted` is set. Files SHALL be
indexed in ascending path order before any random draw. (PRD §5.1)

#### Scenario: symbol edges fold to one file pair
- **WHEN** functions in `a.ts` call functions in `b.ts` three times and `b.ts` imports `a.ts`
- **THEN** the MDG has one edge `{a.ts, b.ts}` of weight 1, or weight 4 when weighted

#### Scenario: packages and out-of-corpus targets are not modules
- **WHEN** `a.ts` and `b.ts` import each other and both import the package `zod`, and `a.ts` imports `src/domain/x.ts`, which is not in the corpus
- **THEN** the MDG files are `a.ts` and `b.ts` with one pair, and the `zod` and `src/domain/x.ts` placeholder nodes join the module of their importers

#### Scenario: documentation is not a module
- **WHEN** `docs/a.md` documents `a1.ts` and `a2.ts`, and edge inference later adds `references` edges from code to `specs/x.md` headers
- **THEN** neither Markdown file is an MDG file; `docs/a.md` joins the module of `a1.ts`

#### Scenario: measured subtree baseline
- **WHEN** solario-core `14d86be28` `src/cli` (161 TS files) is clustered with Bunch
- **THEN** the MDG has 161 files, not the 351 counted when each package and each `src/domain` target was a file, and no file with a dependency edge inside `src/cli` is a module of its own

#### Scenario: contains-only graph
- **WHEN** the only edges are `contains` edges from files to their symbols
- **THEN** the MDG has the files as nodes and no edges

#### Scenario: node order does not matter
- **WHEN** the same graph is folded from two different node orders
- **THEN** the file indices and adjacency are identical

#### Scenario: inferred and documentation edges are ignored
- **WHEN** `a.ts` and `b.ts` are linked only by a `depends_on` edge from edge inference and `README.md` is linked to `a.ts` by a `documents` edge
- **THEN** the MDG has no edge `{a.ts, b.ts}` and no edge involving `README.md`

### Requirement: Hill-climbing search over partitions

With `--cluster-algorithm bunch` the system SHALL start from a random
partition (cluster count drawn uniformly from 1..n, each file assigned
uniformly) and SHALL repeatedly replace it by a candidate with strictly higher
MQ until no candidate improves it or `--bunch-max-iterations` (default 10,000)
is reached. Candidates SHALL be the neighbouring partitions (one file moved to
another cluster or to a new singleton) followed by the building-block
partitions (one new cluster of exactly two files joined by an MDG edge),
enumerated in canonical order: files ascending, target clusters ascending,
new singleton, then building blocks by ascending file pair. The threshold
`--bunch-threshold η` (0–100, default 0) SHALL require at least ⌈η · |C|⌉ of
the |C| candidates to be examined per iteration before the best examined
improvement is taken; η = 0 SHALL take the first improvement and η = 100
SHALL take the best of all candidates. (PRD §5.1)

#### Scenario: two cliques
- **WHEN** the MDG is two disjoint 5-cliques joined by one edge
- **THEN** for every seed in 0..31 the search converges to the two cliques with MQ = 2·(2·10 / (2·10 + 1))

#### Scenario: MQ never decreases without annealing
- **WHEN** the search runs with annealing disabled
- **THEN** the MQ of the current partition is non-decreasing across iterations

#### Scenario: threshold changes work, not result
- **WHEN** the two-clique fixture is searched with η ∈ {0, 50, 100} from the same seed
- **THEN** the three runs reach the same MQ, and each run reports its number of MQ evaluations and iterations

#### Scenario: building block opens a cluster
- **WHEN** the current partition has every file in one cluster and the MDG has two disjoint edges
- **THEN** a building-block candidate exists for each edge and at least one has higher MQ

### Requirement: Simulated annealing option

The system SHALL, when `--bunch-sa T0,alpha` is set (defaults `T0 = 100`,
`alpha = 0.99`), accept a non-improving candidate with probability
`exp(ΔMQ / T)` for `ΔMQ < 0`, SHALL set `T ← alpha · T` after every
probability draw, and SHALL count the accepted non-improving candidates. With
annealing disabled the count SHALL be 0.

#### Scenario: annealing off
- **WHEN** the search runs without `--bunch-sa`
- **THEN** zero non-improving candidates are accepted

#### Scenario: annealing on
- **WHEN** the two-clique fixture is searched with `--bunch-sa 100,0.99`
- **THEN** the search terminates and reports the number of accepted non-improving candidates

### Requirement: Population and determinism

The system SHALL run `--bunch-population p` (default 8) independent searches
from seeds `s, s+1, …, s+p−1` where `s` is `--seed` (default 0), SHALL keep
the partition with the highest MQ (lowest seed on ties), and SHALL relabel its
clusters 0..k−1 by ascending smallest member file. For a fixed graph,
configuration and seed the resulting `CommunityMap` SHALL be identical across
runs and across node orderings of the input graph.

#### Scenario: reproducible
- **WHEN** the same graph is clustered twice with `--cluster-algorithm bunch --seed 7`
- **THEN** the two `CommunityMap`s are equal

#### Scenario: permutation invariant
- **WHEN** the same graph is supplied with its nodes in two different orders
- **THEN** every node receives the same community id in both runs

### Requirement: File cap and symbol push-back

The system SHALL run Bunch on any MDG up to `--bunch-max-files` (default
50,000) files. Up to `--bunch-max-files-per-run` (default 500) files it SHALL
run one search. Above that it SHALL run the partitioned search of the
*Partitioned search* requirement. Above `--bunch-max-files` it SHALL skip Bunch
and run Leiden, logging the file count and the ceiling. When Bunch runs, every
symbol node SHALL receive its file's cluster. The community-size cap post-pass
(`--max-community-fraction`) SHALL NOT apply to a Bunch partition, and neither
SHALL `mergeSmallCommunities`.

#### Scenario: cap exceeded
- **WHEN** a graph folds to 60,000 files and `--bunch-max-files` is 50,000
- **THEN** the partition equals the Leiden partition of the same build and the log names the skip with 60,000 and 50,000

#### Scenario: symbols follow their file
- **WHEN** Bunch places `a.ts` in cluster 3
- **THEN** every node whose `nodeSourceFile` is `a.ts` has community 3 in `graph.json`

#### Scenario: no size cap on small graphs
- **WHEN** Bunch clusters a 29-file MDG (nestjs-realworld-example-app, 65 import pairs) with the default `--max-community-fraction 0.05`
- **THEN** no module is split by the cap, the partition has fewer modules than files, and MQ is greater than 0 (it was 0, one file per module, before this change)

### Requirement: Partitioned search

When the MDG has more files than `--bunch-max-files-per-run`, the system SHALL
split the files into directory sub-trees of at most that many files and run the
Bunch search on each sub-tree's induced MDG:

- A group above the maximum is split by its next path component.
- Sibling groups smaller than one tenth of the maximum are pooled into one
  sub-tree.
- A group whose files share a single directory is cut into consecutive chunks
  in ascending path order.
- Sub-trees are processed in ascending order of their smallest file path, each
  with the configured seed, population, threshold and annealing.
- Module ids from successive sub-trees are offset so they never collide.

The merged partition SHALL then go through the *Global refinement* pass. The
report SHALL state the number of sub-tree runs and their sizes.

#### Scenario: large graph is clustered, not skipped
- **WHEN** a graph folds to 3,929 files with the default limits
- **THEN** Bunch runs on sub-trees of at most 500 files, no Leiden fallback is logged, and the report lists the sub-tree runs

#### Scenario: deterministic split
- **WHEN** the same MDG is clustered twice with the same seed, or with its nodes in a different order
- **THEN** the sub-trees, their order and the final `CommunityMap` are identical

### Requirement: Global refinement

After every Bunch search, the system SHALL run a refinement pass over the whole
MDG, whether the search was single or partitioned. The pass visits files in
ascending path order. For each file it considers moving the file to each module
holding one of its MDG neighbours, evaluates the MQ change with all MDG edges
(including edges between sub-trees), and applies the move with the largest gain
when that gain exceeds 1e-12. Passes SHALL repeat until a pass applies no move,
or until 50 passes. Every applied move SHALL strictly increase MQ, and the
result SHALL remain a partition of the MDG files. The report SHALL state the
number of moves and passes.

#### Scenario: cross-sub-tree singletons are absorbed
- **WHEN** a partitioned search leaves a file alone because all its imports point into other sub-trees
- **THEN** after refinement the file belongs to a module holding one of its import neighbours, if that raises MQ

#### Scenario: refinement never lowers MQ
- **WHEN** the refinement pass runs on any partition
- **THEN** the MQ after the pass is greater than or equal to the MQ before it

#### Scenario: single search is already refined
- **WHEN** an MDG small enough for one search is clustered
- **THEN** the refinement pass applies zero moves or only moves that raise MQ, and the partition remains deterministic for the seed

#### Scenario: measured large-repository baseline
- **WHEN** the pc26 build (3,929 files, 17,292 import pairs) is clustered with the default limits
- **THEN** at most 1 % of the modules are single files that have a dependency edge (a file with none cannot move under MQ), no Leiden fallback is logged, and the MQ in `GRAPH_REPORT.md` (scored over the Bunch MDG relations between code files) is at least 330 (the partitioned search without refinement gave 1,579 singletons)

### Requirement: Hierarchy of Bunch partitions

The system SHALL build, on request, a hierarchy of partitions of the module dependency graph
(PRD §5.1). `--bunch-levels N` with `N ≥ 1` (configuration key `clustering.bunch.levels`, default
1) asks for at most `N` levels; `--bunch-levels auto` asks for as many as the stop rules allow.
Level 1 SHALL be the partition the system produces today for the same graph, configuration and
seed, whether it came from one search or from the partitioned search with global refinement. Level
`k+1` SHALL be the partition found by the Bunch search, with the configured population, seed,
threshold, annealing and iteration cap, on the cluster graph of level `k`. With `N = 1` the system
SHALL compute nothing more than today.

#### Scenario: One level is today's behaviour

- **WHEN** a graph is clustered with `--cluster-algorithm bunch` and no `--bunch-levels` option
- **THEN** the communities, `graph.json` and `GRAPH_REPORT.md` are identical to those of a build
  without this change

#### Scenario: Three levels on a real corpus

- **WHEN** the 128 Python files of the LangGraph engine at commit `3e3dbd4` (509 directed import
  pairs) are clustered with `--bunch-levels 3 --seed 0`
- **THEN** the hierarchy has three levels with strictly fewer clusters at each, level 1 is the
  partition of a build with `--bunch-levels 1`, and every cluster of level 1 lies inside one cluster
  of level 2

### Requirement: Cluster graph of a level

The cluster graph of level `k` SHALL have one node per cluster of level `k`, indexed by ascending
smallest member file. Two clusters SHALL be joined when at least one edge of the module dependency
graph joins a file of one to a file of the other, and the weight of the pair SHALL be the sum of
the weights of those edges: with unit weights, the number of file pairs that cross the two
clusters. The search on a cluster graph SHALL always use these weights, whether or not
`--bunch-weighted` is set. Edges inside one cluster SHALL add nothing.

#### Scenario: Weights are counts of crossing file pairs

- **WHEN** level 1 puts `a.py` and `b.py` in cluster 0 and `c.py` and `d.py` in cluster 1, and the
  module dependency graph holds the pairs `{a,c}`, `{a,d}`, `{b,c}` and `{a,b}`
- **THEN** the cluster graph has two nodes and one edge `{0, 1}` of weight 3

#### Scenario: A cluster with no crossing edge

- **WHEN** no file of a cluster is joined to a file of another cluster
- **THEN** that cluster is a node of the cluster graph with no edge

### Requirement: Levels are nested and strictly coarser

Every cluster of level `k` SHALL be wholly contained in exactly one cluster of level `k+1`: a level
groups clusters of the level below and never splits one. A cluster of level `k` that has no edge in
the cluster graph SHALL be a cluster of its own at level `k+1`. A level SHALL be kept only when it
has strictly fewer clusters than the level below; the first level that does not SHALL be discarded
and SHALL end the hierarchy.

#### Scenario: Files that share a cluster keep sharing one

- **WHEN** two files are in the same cluster at level 1
- **THEN** they are in the same cluster at every higher level

#### Scenario: An isolated cluster stays alone

- **WHEN** a cluster of level 1 has no edge in the cluster graph and three levels are built
- **THEN** it is a cluster of its own at levels 2 and 3

#### Scenario: A level that does not coarsen

- **WHEN** the search on the cluster graph of level 2 returns as many clusters as level 2 has
- **THEN** the hierarchy has two levels and the log says why it stopped

### Requirement: Stop rules of the hierarchy

The level loop SHALL stop at the first of these: the requested number of levels is reached; the
last kept level has at most `--bunch-target-clusters K` clusters (configuration key
`clustering.bunch.target_clusters`, default 8, used only with `--bunch-levels auto`); the next level
does not coarsen; the cluster graph has no edge; the last kept level has one cluster. The system
SHALL log, once, how many levels were kept and which rule ended the loop.

#### Scenario: Auto stops at the target

- **WHEN** a corpus gives 65, 22 and 7 clusters at levels 1, 2 and 3 and is clustered with
  `--bunch-levels auto --bunch-target-clusters 8`
- **THEN** the hierarchy has three levels and the log names the target as the reason

#### Scenario: A requested count that cannot be reached

- **WHEN** `--bunch-levels 6` is asked and level 4 does not coarsen
- **THEN** the hierarchy has three levels, the build succeeds, and the log says three of six levels
  were kept

#### Scenario: A graph with no dependency

- **WHEN** the module dependency graph has no edge and `--bunch-levels auto` is asked
- **THEN** the hierarchy has one level

### Requirement: Level given to the communities

`--cluster-level L` (configuration key `clustering.bunch.level`, default 1) SHALL choose the level
whose clusters become the communities: every node receives the cluster of its file at that level,
as "File cap and symbol push-back" says for level 1. When `L` is greater than the number of levels
kept, the last level SHALL be used and the log SHALL say so. The post-passes that apply to a Bunch
partition SHALL apply to the chosen level only. When Bunch is skipped for Leiden (the file cap), no
hierarchy SHALL be built and the options SHALL be reported as not applied.

#### Scenario: Communities at level 2

- **WHEN** a corpus is clustered with `--bunch-levels 3 --cluster-level 2`
- **THEN** the number of distinct community ids of the file nodes equals the number of clusters of
  level 2, and every symbol has the community of its file

#### Scenario: A level beyond the last

- **WHEN** `--bunch-levels 3 --cluster-level 5` is asked and three levels are kept
- **THEN** the communities are those of level 3 and the log names the fallback

#### Scenario: Leiden fallback

- **WHEN** the file count exceeds `--bunch-max-files` and `--bunch-levels 3` is asked
- **THEN** the partition is the Leiden one, no hierarchy is written, and the log says the level
  options were not applied

### Requirement: Deterministic hierarchy

For a fixed graph, configuration and seed, the hierarchy SHALL be identical across runs and across
node orderings of the input graph: the same number of levels, the same clusters at each, the same
cluster ids. At every level clusters SHALL be numbered `0..k−1` by ascending smallest member file.
Each level SHALL use the population seeds `s, s+1, …, s+p−1` of "Population and determinism".

#### Scenario: Reproducible levels

- **WHEN** the same graph is clustered twice with `--bunch-levels auto --seed 7`
- **THEN** the two hierarchies are equal, level by level

#### Scenario: Permutation invariant

- **WHEN** the same graph is supplied with its nodes in two different orders
- **THEN** every file has the same cluster id at every level in both runs

### Requirement: Hierarchy in the report

When more than one level is kept, `GRAPH_REPORT.md` SHALL list every level with its number of
clusters, the size of its largest cluster in files, and its MQ: for level 1 the MQ of the module
dependency graph, for a higher level the MQ of the partition on the cluster graph it was searched
on. The report SHALL also say which level the communities are. With one level the report SHALL be
unchanged.

#### Scenario: Three lines for three levels

- **WHEN** a build keeps three levels and uses level 2 for the communities
- **THEN** the report holds one line per level with the three numbers, and names level 2 as the
  level of the communities
