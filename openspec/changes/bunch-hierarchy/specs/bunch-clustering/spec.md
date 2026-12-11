## ADDED Requirements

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
