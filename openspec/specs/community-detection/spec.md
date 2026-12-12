# community-detection Specification

## Purpose
Detect communities in the code graph with the Leiden algorithm: its three phases, the resolution settings and defaults, and how small communities are merged into their neighbours.

## Requirements

### Requirement: Domain.Community — Leiden algorithm three phases
Module `Graphos.Domain.Community` SHALL implement `detectCommunities :: LabeledGraph -> CommunityMap` and `detectCommunitiesWithResolution :: LabeledGraph -> Resolution -> CommunityMap`. Phase 1 (Local Moving): iterate over all nodes, compute modularity gain for moving each node to a neighboring community, move if gain > 0, repeat until stable. Phase 2 (Refinement): for each community, check internal subsets, only merge subsets if community cohesion > 0.5. Phase 3 (Aggregation): merge communities into supernodes, build coarser graph, return to Phase 1. Loop until assignment stabilizes or `resMaxIterations` reached. (PRD §5.1)

#### Scenario: Leiden terminates within max iterations
- **WHEN** `detectCommunitiesWithResolution` is called with `resMaxIterations = 10`
- **THEN** the algorithm SHALL complete in at most 10 full iteration cycles

#### Scenario: Refinement prevents poorly-connected communities
- **WHEN** a community has cohesion < 0.5 after local moving
- **THEN** the refinement phase SHALL split it into subsets before aggregation

### Requirement: Domain.Community — Resolution data type and defaults
The module SHALL export `data Resolution = Resolution { resGamma :: !Double, resMinSize :: !Int, resMergeInto :: !MergeStrategy, resMaxIterations :: !Int }` with `defaultResolution = Resolution { resGamma = 1.0, resMinSize = 3, resMergeInto = MergeToNeighbor, resMaxIterations = 50 }`. The build SHALL auto-tune the Leiden parameters by graph size `N`: `<1k` → gamma=1.0/minSize=3/maxIter=50; `1k–10k` → 0.8/5/30; `10k–100k` → 0.5/10/20; `100k+` → 0.4/15/12, the 100k+ row pinned to these values. Each of `--resolution`, `--min-comm-size` and `--max-leiden-iterations` SHALL override its own auto-tuned value; an absent flag SHALL leave the auto-tuned value in place. The community-count target `K(N)` of the community-shape post-pass is not part of `Resolution` (see `community-shape-control`). (PRD §5.2, §5.3)

#### Scenario: Auto-tune resolution for 50k-node graph
- **WHEN** a build clusters a graph with 50,000 nodes without resolution flags
- **THEN** the system SHALL apply `resGamma = 0.5, resMinSize = 10, resMaxIterations = 20`

#### Scenario: 100k+ row is pinned
- **WHEN** a build clusters a graph with 130,000 nodes without resolution flags
- **THEN** the system SHALL apply `resGamma = 0.4, resMinSize = 15, resMaxIterations = 12`

#### Scenario: small graphs keep the historical defaults
- **WHEN** a build clusters a graph with fewer than 1,000 nodes without resolution flags
- **THEN** the system SHALL apply `defaultResolution`

#### Scenario: CLI override of resolution
- **WHEN** user passes `--resolution 0.8 --min-comm-size 5` on a 50,000-node graph
- **THEN** the system SHALL apply `resGamma = 0.8, resMinSize = 5` and the auto-tuned `resMaxIterations = 20`

### Requirement: Domain.Community — mergeSmallCommunities
`mergeSmallCommunities :: LabeledGraph -> CommunityMap -> Int -> MergeStrategy -> CommunityMap`. `data MergeStrategy = MergeToNeighbor`. `MergeToNeighbor` SHALL select the neighboring community with the most shared edges (highest inter-community edge count). Communities below `resMinSize` SHALL be merged. (PRD §5.2)

#### Scenario: Merge 2-node community into best neighbor
- **WHEN** community C1 has 2 nodes, community C2 shares 5 edges with C1, community C3 shares 2 edges with C1, and `resMinSize = 3`
- **THEN** C1 SHALL be merged into C2 (most shared edges)

### Requirement: Domain.Community — cohesionScore and scoreAllCohesion
`cohesionScore :: LabeledGraph -> CommunityMap -> CommunityId -> Double`. Formula: `cohesion(c) = Σ_{i∈c} (neighbors_in_c(i) / total_neighbors(i)) / |c|`. Range [0,1]. `scoreAllCohesion :: LabeledGraph -> CommunityMap -> CohesionMap` SHALL compute cohesion for all communities. Cohesion SHALL be used for representative node selection (highest cohesion nodes = representatives), quality filtering (flag < 0.3), and SubgraphPush mode. (PRD §5.4)

#### Scenario: Highly cohesive community scores near 1.0
- **WHEN** a community has 10 nodes where each node's neighbors are all within the community
- **THEN** `cohesionScore` SHALL return 1.0

#### Scenario: Loosely connected community scores near 0.0
- **WHEN** a community has 10 nodes where each node has only 1 neighbor inside and 9 outside
- **THEN** `cohesionScore` SHALL return approximately 0.1

### Requirement: Community representatives for SubgraphPush
Each community SHALL select representative nodes by: (1) centroid = node with highest degree, (2) top-N by degree, (3) bridge nodes (articulation points within the community). Default: 7 representatives, configurable via `--neo4j-subgraph-size N`. (PRD §9.2)

#### Scenario: Select 7 representatives for a community
- **WHEN** SubgraphPush runs with default `--neo4j-subgraph-size 7`
- **THEN** each community SHALL select up to 7 nodes ranked by: centroid (1) + top-degree (up to N-1-bridges) + bridge nodes

### Requirement: Bunch as a selectable clustering algorithm

The cluster stage SHALL accept `--cluster-algorithm leiden|bunch` and config
key `clustering.algorithm`, defaulting to `leiden`. With `leiden` the
partition SHALL be identical to the partition produced before this option
existed. With `bunch` the stage SHALL run the Bunch search of the
`bunch-clustering` capability with `--seed`, `--bunch-population`,
`--bunch-threshold`, `--bunch-sa`, `--bunch-max-iterations`,
`--bunch-max-files` and `--bunch-weighted`, CLI values overriding
`clustering.bunch.*`. The stage SHALL return, next to the partition, a
`ClusterQuality` holding the algorithm name, MQ, modularity and intra-edge
fraction of the final partition. (PRD §5.1)

#### Scenario: default unchanged
- **WHEN** a build runs without `--cluster-algorithm`
- **THEN** the communities equal those of the same build with `--cluster-algorithm leiden`, byte for byte

#### Scenario: bunch build
- **WHEN** a build runs with `--cluster-algorithm bunch --seed 1`
- **THEN** `graph.json` holds communities equal to the Bunch file partition pushed to symbols, and `ClusterQuality` names `bunch`

#### Scenario: config and CLI precedence
- **WHEN** `graphos.yaml` sets `clustering.bunch.threshold: 50` and the build passes `--bunch-threshold 0`
- **THEN** the search runs with η = 0

#### Scenario: invalid threshold
- **WHEN** `--bunch-threshold 101` is passed
- **THEN** the CLI rejects the value and exits non-zero before clustering

### Requirement: Partition on the undirected projection

Community detection and cohesion scoring SHALL treat every edge as undirected,
whatever the `--directed` setting.

#### Scenario: directed graph is not collapsed
- **WHEN** a directed graph whose symbols are sinks of `contains` edges is clustered
- **THEN** the partition equals the partition of the same graph built undirected

### Requirement: Bounded documents co-location

The pipeline co-location pass SHALL link one node per doc file to one node per
code file of the doc's directory subtree, and SHALL emit no co-location edge
for a doc whose subtree holds more than 25 code files.

#### Scenario: heading nodes do not multiply edges
- **WHEN** a Markdown file with two headings sits beside two code files
- **THEN** exactly two `documents` co-location edges are produced

#### Scenario: no doc nodes, no documents edges
- **WHEN** the graph has no doc nodes
- **THEN** no `documents` edge is inferred at any edge density

### Requirement: Sparse density excludes co-location

Under `--edge-density Sparse` the system SHALL NOT infer co-location
`documents` edges.

#### Scenario: sparse build
- **WHEN** a build with a doc file under `src/` runs with `--edge-density Sparse`
- **THEN** no co-location `documents` edge is present

### Requirement: Domain.Community — modularity on the support pairs

`modularity :: Graph -> CommunityMap -> Double` SHALL compute
`Q = Σ_c [σ_in(c)/(2m) − (σ_tot(c)/(2m))²]` over the support pairs of the
graph: each unordered pair `{u, v}` with `u ≠ v` and both endpoints in
`gNodes`, counted once. `m` is the number of support pairs, `deg(v)` the number
of pairs containing `v`, `σ_tot(c) = Σ_{v∈c} deg(v)` and `σ_in(c)` twice the
number of pairs with both endpoints in `c`. The result SHALL NOT depend on
`gDirected` or on which orientations of a pair `gEdges` stores. It SHALL be
`0.0` when `m = 0`. Leiden partitions SHALL be unaffected. (PRD §5.4; Lean:
`GraphosFormalization.UndirectedScoring.RecordGraph.fixed_range_bound`)

#### Scenario: direction does not change the score
- **WHEN** `modularity` scores the same `CommunityMap` on a graph and on its `undirectedView`
- **THEN** both values are equal

#### Scenario: a reversed duplicate does not change the score
- **WHEN** an edge `v → u` is added to a graph that already holds `u → v`
- **THEN** `modularity` of every partition is unchanged

#### Scenario: directed witness
- **WHEN** the graph holds the arcs `0 → 1` and `2 → 3` with `gDirected = True` and the partition is `{0,1}, {2,3}`
- **THEN** `modularity` returns `0.5` (it returned `1.5` before this change)

#### Scenario: both-orientations witness
- **WHEN** the graph holds `0 → 1`, `1 → 0`, `2 → 3`, `3 → 2` with `gDirected = False` and the partition is `{0,1}, {2,3}`
- **THEN** `modularity` returns `0.5` (it returned `1.5` before this change)

#### Scenario: range
- **WHEN** `modularity` scores any partition covering every node of a graph with at least one support pair
- **THEN** the result lies in `[-0.5, 1]`

### Requirement: Agglomerative and auto clustering algorithms

`--cluster-algorithm` and `clustering.algorithm` SHALL also accept
`agglomerative` and `auto`; the default stays `leiden`. `agglomerative` SHALL
use `--linkage`, `--distance` and `--cluster-divisor` (defaults: single,
cosine, 25) and push each file's cluster to its symbols. `auto` SHALL apply the
configuration sweep's winner (`clustering-selection`). Each returns a
`ClusterQuality` naming its algorithm. (PRD §5.1)

#### Scenario: default unchanged
- **WHEN** a build runs without `--cluster-algorithm`
- **THEN** the communities equal those of the same build with `--cluster-algorithm leiden`, byte for byte

#### Scenario: agglomerative build
- **WHEN** a build runs with `--cluster-algorithm agglomerative --linkage average --distance manhattan --cluster-divisor 10`
- **THEN** `graph.json` holds communities whose file-level partition has ⌈F / 10⌉ clusters, and `ClusterQuality` names `agglomerative`

#### Scenario: existing values kept
- **WHEN** a build runs with `--cluster-algorithm bunch`
- **THEN** it behaves as specified by "Bunch as a selectable clustering algorithm"
