# community-shape-control Specification

## Purpose
Keep Leiden communities usable on graphs of any size: pick the resolution, iteration count and community-size cap from the graph's size band unless the user sets them, and run a shape post-pass that splits oversized communities and reports the resulting size distribution.

## Requirements

### Requirement: Community-shape post-pass runs after clustering

The system SHALL apply the community-shape post-pass — split above the cap, then merge to the count target — to the Step 5 Leiden partition before export, on graphs of any size. On graphs of at least 100,000 nodes (the large band) it SHALL also run on the Step 4 Leiden partition before edge inference, on the incremental update's partition and after both clusterings of `graphos merge`; below the large band those partitions SHALL be left as Leiden returns them. A file-level partition (Bunch or agglomerative) SHALL be returned unchanged. The post-pass SHALL be a pure, deterministic and idempotent function of the graph, the partition and its parameters. Query and context-selection behavior SHALL be unaffected.

#### Scenario: post-pass runs on both clustering outputs of a large graph
- **WHEN** a build clusters a graph of 130,000 nodes with Leiden and then re-clusters the enriched graph
- **THEN** the post-pass runs on the Step 4 partition and again on the Step 5 partition before export

#### Scenario: small graphs keep their Step 4 partition
- **WHEN** a build clusters a graph of 500 nodes with Leiden
- **THEN** edge inference reads the Step 4 partition as Leiden returned it, and the post-pass runs on the Step 5 partition only

#### Scenario: already-shaped partition is a no-op
- **WHEN** every community is at or below the cap and the community count is at or below `K(N)`
- **THEN** the post-pass returns the partition unchanged

#### Scenario: post-pass is idempotent
- **WHEN** the post-pass is applied to its own output with the same parameters
- **THEN** the partition is unchanged

#### Scenario: file partitions are not reshaped
- **WHEN** the partition was produced by Bunch or the agglomerative algorithm
- **THEN** the post-pass returns it unchanged

### Requirement: Split oversized communities

The split half SHALL be the `community-size-cap` split: any community with more than `⌊maxCommunityFraction·N⌋` members (default fraction `0.05`) is re-clustered with Leiden on its induced subgraph, recursively, with a deterministic chunk fallback, so that every resulting community has at most `⌊maxCommunityFraction·N⌋` members and every node keeps exactly one community.

#### Scenario: mega-community is split below the cap
- **WHEN** clustering yields a community of 40,000 nodes in a 130,000-node graph and the cap is `0.05`
- **THEN** no resulting community exceeds 6,500 nodes

#### Scenario: normal communities are not re-clustered
- **WHEN** every community is at or below the cap
- **THEN** no community is re-clustered

### Requirement: Merge smallest-first to the count target

While the community count exceeds the target `K`, the system SHALL merge the smallest community (ties: lowest id) into the neighboring community with the most edges to it (ties: lowest id), among the neighbors whose merged size stays at or below `⌊maxCommunityFraction·N⌋`. The target community SHALL keep its id. A community with no such neighbor SHALL be set aside; a community that receives a merge SHALL be considered again. The pass SHALL stop when the count reaches `K` or no community can be merged. When `K = 0` or the merge is disabled, no merge SHALL occur. A community with no neighbor SHALL never be merged.

#### Scenario: smallest-first merge reaches the target
- **WHEN** a 4-community chain partition has sizes 1, 2, 3, 4, `K = 2` and no cap
- **THEN** the community of size 1 merges first, then the next smallest, and 2 communities remain

#### Scenario: merges respect the cap
- **WHEN** merging the smallest community into each of its neighbors would exceed the cap
- **THEN** that community is not merged and the pass continues with the next smallest

#### Scenario: tie-break by community id
- **WHEN** two neighbors share the same number of edges with the smallest community and both fit under the cap
- **THEN** the merge picks the neighbor with the lower community id

### Requirement: Count target and feasibility

The count target SHALL default to `K(N) = N div 1000` for graphs with at least 100,000 nodes and to `0` (no merge) below. A configured target SHALL replace the default. When the cap is enabled and `K > 0`, `K` SHALL be raised to `⌈N / ⌊maxCommunityFraction·N⌋⌉` when smaller, so that `K` communities can all fit under the cap.

#### Scenario: default target at 130k nodes
- **WHEN** `N = 130,000`, the cap is `0.05` and no target is configured
- **THEN** `K = 130` (130 · 6,500 ≥ 130,000, no clamp)

#### Scenario: cap forces K up
- **WHEN** `N = 130,000`, `K = 130` and the cap is `0.001` (`⌊0.001·N⌋ = 130`)
- **THEN** `K` is clamped to `1,000`

#### Scenario: no merge below 100k nodes
- **WHEN** `N = 50,000` and no target is configured
- **THEN** `K = 0` and the post-pass performs no merge

### Requirement: Shape invariants

After the post-pass, every input node SHALL belong to exactly one community; when the cap is enabled no community SHALL exceed `⌊maxCommunityFraction·N⌋` members; the community count SHALL be at least `min(C, K)`, where `C` is the count after the split, and at most `C`; and either the count is at most `K` or no remaining community can be merged into a neighbor without exceeding the cap. The post-pass SHALL report whether the target was reached.

#### Scenario: partition soundness and cap
- **WHEN** the post-pass runs with the cap enabled on any graph and partition
- **THEN** the output covers every input node exactly once and every community has at most `⌊maxCommunityFraction·N⌋` members

#### Scenario: merge blocked by the cap
- **WHEN** every pair of neighboring communities would exceed the cap if merged and the count is above `K`
- **THEN** no merge occurs and the reported target-reached flag is `false`

### Requirement: Determinism

Given the same graph, input partition and parameters, the post-pass SHALL produce the same output partition and report.

#### Scenario: repeated runs agree
- **WHEN** the same input partition is processed twice with the same parameters
- **THEN** the output partitions are identical

### Requirement: Seeded large-graph re-cluster

For graphs with at least 100,000 nodes, the Step 5 Leiden re-cluster SHALL start from the shaped Step 4 partition instead of singletons, unless seeding is disabled by `clustering.seeded_recluster: false` or `--no-seeded-recluster`. Smaller graphs SHALL re-cluster from singletons as before. A node the seed partition does not cover SHALL start in a community of its own. The incremental update SHALL keep reusing the on-disk partition for the communities the churn does not touch.

#### Scenario: seeding can be disabled
- **WHEN** a build of a 130,000-node graph passes `--no-seeded-recluster`
- **THEN** the Step 5 Leiden re-cluster starts from singletons

#### Scenario: incremental run without changes
- **WHEN** an incremental update has no churned node and the on-disk partition is already shaped
- **THEN** the resulting partition equals the on-disk partition

### Requirement: Observability

The system SHALL record the pre-pass community count, the number of split communities, the number of merges and the final community count as gauges (`graphos_communities_pre_shape`, `graphos_community_splits`, `graphos_community_merges`, `graphos_communities`), SHALL emit a WARNING naming the community id and its member count for every community above the cap before it is split, and SHALL log whether the count target was reached.

#### Scenario: oversize warning and metrics
- **WHEN** a community exceeds the cap before splitting
- **THEN** a WARNING log reports the community id and its member count
- **AND** the gauges record the number of communities split and the final community count

### Requirement: Configuration and CLI

The cap keeps its configuration (`clustering.max_community_fraction`, `clustering.cap_enabled`, `--max-community-fraction`, `--no-community-cap`). The system SHALL expose `clustering.count_target` (integer ≥ 1; absent = auto `K(N)`) and `clustering.merge_to_target` (default `true`) and `clustering.seeded_recluster` (default `true`) in `graphos.yaml`, and `--community-count-target N`, `--no-community-merge` and `--no-seeded-recluster` on the build command; a CLI value SHALL win over the file. The defaults SHALL shape a graph of 100,000 nodes or more with no flag.

#### Scenario: CLI overrides the file
- **WHEN** `graphos.yaml` sets `clustering.count_target: 50` and the build passes `--community-count-target 80`
- **THEN** the post-pass uses `K = 80` (before the feasibility clamp)

#### Scenario: merge can be disabled
- **WHEN** the build passes `--no-community-merge`
- **THEN** the post-pass performs no merge
