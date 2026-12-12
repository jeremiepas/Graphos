## Context

See `proposal.md` — Why. Graphos clusters the code graph with Leiden. The resolution comes from three CLI flags whose defaults (`gamma=1.0, minSize=3, maxIter=50`) are tuned for small graphs; the auto-tune table of `community-detection` (PRD §5.2, §5.3) has never been wired. The archived `cap-oversized-communities` change added `capCommunitySizes` (spec `community-size-cap`): a split-only post-pass that runs after the Step 5 re-cluster, never on the Step 4 partition that drives edge inference, and never on the incremental or `graphos merge` paths. Nothing bounds the community count, so a 500k-node graph yields tens of thousands of fragment communities.

Current code this design builds on:

- `Graphos.Domain.Community`: `detectCommunitiesWithResolution`, `capCommunitySizes`, `oversizedCommunities`, `buildLeidenStateSeeded` (used only by `localMovesFrom`), the `LeidenState` CSR with a redundant `lsNeighbors :: V.Vector (VU.Vector Int)`.
- `Graphos.UseCase.Cluster`: `runClustering`, `stepFiveClustering`, `capPartition` (file partitions from Bunch/agglomerative are never capped).
- `Graphos.UseCase.Pipeline.Core.clusterGraph`: Step 4 → inference → Step 5 → `capPartition`.
- `Graphos.UseCase.Pipeline.Incremental`: `boundedDeltaCommunityUpdate` re-clusters only the communities touched by the churn and carries the rest from the on-disk partition.
- `Graphos.Domain.Config.Clustering`: `clustering.max_community_fraction`, `clustering.cap_enabled`; CLI `--max-community-fraction`, `--no-community-cap`.

## Goals / Non-Goals

**Goals:**
- A pure, deterministic community-shape post-pass (split above the cap, then merge smallest-first down to `K(N)`) run on the Step 5 partition at every size, and on large graphs (≥ 100k nodes) also on Step 4, the incremental update and `graphos merge`.
- Auto-tuned Leiden parameters per graph-size band, with per-parameter CLI override.
- A count target `K(N)` with a feasibility clamp so the target never asks for more merging than the cap allows.
- Seed the large-graph Step 5 re-cluster from the Step 4 partition.
- A Lean 4 (core only) model of the post-pass proving its invariants.

**Non-Goals:**
- Query and context-selection code is untouched.
- The Leiden algorithm itself is unchanged; the post-pass consumes its output.
- File-level partitions (Bunch, agglomerative) are never reshaped: their cluster count is the algorithm's result (same rule as `capPartition`).
- Single-file ingest (`graphos ingest`) clusters only the BFS neighbourhood of one file and has no on-disk partition to seed from; it is left as is.
- Centrality exclusion of noise nodes stays with `community-size-cap`.

## Decisions

### D1 — A pure Domain module

**Decision:** New module `Graphos.Domain.Community.Shape` exporting `shapeCommunities :: Graph -> ShapeParams -> CommunityMap -> (CommunityMap, ShapeReport)`, `mergeToTarget`, `autoResolution`, `autoCountTarget`, `feasibleCountTarget` and `capCountFor`. `ShapeParams` carries the optional cap fraction (`Nothing` = no split, no merge bound) and the count target (`0` = no merge). `ShapeReport` carries the pre-pass count, the oversized communities (id, size), the number of merges, the final count and whether the target was reached.

**Rationale:** Domain has no IO; the pass is a transformation of a partition, unit- and property-testable and modelled in Lean. A separate module keeps the change out of the 1,000-line `Community.hs`.

**Alternatives considered:** folding split and merge into Leiden — rejected: the pass must run on every Leiden output (Step 4, Step 5, incremental, merge), so it is a shared consumer.

### D2 — Split reuses `capCommunitySizes`

**Decision:** The split half is the existing `capCommunitySizes`: an oversized community (more than `⌊cap·N⌋` members) is re-clustered with Leiden on its induced subgraph at an escalated resolution, recursively up to depth 64, then cut into contiguous ascending-id chunks of at most `⌊cap·N⌋` nodes.

**Rationale:** It is implemented, tested (`community-size-cap`) and terminates; the chunk fallback makes the cap a hard post-condition. The drafted connected-component and degree-chunk fallbacks are not added: Leiden on the induced subgraph already separates components that share no edge, and the chunk fallback is reached only for pathological blobs. Sub-communities are therefore not guaranteed connected.

### D3 — Merge smallest-first into the best feasible neighbour

**Decision:** While the count exceeds `K`, take the smallest active community (ties: lowest id) and merge it into the neighbouring community with the most edges to it (counted over the stored edges of `gEdges`, both directions; ties: lowest id), considering only neighbours whose merged size stays at or below `⌊cap·N⌋`. The target keeps its id; members are prepended in the merged list. A community with no feasible neighbour is set aside; a community that receives a merge becomes active again. The pass stops when the count reaches `K` or no active community remains. Communities with no neighbour are never merged.

**Rationale:** Smallest-first removes the most fragments per merge; best-neighbour keeps merged communities cohesive; the size guard keeps the cap invariant. A set-aside community stays infeasible (its neighbours only grow), so the pass terminates with "no feasible merge left" and a second run is a no-op (idempotence).

**Implementation:** a `Set (size, id)` queue and an `IntMap (IntMap Int)` inter-community edge count built in one pass over `gEdges` (O(E log C)); a merge rewrites only the adjacency of the absorbed community (O(deg)). No fgl algorithm is used.

**Alternatives considered:** modularity-gain merge — rejected: ignores the size target; largest-first — rejected: rebuilds a mega-community.

### D4 — Auto-tune bands and count target outside `Resolution`

**Decision:** `autoResolution n`: `< 1k` → 1.0/3/50; `1k–10k` → 0.8/5/30; `10k–100k` → 0.5/10/20; `≥ 100k` → 0.4/15/12 (gamma/minSize/maxIter). `autoCountTarget n` = `n div 1000` for `n ≥ 100k`, else `0` (no merge-to-target). `feasibleCountTarget capCount n k` = `0` when `k = 0`, else `max k ⌈n / capCount⌉`. `--resolution`, `--min-comm-size` and `--max-leiden-iterations` become optional; each absent flag takes its auto-tuned value. The count target is not a `Resolution` field.

**Rationale:** The `< 1k` row equals the old defaults, so small graphs keep their partition. Limiting `K` to the 100k+ band keeps the merge pass off small and medium graphs, whose community counts are not a problem. `K·⌊cap·N⌋ ≥ N` is the condition under which `K` communities can all fit under the cap; when `K` is too small the clamp raises it instead of leaving an unreachable target. `Resolution` is the Leiden parameter record used by the splitter and by every caller; `K` belongs to the post-pass, and a new field would touch every record construction.

**Default change:** graphs of 1k nodes or more now get the banded Leiden parameters instead of 1.0/3/50 when the flags are absent (already required by `community-detection`, never wired).

### D5 — Seeding

**Decision:** For graphs in the 100k+ band, the Step 5 Leiden re-cluster starts from the shaped Step 4 partition (`buildLeidenStateSeeded`, new `detectCommunitiesSeeded`). Below 100k nodes Step 5 runs from singletons as before. The incremental update keeps its bounded delta over the on-disk partition (`boundedDeltaCommunityUpdate`), and the post-pass runs on its result; with no churn the carried partition is reproduced.

**Rationale:** Warm-starting skips most local-moving work on large graphs. Restricting it to the large band keeps small-graph Step 5 output unchanged. `clustering.seeded_recluster: false` / `--no-seeded-recluster` turns it off.

### D6 — Where the pass runs

**Decision:** `UseCase.Cluster.shapePartition` applies the pass to Leiden partitions (file partitions returned unchanged). It runs on the Step 5 partition (before export) at every size, where it replaces the former `capPartition` call. In the large band (`shapeLargeGraph`, N ≥ 100k) it also runs on the Step 4 partition before inference, on the incremental bounded-delta result and after both clusterings of `graphos merge` (default settings).

**Rationale:** On small graphs the 5 % cap is coarse (below 40 nodes it allows one node per community), so applying it before inference, or to incremental and merge results that were never capped, would change every small build's inferred edges and partitions. The large band is where mega-communities and fragment counts hurt; below it the stage keeps its historical behaviour (cap on Step 5 only), and since `K(N) = 0` there, the merge half never runs.

**Default change:** none below 100k nodes beyond the cohesion of split communities (next paragraph). In the large band Step 4, incremental and merge partitions are now shaped.

**Cohesion:** when the Step 5 post-pass splits or merges anything, cohesion is rescored on the final partition. Before, cohesion was scored on the pre-split partition, so split children had no cohesion entry.

### D7 — Configuration and CLI

**Decision:** The cap keeps its keys (`clustering.max_community_fraction`, `clustering.cap_enabled`, `--max-community-fraction`, `--no-community-cap`). New: `clustering.count_target` (integer ≥ 1; absent = auto `K(N)`), `clustering.merge_to_target` (default `true`), `clustering.seeded_recluster` (default `true`), `--community-count-target N`, `--no-community-merge` and `--no-seeded-recluster`. CLI wins over the file.

**Rationale:** The existing cap keys already are the shape fraction; renaming them would break existing `graphos.yaml` files.

### D8 — Observability

**Decision:** Gauges `graphos_communities_pre_shape`, `graphos_community_splits`, `graphos_community_merges` and `graphos_communities` (the final count after Step 5, overwriting the Step 4 value). A WARNING per oversized community before the split (Step 4 and Step 5), and an INFO line with the merge count and whether the target was reached.

**Rationale:** `opSetGauge` takes a name and a value, without labels, so each figure is its own gauge.

### D9 — Memory on 500k-node graphs

**Decision:** Drop `lsNeighbors` from `LeidenState` (the CSR `lsAdj`/`lsOffset` already holds the same adjacency; the field was never read but kept the per-node lists alive). Member lists on the Leiden path are built with O(1) prepends (`fromListWith (++)` on singleton lists); there is no `flip (++)` on that path.

## Risks / Trade-offs

- **[Merge stalls above `K`]** Isolated or cap-bound communities cannot merge — the pass is best-effort and reports `targetReached = False`.
- **[Different partitions on medium graphs]** Wiring the auto-tune table changes the partition of every graph with 1k+ nodes built without explicit resolution flags. Mitigation: per-flag override restores the old values (`--resolution 1.0 --min-comm-size 3 --max-leiden-iterations 50`).
- **[Split cost]** Re-running Leiden on a 40k-node induced subgraph is not free; it happens only for communities above the cap.
- **[Seeded Step 5 converges to a different local optimum]** than a cold start — accepted for 100k+ graphs, where the cold start is the cost being removed.

## Migration Plan

1. Merge; existing `graphos.yaml` files remain valid (new keys are optional).
2. Rollback: explicit resolution flags restore the old Leiden parameters. Below 100k nodes that restores the old behaviour exactly, except for the rescored cohesion of split communities. From 100k nodes, `--no-community-merge` and `--no-seeded-recluster` remove the merge and the seeding. The cap then still applies to Step 4 as well as Step 5. `--no-community-cap` removes it from both, so the old behaviour (cap on Step 5 only) cannot be reproduced exactly in the large band.

## Open Questions

None.
