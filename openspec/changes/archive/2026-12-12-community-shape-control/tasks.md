## 1. Lean model of the post-pass

- [x] 1.1 Model partitions as lists of blocks in Lean 4 core (`lean/` in this change) and prove the chunk split sound (blocks cover the same nodes in order, each block at most the cap); verify with `lake clean && lake build` (Lean 4.29.1 core only, no Mathlib, zero errors, warnings and `sorry`) recorded in `lean/VERIFICATION.md`. — `lean/ShapeControl.lean` §1 (`flat_chunks`, `chunks_cap`, `flat_splitAll`, `splitAll_cap`); build log in `lean/VERIFICATION.md`.
- [x] 1.2 Model the merge loop over a parametric feasible-pair chooser and prove partition soundness (permutation of the flattened nodes), the cap invariant, the count bounds `min(C, K) ≤ count ≤ C`, the best-effort disjunct (count ≤ K or no feasible pair), the feasibility clamp `K'·cap ≥ N`, and the order-independence of the canonical (max score, min id) tie-break; verify as in 1.1. — §2–§5 (`mergeLoop_perm`, `mergeLoop_cap`, `mergeLoop_length_le/ge`, `mergeLoop_disjunct`, `shape_*`, `feasible_room`, `pick_perm`); 26 theorems, 6 kernel-checked fixtures.

## 2. Domain post-pass (pure)

- [x] 2.1 Add `Graphos.Domain.Community.Shape` with `shapeCommunities` (split via `capCommunitySizes`, then `mergeToTarget`: smallest-first into the best feasible neighbour, never above the cap), `ShapeParams` and `ShapeReport`; verify with Hspec examples (no-op on a shaped partition, chain merge order, cap-blocked merge, tie-break by id). — `tests/Graphos/Domain/Community/ShapeSpec.hs` "mergeToTarget examples" and "shapeCommunities".
- [x] 2.2 Add QuickCheck properties on random graphs and partitions: partition soundness, cap invariant, count bounds and best-effort disjunct, determinism and idempotence; verify with `cabal test graphos-test --test-options='--match "Community.Shape"'`. — "keeps every invariant on random graphs and partitions" (100 cases, all seven properties).

## 3. Auto-tune and count target

- [x] 3.1 Add `autoResolution` (bands `<1k`, `1k–10k`, `10k–100k`, `≥100k`; the last pinned to 0.4/15/12) and make the three resolution flags optional per parameter; verify with tests on the band boundaries and the 50k/130k scenarios. — `resolveResolution`; ShapeSpec "auto-tuning", ParserSpec "pipelineOpts community-shape flags".
- [x] 3.2 Add `autoCountTarget` (`N div 1000` at 100k+, else 0) and `feasibleCountTarget` (raise `K` to `⌈N / ⌊cap·N⌋⌉`); verify with the 130k and cap-0.001 scenarios. — ShapeSpec "count target and feasibility" (incl. a QuickCheck room property).

## 4. Cluster stage integration

- [x] 4.1 Add `shapePartition` in `UseCase.Cluster` (file partitions unchanged) and run it on the Step 5 partition before export, and on large graphs on the Step 4 partition before inference; verify with tests on a synthetic 120k-node graph (no community above the cap, count at `K`) and on file partitions. — `Pipeline.Core.clusterGraph`; ShapeSpec "stage wiring".
- [x] 4.2 Add `detectCommunitiesSeeded` (Leiden from a seed partition via `buildLeidenStateSeeded`) and seed the Step 5 Leiden re-cluster from the shaped Step 4 partition for graphs of 100k+ nodes only; verify with a test that seeding from a partition Leiden cannot improve returns that partition, and that below 100k the Step 5 path is unchanged. — `stepFiveClustering`; ShapeSpec "seeded Leiden"; the existing `ClusterSpec` Step 5 tests (all below 100k) pass unchanged. Also fixes `buildLeidenStateSeeded` giving an uncovered node an index that could collide with a seed community, and hoists its reverse index out of the per-node loop; the collision is pinned by "keeps an uncovered node out of the seed community its index would have collided with", which fails on the old code.
- [x] 4.3 Drop the unused `lsNeighbors` field from `LeidenState`; verify the Leiden determinism and invariance suites still pass. — full suite green.

## 5. Incremental and merge paths

- [x] 5.1 Run the post-pass on the incremental update's partition and after both clusterings of `graphos merge` (large band); verify the cap invariant on a merged graph. — `Pipeline.Incremental`, `UseCase.Merge`; both call `shapeCommunities`, whose cap invariant is the ShapeSpec property; existing merge/incremental suites pass unchanged (all below 100k).
- [x] 5.2 Verify that an incremental update with no churn reproduces the (shaped) on-disk partition: `boundedDeltaCommunityUpdate` with no churned node returns the old partition and the post-pass leaves it unchanged. — ShapeSpec "incremental reuse".

## 6. Configuration and CLI

- [x] 6.1 Add `clustering.count_target` and `clustering.merge_to_target` to `ClusteringConfig` (YAML, validation, project/global merge); verify with `ConfigSpec`/clustering config tests. — ConfigSpec "decodes clustering.count_target …", "rejects a count target below 1 …".
- [x] 6.2 Add `--community-count-target N`, `--no-community-merge` and `--no-seeded-recluster` (with `clustering.seeded_recluster`); verify with `ParserSpec` that they parse and appear in `--help`, and that the CLI value wins over the file value. — ParserSpec; Main resolves `cfgCountTargetOverride <|> ccCountTarget` and `ccMergeToTarget && not --no-community-merge`.

## 7. Observability

- [x] 7.1 Record `graphos_communities_pre_shape`, `graphos_community_splits`, `graphos_community_merges` and `graphos_communities`, warn per oversized community at Step 4 and Step 5, and log whether the target was reached; verify by code review of `Pipeline.Core` and the `ShapeReport` fields covered by 2.1. — `logShapeReport` and the gauges after Step 5.

## 8. Verification

- [x] 8.1 Run `devenv shell -- cabal build all` (-Werror clean), `devenv shell -- cabal test graphos-test` (full suite green) and `openspec validate community-shape-control --strict`. — build clean; 2248 examples, 0 failures, 5 pending (after merging origin/main); valid. End-to-end: a synthetic 120,200-node corpus runs with the pinned 0.4/15/12 parameters, the Step 4 and seeded Step 5 passes, in 34 s and 1.0 GB max RSS; the repository root (24,612 nodes) uses the 10k–100k band and the Step 5 cap splits its three oversized communities.
