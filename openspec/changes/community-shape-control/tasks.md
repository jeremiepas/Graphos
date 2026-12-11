## 1. Lean model of the post-pass

- [ ] 1.1 Model partitions as lists of blocks in Lean 4 core (`lean/` in this change) and prove the chunk split sound (blocks cover the same nodes in order, each block at most the cap); verify with `lake clean && lake build` (Lean 4.29.1 core only, no Mathlib, zero errors, warnings and `sorry`) recorded in `lean/VERIFICATION.md`.
- [ ] 1.2 Model the merge loop over a parametric feasible-pair chooser and prove partition soundness (permutation of the flattened nodes), the cap invariant, the count bounds `min(C, K) ≤ count ≤ C`, the best-effort disjunct (count ≤ K or no feasible pair), the feasibility clamp `K'·cap ≥ N`, and the order-independence of the canonical (max score, min id) tie-break; verify as in 1.1.

## 2. Domain post-pass (pure)

- [ ] 2.1 Add `Graphos.Domain.Community.Shape` with `shapeCommunities` (split via `capCommunitySizes`, then `mergeToTarget`: smallest-first into the best feasible neighbour, never above the cap), `ShapeParams` and `ShapeReport`; verify with Hspec examples (no-op on a shaped partition, chain merge order, cap-blocked merge, tie-break by id).
- [ ] 2.2 Add QuickCheck properties on random graphs and partitions: partition soundness, cap invariant, count bounds and best-effort disjunct, determinism and idempotence; verify with `cabal test graphos-test --test-options='--match "Community.Shape"'`.

## 3. Auto-tune and count target

- [ ] 3.1 Add `autoResolution` (bands `<1k`, `1k–10k`, `10k–100k`, `≥100k`; the last pinned to 0.4/15/12) and make the three resolution flags optional per parameter; verify with tests on the band boundaries and the 50k/130k scenarios.
- [ ] 3.2 Add `autoCountTarget` (`N div 1000` at 100k+, else 0) and `feasibleCountTarget` (raise `K` to `⌈N / ⌊cap·N⌋⌉`); verify with the 130k and cap-0.001 scenarios.

## 4. Cluster stage integration

- [ ] 4.1 Add `shapePartition` in `UseCase.Cluster` (file partitions unchanged) and run it on the Step 4 partition before inference and on the Step 5 partition before export; verify with `ClusterSpec` tests on a synthetic 120k-node graph (no community above the cap, count ≤ `K`) and on file partitions.
- [ ] 4.2 Add `detectCommunitiesSeeded` (Leiden from a seed partition via `buildLeidenStateSeeded`) and seed the Step 5 Leiden re-cluster from the shaped Step 4 partition for graphs of 100k+ nodes only; verify with a test that seeding from a partition Leiden cannot improve returns that partition, and that below 100k the Step 5 path is unchanged.
- [ ] 4.3 Drop the unused `lsNeighbors` field from `LeidenState`; verify the Leiden determinism and invariance suites still pass.

## 5. Incremental and merge paths

- [ ] 5.1 Run the post-pass on the incremental update's partition and after both clusterings of `graphos merge`; verify the cap invariant on a merged graph.
- [ ] 5.2 Verify that an incremental update with no churn reproduces the (shaped) on-disk partition: `boundedDeltaCommunityUpdate` with no churned node returns the old partition and the post-pass leaves it unchanged.

## 6. Configuration and CLI

- [ ] 6.1 Add `clustering.count_target` and `clustering.merge_to_target` to `ClusteringConfig` (YAML, validation, project/global merge); verify with `ConfigSpec`/clustering config tests.
- [ ] 6.2 Add `--community-count-target N` and `--no-community-merge`; verify with `ParserSpec` that they parse and that the CLI value wins over the file value.

## 7. Observability

- [ ] 7.1 Record `graphos_communities_pre_shape`, `graphos_community_splits`, `graphos_community_merges` and `graphos_communities`, warn per oversized community at Step 4 and Step 5, and log whether the target was reached; verify by code review of `Pipeline.Core` and the `ShapeReport` fields covered by 2.1.

## 8. Verification

- [ ] 8.1 Run `devenv shell -- cabal build all` (-Werror clean), `devenv shell -- cabal test graphos-test` (full suite green) and `openspec validate community-shape-control --strict`.
