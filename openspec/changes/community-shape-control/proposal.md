## Why

Graphos' clustering defaults are tuned for small graphs (`gamma=1.0, minSize=3, maxIter=50`) but must handle 500k+ node graphs cold. At that scale the pipeline runs Leiden twice from scratch, produces tens of thousands of fragment communities, and churns thousands of small-community merges — making generation slow, ingest (LLM labeling: 10k communities / batch 20 = 500+ calls) expensive, and query/context selection painful. The `community-detection` spec's size-based auto-tune table (PRD §5.2, §5.3) was written but never wired into code. The same stage also fails at the opposite extreme: a mega-community swallowing 24–33% of the graph. The archived `cap-oversized-communities` change (2026-11-12) added a split-only cap (`capCommunitySizes`, spec `community-size-cap`), but it runs after the Step 5 re-cluster only, never on the Step 4 partition that drives edge inference, and nothing bounds the community count. Both extremes are one missing capability: deterministic control of community *shape* after clustering.

## What Changes

- **Wire the spec'd auto-tune table** (PRD §5.2, §5.3) into resolution selection so 500k+ graphs get large-graph parameters (`gamma≈0.4, minSize=15, maxIter≈12`) by default, with the 100k+ row pinned to concrete values.
- **Add a community-shape post-pass** after Leiden clustering (and after the re-cluster): first split any community exceeding a cap fraction of total nodes (default 5%) with the existing `capCommunitySizes` (recursive Leiden on the induced subgraph, deterministic chunk fallback); then merge smallest-first into best-neighbor communities until the count reaches a target `K(N)` (`K = N/1000` at 100k+), never letting a merged community exceed the cap. It builds on the archived `cap-oversized-communities` change and its live `community-size-cap` capability, which stay as they are.
- **Performance enablers on the same stage**: seed the Step 5 re-cluster from the Step 4 partition via the existing `buildLeidenStateSeeded` on large graphs; keep incremental re-clustering anchored on the on-disk partition; drop the forbidden `lsNeighbors` vector-of-vectors duplicate of the CSR; keep member-list accumulation on the Leiden path linear (no quadratic `flip (++)`).
- **Lean 4 model of the post-pass** (`lean/` in this change), following the `lean-proof-methodology` rules (Lean 4.29.1 core only, goal-guided `rw`, no `decide` over un-kernel-reducible functions, zero errors/warnings, `VERIFICATION.md`): partition soundness, cap invariant, count bound under feasible parameters, best-effort count disjunct, termination, and determinism of the canonical tie-breaking.

## Capabilities

### New Capabilities
- `community-shape-control`: the split-cap + merge-to-target post-pass, its parameter feasibility rule (the count target must leave room under the cap: `K·⌊cap·N⌋ ≥ N`), the count/cap invariants it guarantees, and the Lean model proving them. The split half reuses the `community-size-cap` capability unchanged.

### Modified Capabilities
- `community-detection`: the auto-tune requirement (PRD §5.2, §5.3) moves from unwired aspiration to mandatory behavior with pinned 100k+ values, and gains the community-count target parameter `K(N)` alongside `resGamma`/`resMinSize`/`resMaxIterations`.

## Impact

- **Domain/Community**: new pure shape post-pass (split + merge) operating on cluster output; seeded clustering entry points already exist. Auto-tune is a pure function of graph size.
- **Domain/Config + Config/Ingest + CLI**: new config keys and flags (cap fraction, count target, disable switches); defaults must make a 500k+ graph work with zero manual tuning.
- **UseCase/Cluster + Pipeline/Core + Pipeline/Incremental**: wire the post-pass after both clustering steps and after merge/incremental re-cluster; seed re-clusters from existing partitions. Query/selection code is untouched — count reduction is expected to relieve query pain.
- **Prior work**: `cap-oversized-communities` is already archived and implemented (`community-size-cap`); nothing is superseded, its split is reused.
- **Formal**: new `lean/` verification artifact mirroring the Domain post-pass, CI-checkable via `lake build` with no Mathlib, per the `lean-proof-methodology` change's rules.
- **Observability**: emit community count, cap splits, and merges as metrics (existing `graphos_communities` gauge) plus a WARNING log when a pre-split community exceeds the cap.