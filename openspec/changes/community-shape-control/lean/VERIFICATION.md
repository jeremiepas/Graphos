# Verification command (tasks 1.1 / 1.2)

```bash
# Toolchain: Lean 4.29.1 core only, no Mathlib.
export PATH="/nix/store/h3bzayxk8c2rnww31b9nl43rbcry20z7-lean4-4.29.1/bin:$PATH"
cd openspec/changes/community-shape-control/lean
lake clean && lake build
# Exit 0, zero errors, zero warnings, zero sorry.
```

The toolchain is the `lean4` 4.29.1 package of nixpkgs (`nix run nixpkgs#lean4`);
`nixpkgs#lean` is Lean 3 and must not be used. Other Lean 4 versions on this
machine (4.30.0, 4.35.0, an elan 4.14.0) are not used: the artifact is pinned to
4.29.1 like every other change artifact.

Run log (2026-12-11):

```
$ lean --version
Lean (version 4.29.1, commit v4.29.1, Release)

$ lake clean && lake build
✔ [2/3] Built ShapeControl (1.1s)
Build completed successfully (3 jobs).
LAKE_EXIT=0

$ lake env lean ShapeControl.lean
LEAN_CHECK_EXIT=0
```

Zero errors, zero warnings, zero `sorry` (`grep -c sorry ShapeControl.lean` → 0).
26 theorems and 6 kernel-checked examples.

## What is modelled

A partition is a `List (List Nat)`; `flat` lists its nodes block after block.

| Haskell (`Graphos.Domain.Community[.Shape]`) | Lean |
|---|---|
| `lastResort` / `chunksOf` (split fallback) | `chunks`, `chunksF` |
| split of every oversized community | `splitAll` |
| `mergeToTarget` loop | `mergeLoop` over a chooser `choose` |
| smallest community + best feasible neighbour | the chooser, constrained by `Sound` |
| `shapeCommunities` | `shape` |
| `feasibleCountTarget` | `feasible` |
| `bestNeighbour` tie-break | `pick` / `better` |

The chooser is a parameter: `Sound cap choose` only requires that it returns a
decomposition `p ~ a :: b :: r` whose two blocks fit the cap together. The
theorems therefore hold for the Haskell chooser (smallest queued community,
neighbour with most shared edges, lowest id on ties) and for any other sound
one. The recursive-Leiden half of the Haskell split is not modelled: its
pieces are a partition by construction and are split again until they fit, and
the chunk fallback modelled here is what makes the cap a hard post-condition.

## Theorems by requirement

| Requirement (spec `community-shape-control`) | Theorems |
|---|---|
| Split oversized communities | `flat_chunks`, `chunks_cap`, `flat_splitAll`, `splitAll_cap` |
| Shape invariants — partition soundness | `flat_perm`, `mergeLoop_perm`, `shape_perm` |
| Shape invariants — cap | `mergeLoop_cap`, `shape_cap` |
| Shape invariants — `min(C, K) ≤ count ≤ C` | `merge_length`, `mergeLoop_length_le`, `mergeLoop_length_ge`, `shape_count` |
| Shape invariants — best effort (`count ≤ K` or no feasible pair), termination with fuel `C` | `mergeLoop_disjunct`, `shape_best_effort` |
| Count target and feasibility | `feasible_zero`, `feasible_ge`, `feasible_room` (`n ≤ K' · cap`) |
| Determinism — tie-break by lower id | `pick_none`, `pick_spec`, `dominates_unique`, `pick_perm` |

Kernel-checked fixtures: the 130k-node scenarios of the spec (`feasible 6500
130000 130 = 130`, `feasible 130 130000 130 = 1000`), the tie-break in both
orders, a heavier neighbour beating a lower id, and `chunks 2 [1..5]`.

## Methodology compliance (`lean-proof-methodology`)

- **Goal-guided invocation only.** Lemmas are applied through `rw`,
  `simp only [...]`, `obtain`/`cases`, `exact` on fully elaborated hypotheses
  and `dsimp only` to reduce a `match` on a constructor; `autoImplicit` is off
  file-wide, so no lemma has an auto-implicit binder to mis-route.
- **No `decide` over non-reducible shapes.** `decide` is used only on the six
  closed fixtures, over `Nat` arithmetic and `List.take`/`List.drop` on literal
  `Nat` lists, all of which kernel-reduce.
- **Parametric, not stubbed.** The merge chooser is a section variable
  constrained only by `Sound`.
- **Linter hygiene.** `set_option linter.unusedSectionVars false` file-wide;
  the build is warning-free.
