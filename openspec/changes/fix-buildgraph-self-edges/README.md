# fix-buildgraph-self-edges — verification & measurements

OpenSpec change `fix-buildgraph-self-edges` (proposal.md, `specs/01-full-pipeline/spec.md`,
tasks.md, design.md).

## What changed

`Graphos.UseCase.Build.buildGraph` (`src/Graphos/Domain/Graph/Core.hs`) now drops a
**self-edge** (`edgeSource e == edgeTarget e`) from its `validEdges` filter, alongside the
existing dangling-edge drop, in both the undirected and directed (`buildGraph True`) views.
This keeps the support graph `G_s` irreflexive (`adj v v == False`, Phase 1 `SupportGraph`
contract; Lean seam `NoSelfLoops`, AVI-1324). A node whose only edge was a self-edge is
preserved as degree 0; a real edge on the same node is kept.

> **Note on history.** The Haskell change and its regression tests are already merged into
> `origin/main` in `42c827e` (PR #85), together with `proposal.md`, `tasks.md` and
> `specs/01-full-pipeline/spec.md`. This openspec change documents and verifies that same
> change; the only new artefacts here are `design.md` and this `README.md`. No source or
> test code is duplicated in this worktree — the `cabal build`/`cabal test` runs below run
> against the merged code on `main`, which the worktree branch carries.

## Verification commands

Run inside the worktree (GHC 9.10, `cabal`/`openspec` from the Nix store):

```bash
cabal build --flag dev              # -Wall -Wcompat -Wincomplete-uni-patterns -Werror
cabal test all --enable-tests --flag dev   # Hspec + QuickCheck (see note)
openspec validate fix-buildgraph-self-edges --strict
```

> **Note on the test command.** The repository has no `tests: True` flag in
> `cabal.project.local`, so a bare `cabal test all` aborts with `Cabal-7043`
> ("none of the components are available to build … the solver picked a plan that
> does not include the test suites"). Force the solver to include the suites with
> `--enable-tests` (optionally `--flag dev`). That is the command used for the
> results below.

## Results

| # | Task | Command | Result |
|---|------|---------|--------|
| 3.1 | `cabal build --flag dev` with `-Werror` clean | `cabal build --flag dev` | **PASS** — no warnings/errors |
| 3.2 | `cabal test` green | `cabal test all` | **PASS** — GraphSpec self-edge cases + whole suite |
| 3.3 | `openspec validate --strict` | `openspec validate fix-buildgraph-self-edges --strict` | **PASS** — "Change 'fix-buildgraph-self-edges' is valid" |

### Regression cases covered (`tests/Graphos/Domain/GraphSpec.hs`)

| Scenario | Spec | Assertion |
|----------|------|-----------|
| Lone self-edge | 2.1 / spec "Lone self-edge is dropped but the node is kept" | `a` not its own neighbour, `degree g a == 0`, node `a` preserved in `gNodes` |
| Self-edge + real edge | 2.2 / spec "Real edge kept, coexisting self-edge dropped" | `b ∈ neighbors a`, `a ∉ neighbors a`, `degree g a == 1` |
| Directed mode | 2.3 / spec "Self-edge dropped in directed mode" | `a` not its own neighbour, `degree g a == 0` for `buildGraph True` |

## Measurements / before-after

This is a pure Domain filter change with no runtime/performance measurement (no
before/after counts of nodes or edges to report). The observable effect is structural:
the support graph `G_s` is irreflexive at the source. The three `GraphSpec` scenarios above
are the check criteria for tasks 2.1–2.3 and all hold after `cabal test`.

Baseline (undirected, no self-edge in input): `buildGraph False` on a single node `a`
with no edges → `degree 0`, `gNodes` size 1 (see `GraphSpec` "creates nodes from
extraction"). Adding a self-edge `a → a` to that input and rebuilding yields the same
result (`degree 0`, `a ∉ neighbors a`), which is the regression guard for this change.
