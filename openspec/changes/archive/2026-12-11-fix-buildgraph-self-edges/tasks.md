## 1. Filter self-edges in buildGraph

- [x] 1.1 Add `edgeSource e /= edgeTarget e` to `buildGraph`'s `validEdges` filter in `src/Graphos/Domain/Graph/Core.hs`
- [x] 1.2 Update the `buildGraph` doc-comment to state that self-edges are dropped to keep `G_s` irreflexive (Phase 1 `SupportGraph`, `adj v v == False`; Lean seam `NoSelfLoops`)

Done on `main` in 42c827e (#85, AVI-1324): the predicate is at `src/Graphos/Domain/Graph/Core.hs:128`, the doc-comment at lines 108–116 and 157.

## 2. Regression tests

- [x] 2.1 Lone self-edge: node preserved, `degree 0`, not its own neighbour (undirected `buildGraph False`)
- [x] 2.2 Self-edge coexisting with a real edge: the real edge is kept, the self-edge is dropped
- [x] 2.3 Self-edge dropped in directed mode (`buildGraph True`)

Done in 42c827e (#85): `tests/Graphos/Domain/GraphSpec.hs:128` (lone self-edge, degree 0), `:138` (kept real edge), `:146` (directed mode).

## 3. Verify

- [x] 3.1 `cabal build --flag dev` with `-Werror` is clean
- [x] 3.2 `cabal test` is green
- [x] 3.3 `openspec validate` passes the delta spec

Verified 2026-12-11 with `scripts/mnemo/openspec-release.sh check fix-buildgraph-self-edges` at 6018c94: `cabal build --flag dev` and `cabal test` passed (graphos-ci), and `openspec validate fix-buildgraph-self-edges --strict` reports the change valid.
