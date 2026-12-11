## 1. Check criteria first

- [ ] 1.1 Add the converter specs of the `extraction` and `call-graph` deltas to `tests/Graphos/Infrastructure/Extract/TreeSitter/ConvertSpec.hs` (module-level call → module node; `const h1 = (x) => verdict(x)` and `export const handler = async () => …` → binding node; module-level callback → module node; no edge from a `Function:anonymous` node at `fine`), at `function` and `fine` granularity; verify `cabal test` fails on exactly these cases
- [ ] 1.2 Add Domain specs for D4 (a `contains` and a `calls` edge on the same pair keep `contains` with `extra.also_relations = ["calls"]`; an edge with no collapse has no key; the record survives a `graph.json` write and load); verify `cabal test` fails on them
- [ ] 1.3 Add query specs: `callers verdict` lists the module over an absorbed call, and a graph whose only call is absorbed does not report `no_call_edges`; verify `cabal test` fails on them

## 2. Edge source (Infrastructure, D1–D3)

- [ ] 2.1 In `callEdgeTriples`, make a named binding whose value is a nameless function of design M7 the source for the calls inside that value, and keep nameless functions transparent; verify the 1.1 binding and anonymous-callback specs pass and the existing `call-graph` and `extraction` converter specs still pass
- [ ] 2.2 Confirm module-level calls keep the module node as source at both granularities (no change expected after 2.1); verify the 1.1 module-level spec passes at extraction level
- [ ] 2.3 Bump `callEdgesVersion` to `3` in `UseCase/Extract/Core.hs`; verify the cache-key spec (or a new assertion) sees the new version

## 3. Absorbed calls in the built graph (Domain, D4)

- [ ] 3.1 Make `keepStronger` add the dropped edge's relation to the kept edge's `extra.also_relations` when the kept edge is not `calls` and the dropped one is, in `buildGraphWithStats` and in the merge path that also collapses by pair; verify the 1.2 specs pass and `duplicateKeyDrops` counts are unchanged
- [ ] 3.2 Check that `graph.json` export and `UseCase/Load.hs` round-trip the record; verify the 1.2 round-trip spec passes

## 4. Queries (UseCase)

- [ ] 4.1 Treat an edge whose `extra.also_relations` holds `calls` as a call edge in the `callers` / `callees` traversal and in the "no call edges" check of `UseCase/Query.hs`; verify the 1.3 specs and the existing `callers` / `callees` specs pass
- [ ] 4.2 Mention absorbed calls in the help text of `callers` / `callees`; verify `graphos callers --help` shows it

## 5. Verification

- [ ] 5.1 Run `cabal build --flag dev` and `cabal test`; verify both are green
- [ ] 5.2 Rebuild the one-file and two-file fixtures of design M1/M2 with the built binary; verify `graphos callers verdict` lists `a.ts`, `h1` and `handler` for the one-file case and `b.ts`, `h1` for the two-file case
- [ ] 5.3 Build solario-core at `function` granularity before and after; record in `notes.md` the node count (must be equal), the number of `calls` edges whose source is a `Variable` node, and the number of edges carrying `also_relations`
