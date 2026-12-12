# haskell-call-edges — working notes

## 1.1 `function-call-graph` on `main`

Merged (#303) and archived as `openspec/changes/archive/2026-12-11-function-call-graph/`.

- Record type: `PendingCall` in `src/Graphos/Domain/Types/Graph.hs`
  (`pcCaller`, `pcImportTarget`, `pcCallee`), carried by
  `extractionPendingCalls`, merged by `mergeExtractions`, cached with the
  extraction (`cePendingCalls`).
- Build pass: `resolvePendingCalls` in `src/Graphos/UseCase/CallResolution.hs`,
  run by `resolveCorpus` (`src/Graphos/UseCase/Pipeline/Core.hs`) after the
  corpus import resolution, in the full and the incremental pipelines.

The tree-sitter records point at an edge the extractor already emitted
(`caller->call:<module>`) and retarget it. A Haskell record has no edge yet,
so the record gained one field, `pcCandidates :: [NodeId]` (JSON
`candidates`, omitted when empty, so tree-sitter records and caches are
unchanged). Design D4 asked for "one record per candidate, tagged with the size
of the candidate set"; a count alone cannot tell apart two records of the same
caller and name that come from different imports (`get` and `S.get`), so a
Haskell record carries the whole candidate list instead, one record per
(caller, name, qualifier). The pass adds the edge when exactly one candidate
module's file declares the name, once; otherwise it drops the record
(`crsInferred` / `crsDropped` in `CallResolutionStats`, printed on the build
log line "Cross-file call resolution").

## 1.2 Baseline (`main` at `90fa298`, graphos 0.3.5)

Command, on a `git archive` export of `main` (so the before and after graphs
see the same files):

```
graphos . -o <out> --granularity function --no-viz --no-cluster --fresh
python3 scripts/haskell_call_sample.py <out>/graph.json . --stats
```

| | Nodes | Edges | `calls` edges | `calls` edges on Haskell nodes |
|---|---|---|---|---|
| before | 25,378 | 30,014 | 37 | 0 |

The proposal's 134,000 edges included semantic edges, which `--no-cluster`
does not compute; the edge set compared in 4.2 is the one above.

## 1.3 Precision sample

`scripts/haskell_call_sample.py GRAPH ROOT [--seed 297] [--size 50]` draws 50
Haskell `calls` edges (callers whose source file is `.hs`/`.lhs`) with a fixed
seed and prints callee, caller range and caller body. `--stats` prints the
counts only.

## 1.4 Specs

`tests/Graphos/UseCase/Extract/HaskellCallsSpec.hs` (29 examples, `--match
haskell-call-edges`), on inline snippets and `test-corpus/haskell-calls/`
(`App.hs`, `Ambiguous.hs`, `Config.hs`, `Cache.hs`, `Kv/Store.hs`). The ten
scenarios of the spec map to: same-file (3: call, repeated, recursion), not a
call (2: comment/string, signature), cross-file (4: unqualified, qualified
alias, ambiguous, outside corpus), nodes unchanged (1). The fixture keeps
`Kv/Store.hs` in its own directory: two files of one directory that declare
the same name share a node id (design M3), so `Store.get` and `Cache.get`
side by side would be one node. The specs were written with the code, not
before it.

## 4.1 Build and tests

`cabal build all` (with `flags: +dev`, so `-Werror`): no warning. `cabal test
graphos-test`: `2418 examples, 0 failures, 5 pending` (375 s).
`--match haskell-call-edges` selected 29 examples, 0 failures. After the
review additions (regression group below): 32 examples, 0 failures.

## 4.2 Rebuild of this repository

Same command and export as 1.2, with this change:

| | Nodes | Edges | Haskell `calls` | same file | cross file | Build |
|---|---|---|---|---|---|---|
| before | 25,378 | 30,014 | 0 | 0 | 0 | 12.2 s |
| after | 25,378 | 35,824 | 5,810 | 3,159 | 2,651 | 9.7 s |

- Node sets: identical (the `nodes` objects of the two `graph.json` compare
  equal).
- Every edge of 1.2 is present and unchanged; the 5,810 new edges are all
  `calls`.
- Build log: 2,057 name-matched records resolved, 21,091 dropped (no
  candidate module declares the name: local variables, names of external
  modules).

Cost on a larger Haskell corpus (`haskell-libs`, 347 `.hs` files, 17,548
nodes): 18,449 → 23,252 edges (4,803 Haskell `calls`: 3,451 same file, 1,352
cross file), node count unchanged, build time unchanged (about 9 s both).

## 4.3 Precision

Sample of 1.3 on the graph of 4.2 (seed 297), labelled by reading each
caller's body: **49 / 50 correct (98 %)**, target ≥ 90 %, so the binder
exclusion of the design's Risks is not implemented.

- The one false edge: `inferCodeDocEdges -> codeNodes`
  (`src/Graphos/UseCase/Infer.hs`): the body binds `codeNodes` in a `let`,
  and the file imports `Graphos.UseCase.Infer.Document` (no list), which
  declares a top-level `codeNodes`. This is the shadowing risk of the design.
- 9 of the 49 correct edges start at a `spec` node: every `*Spec.hs` of one
  directory declares `spec`, so they share one node id (M3) and that node's
  range is one file's. Each of those calls exists in one of the files of that
  directory (`ImportResolutionSpec`, `SpecCheckSpec`, `BoundedSpec`,
  `ParserSpec`, `ContextSpec`, `InferDocumentSpec`, `MQSpec`, `ImportsSpec`,
  `SessionSpec`), but `graphos source spec` shows another file's body. This
  is the existing id scheme, which this change does not alter.

## 4.4 `callers` / `callees` on this repository

```
$ graphos callers extractViaTreeSitterFFI --graph <out>/graph.json
callers of extractViaTreeSitterFFI: 3
  1  countExtractedNodes (Function)  ./src/Graphos/UseCase/Extract/Core.hs:1054-1071  [0.8]
  1  extractAll (Function)  ./src/Graphos/UseCase/Extract/Core.hs:85-499  [0.8]
  1  extractChangedFiles (Function)  ./src/Graphos/UseCase/Extract/Core.hs:953-1029  [0.8]

$ graphos callees extractHaskellStub --graph <out>/graph.json
callees of extractHaskellStub: 2
  1  haskellStubEdges (Function)  ./src/Graphos/UseCase/Extract/Haskell.hs:154-176  [0.8]
  1  haskellStubNodesIO (Function)  ./src/Graphos/UseCase/Extract/Haskell.hs:70-74  [0.8]
```

Checked against the bodies (`graphos source` and the file ranges): the three
callers are the three call sites of `extractViaTreeSitterFFI` in the
repository (`Core.hs` lines 245, 967, 1059). `extractHaskellStub` (on `main`)
calls `haskellStubNodesIO` and `haskellStubEdges`; its other names are
`catch`, `readFile`, `pure`, `extractionFromLists` (re-exported by
`Graphos.Domain.Types`, not declared there) and `makeStubNode` (imported from
`Graphos.Domain.Graph`, which re-exports it): re-exports are not followed, so
no edge, as the spec requires for a module that does not declare the name.

## Known limitation: one node per name and directory

Declaration node ids are `<directory hash>_<name>` (design M3, unchanged
here), so two files of one directory that declare the same top-level name
share one node, whose range and file are those of one of them. This
repository has 91 such (directory, name) pairs; every `*Spec.hs` of a
directory declares `spec`, so all of them are one `spec` node. A same-file
edge from or to such a name lands on that shared node, which can carry the
other file's range: `graphos source` then shows a body that does not hold
the call (9 of the 50 sampled edges in 4.3).

Cross-file resolution is not affected: the build pass looks definitions up
by (file, name), so a call resolves only to a declaration whose node carries
the candidate module's file, and is dropped, not misdirected, when the
shared node carries the other file.

## Review additions

`describe "regressions: tree-sitter records, legacy JSON, incremental builds"`
in `HaskellCallsSpec.hs`:

- a mixed corpus (two TypeScript files with one resolved record and one kept
  on its module edge, plus the Haskell fixture): the TypeScript `calls`
  edges and the `crsResolved` / `crsKept` counts equal those of the
  TypeScript files alone;
- a `PendingCall` JSON without `candidates` decodes to an empty list, and an
  empty list is not written;
- `incrementalCorpus` + `resolveCorpus` give the `calls` edges of the full
  build, whichever fixture file changed.

`crsInferred` now counts distinct edges added (`get` and `S.get` that hit
one definition count once), and the incremental log line also prints
`crsDropped`.
