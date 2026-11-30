# function-call-graph — working notes

## 1.1 Fixture

`test-corpus/ts-calls/` — `a.ts` declares `helper` and `verdict` (`verdict`
calls `helper`); `b.ts` imports `verdict` from `./a.js` and calls it from the
function `wrap` and the method `K.run`. Expected call pairs, listed at the top
of `tests/Graphos/UseCase/CallGraphSpec.hs`:

| Caller | Callee | Kind |
|---|---|---|
| `verdict` | `helper` | same file |
| `wrap` | `verdict` | cross file, imported |
| `K.run` | `verdict` | cross file, imported, from a method |

## 1.2 Baseline (graphos 0.3.2, `main` at `68397b8`)

Command: `graphos <dir> -o <out> --granularity <g> --no-viz --fresh`.

Fixture `test-corpus/ts-calls`:

| Granularity | Nodes | Edges | `calls` edges | What they are |
|---|---|---|---|---|
| `function` | 8 | 7 | 0 | — |
| `fine` | 12 | 15 | 3 | `verdict → helper`; `wrap → a.ts` and `run → a.ts` (module node) |

This matches M1 and M2 of the design.

Real repository: `gpu-mig-presentation` at `4c42bd8` (TypeScript, JavaScript,
Python; 7,286 nodes), at `function` granularity:

| Nodes | Edges | `calls` edges | ending on a function or method | Build time | Communities | Modularity |
|---|---|---|---|---|---|---|
| 7,286 | 11,494 | 2 | 2 | 4.4–5.3 s | 1,011 | 0.6707 |

## 1.3 `extraction-semantic-enrichment`

Not archived (`openspec/changes/extraction-semantic-enrichment/`, 27 of 28 tasks
done). The main `extraction` spec holds the "Tree-Sitter emits `calls` edges"
requirement for `call_expression` / `new_expression` only, not the per-language
call node types. This change must archive after it.

## 3.1 Pending call records and the build-stage pass

- **Record** (`Domain/Types/Graph.hs`): `PendingCall { pcCaller, pcImportTarget,
  pcCallee }`, carried by the new `Extraction` field `extractionPendingCalls`.
  `mergeExtractions` concatenates it; the extraction cache stores it
  (`pending_calls`, `Infrastructure/FileSystem/Cache.hs`); `Extraction`'s own
  JSON and `graph.json` never carry it.
- **Extractor** (`Infrastructure/Extract/TreeSitter/Convert.hs`):
  `callEdgeTriples` (was `callEdgePairs`) walks through opaque bodies and, for a
  callee bound by an import, returns its name in the imported file
  (`importNamePairs`: `verdict as v` → `(v, verdict)`); `tsNodesToExtraction`
  writes one record per distinct (caller, import target, name).
- **Pass** (`UseCase/CallResolution.hs`, `resolvePendingCalls`): runs in
  `UseCase/Pipeline/Core.hs` right after `resolveCorpusImports`, because that pass
  rewrites placeholder import targets to corpus module nodes while keeping the
  edge id. The pass looks the edge `caller->call:target` up by id, reads the
  module node it now ends on, and retargets the edge to the single definition
  node of that file with the callee's label (kinds in `definitionKinds`). It
  replaces an edge only when every record on it resolves, then drops the
  records.
- **Not covered**: the `--watch` / `--update` batch path runs neither corpus
  import resolution nor this pass, so calls extracted there keep the module
  target until the next full build.

## 5.1 Tests

`cabal build all --flag dev` clean, no warning. `cabal test graphos-test`:
`2062 examples, 0 failures, 5 pending` (307 s).

Task 1.4 asked for the specs to be written and run red before the code. They
were written alongside the code instead (the spec module uses the new
`resolvePendingCalls` and `callQuery`, so it does not compile on the baseline);
the baseline numbers of 1.2 are the red evidence for D1 and D2.

## 5.2 After (same commands)

Fixture `test-corpus/ts-calls`:

| Granularity | Nodes | Edges | `calls` edges |
|---|---|---|---|
| `function` | 8 (same ids) | 11 | 3: `verdict → helper`, `wrap → verdict`, `run → verdict` |
| `fine` | 12 | 16 | 3: the same three |

`gpu-mig-presentation` at `4c42bd8`, `function` granularity:

| | Before | After |
|---|---|---|
| Nodes | 7,286 | 7,286 (identical id set) |
| Edges | 11,494 | 12,862 |
| `calls` edges | 2 | 1,209 |
| … ending on a function or method node | 2 | 918 (76 %) |
| … ending on a class (`new X()`) | 0 | 152 |
| … cross-file, ending on a module node | 0 | 83 |
| Build time (two runs) | 5.3 s, 4.4 s | 4.7 s, 4.7 s |
| Communities | 1,011 | 941 |
| Modularity (Leiden) | 0.6707 | 0.6312 |

Every edge of the baseline is still present except 9 `inferred` edges, which the
semantic edge inference derives from the clustered graph (170 others are added).
The 83 cross-file calls left on a module node all come from minified Slidev
bundles (`dist-slides/assets/*.js`) whose imports are aliases of re-exports
(`import { x as c }` of a name the target file only re-exports); re-export
chains are out of scope (design Non-Goals), and the pass keeps the module target
as the spec requires.
