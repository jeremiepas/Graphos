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
  adds the edge to the definition for every record that resolves, removes the
  module edge only when every record on it resolves, then drops the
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

## 5.4 solario-core against an LSP reference

Corpus: solario-core at `9f45bb2f5` (186,352 nodes; 7,147 `.ts`/`.tsx` files), the
project's own `graphos.yaml` and `.graphosignore`, at `function` granularity:
`graphos . -o <out> --directed --no-cluster --no-viz --fresh --no-semantic-edges
--no-observability --granularity function`.

| | `main` (0.3.2) | this change, nested calls excluded | this change (D5 + review fixes) |
|---|---|---|---|
| Nodes | 186,352 | 186,352 (identical id set) | 186,352 (identical id set) |
| `imports` edges | 38,831 | 38,831 | 38,831 |
| `calls` edges | 15 | 37,686 | 64,005 |
| … ending on a function or method node | — | 76.5 % | 79.8 % |
| … ending on a module node | — | 1.9 % | 1.6 % |
| … ending on an `External` node (outside the corpus) | — | 7.0 % | 6.5 % |
| Build time | 87 s | 116 s | 89 s |

(The build times were taken while an LSP build of the same tree ran on the machine.
The review of PR #303 found that partly resolvable edges stayed on the module and that
Java/PHP receiver calls were skipped; with those fixed (task 3.4, D5), 1,019 more
edges end on their definition. Recall against the LSP sub-tree builds is unchanged.)

**Reference.** LSP builds (`mode: lsp`, `call_hierarchy: on`,
`call_hierarchy_max_symbols: 0`, `initialization_options: { maxTsServerMemory: 16384 }`)
of `src/api` (27 files) and `src/infrastructure` (277 files). Their `calls` edges are
mapped onto the tree-sitter node ids by file, name and nearest line (the two modes name
nodes differently). A sub-tree LSP build only keeps edges whose two ends are inside the
sub-tree, so the comparison counts LSP edges whose callee is in the sub-tree, and the
tree-sitter edges absent from the LSP build are checked against the caller's source
text instead. Script: `compare_calls.py` (kept outside the repository with the
solario-core outputs).

| Sub-tree | LSP edges | Recall, nested calls excluded | Recall, D5 | Misses left (D5) |
|---|---|---|---|---|
| `src/api` | 98 | 0.63 (62) | 1.00 (98) | 0 |
| `src/infrastructure` | 1,862 | 0.68 (1,272) | 0.92 (1,703) | 159 |

D5 recovers 36 of the 36 misses on `src/api` and 431 of the 590 on
`src/infrastructure`: calls inside another call's arguments or receiver
(`Schema.parse({ x: toPublicDispatchBlock(b) })`, `addedLines(d).map(…)`).

The 159 misses left on `src/infrastructure`: 114 have an Interface, Class or Property
node at one end — tsserver names the caller after an object literal or a typed
constant, and the name mapping lands on the type of the same name, so most are
mapping noise, not missed calls; 28 are function or method to function or method;
1 is a member call (`this.m()`); 5 go through a re-export.

Tree-sitter edges absent from the LSP build of `src/infrastructure` (D5): 2,133, of
which 2,064 (96.8 %) have the call written in the caller's source (callers outside the
sub-tree, which a sub-tree LSP build drops), 38 (1.8 %) match only a member call
`x.name()` — a same-named method of another type, a wrong target — and 31 (1.5 %) have
no call text in the caller.

The full-repository LSP comparison (all 7,147 files in one tsserver session, about
3 h) was still running when this change merged; its result is posted on #297.
