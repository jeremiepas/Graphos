## 1. Baseline

- [x] 1.1 Confirm `declaration-symbol-shapes` and `tree-sitter-missing-grammars` are merged on `main` and work in a `feature/` worktree from `main` (devenv shell, `tests: True` in `cabal.project.local`); verify `cabal build` and `cabal test --test-options='-m Grammars'` pass before any change
- [x] 1.2 Build fmt, ugrep and tmux (clones under the session scratchpad `corpus/`) at function granularity with the current `main` binary and record, per corpus: nodes, edges, `calls` edges, headers with no node other than their module node (with their paths), wall time; verify the recorded header counts match fmt 1/26, ugrep 10/57, tmux 5/10

## 2. Extraction: declarations as nodes

- [x] 2.1 Extend `markCFileScope` (`Convert.hs`) to rename bare declarators of file-scope / namespace-scope `declaration`s: function declarator not under a parenthesised declarator → synthetic `c_function_declarator` (kind `Function`), other object declarators → the existing constant/variable types; record `extern` and `static` storage classes on the renamed node; verify with new `GrammarsSpec` cases for the spec scenarios "Prototype and extern declaration in a header", "Pointer-returning prototype" and "Reference and function-pointer declarators"
- [x] 2.2 Emit `extra.declaration = true` on prototypes and initialiser-less `extern` objects and `extra.linkage = "internal"` on `static` declarations; tentative definitions get neither mark and keep #353's `declared_type` with no `initializer_kind`; verify with `GrammarsSpec` cases "Tentative definition" and "Several declarators"
- [x] 2.3 Drop a declaration whose label the same file defines, and repeated prototypes after the first (D3); verify with "Forward declaration of a same-file function" and a test asserting no duplicate node id in a file with a prototype followed by its definition
- [x] 2.4 Keep the exclusions: misparsed declarations (attribute macro case), function bodies, struct/class member declarations, file granularity, `#define`; verify with "Prototype misread because of an attribute macro", "Local variable and member declarations excluded", "Macro-only header", and that every pre-existing #353 `GrammarsSpec` case still passes unchanged
- [x] 2.5 Verify node-id stability: a test extracting a fixture `.c`/`.h` pair before and after asserts every pre-existing node id is still emitted and `foo.c` / `foo.h` declarations and definitions of the same name have distinct ids

## 3. Declaration ↔ definition linking

- [x] 3.1 Add `linkDeclarations` (pure, `UseCase/CallResolution.hs`): index non-declaration, non-internal C/C++ nodes by (label, kind family) and add `definition -implements-> declaration` for a single candidate; return linked / unlinked / ambiguous counts; verify with unit tests for the scenarios of "C and C++ declarations link to their definition" (header/source, extern/tentative, library API, static excluded, ambiguous)
- [x] 3.2 Run `linkDeclarations` in `Pipeline/Core.hs` after import resolution and before `resolvePendingCalls`, and log its counts with the call-resolution stats; verify a pipeline test on a three-file C fixture produces the `implements` edge in `graph.json` and the counts in the build log

## 4. Call resolution through includes

- [x] 4.1 Add a scope to `PendingCall` (`ScopeImport | ScopeCandidates | ScopeIncludes`), keep its JSON round trip for cached extractions, and migrate the existing tree-sitter and Haskell producers; verify the existing call-resolution and Haskell call-edge specs pass unchanged
- [x] 4.2 In C/C++ files, record an unqualified callee that is neither import-bound nor same-file as a `ScopeIncludes` pending call with no extractor edge; verify an extractor test shows the record for `window_find_by_id` and none for `obj.f()`, `p->f()` or `ns::f()`
- [x] 4.3 Resolve `ScopeIncludes` records over the memoised per-file transitive closure of in-corpus `imports` edges between C/C++ module nodes, replacing linked declarations by their definition, edge only for a single survivor at confidence 0.8; verify with tests for every scenario of "Built graph resolves a C or C++ call through included headers" (definition elsewhere, transitive header, library declaration, system header, two headers with two definitions, inline header definition) and an include cycle `a.h` ↔ `b.h` terminating
- [x] 4.4 Retarget extractor `calls` edges that end on a linked declaration to its definition, keeping confidence and weight; verify with "Prototype in the calling source file" and "Unlinked prototype keeps the call"
- [x] 4.5 Verify `graphos callers window_find_by_id --json` on the tmux fixture/corpus lists callers from several `cmd-*.c` files at distance 1

## 5. Versioning and documentation

- [x] 5.1 Bump `callEdgesVersion` to `6` (`5` went to a concurrent change) and add `cDeclarations=1` to `extractionConfigFingerprint` with comments naming this change; verify the fingerprint test (or a new one) shows a cached C extraction from before the change is not reused
- [x] 5.2 Document `extra.declaration`, `extra.linkage`, the `implements` declaration link and include-scoped call resolution in `docs/reference/graph-json.md`, with a jq example listing unlinked declarations; verify the doc's examples run against the tmux `graph.json`

## 6. Corpus checks

- [x] 6.1 Rebuild fmt, ugrep and tmux with the change and record the same figures as 1.2 plus declaration nodes, `implements` edges, unlinked/ambiguous counts and resolved/unresolved include-scoped calls; verify the symbol-less header count drops on ugrep and tmux, and that every header still without symbols is a forwarding header (fmt `include/fmt/base.h`) or macro-only (e.g. tmux `compat/queue.h`, `compat/tree.h`), listing any exception with its cause
- [x] 6.2 Check graph-size and time impact: node growth on each corpus is accounted for by declaration nodes and tentative definitions (no other node added or removed), and build wall time on tmux is within 15 % of 1.2; record the numbers in the PR description
- [x] 6.3 Spot-check 20 random tmux `implements` edges and 20 include-resolved `calls` edges against the source; verify at most one wrong link and record the misses with their cause (overload, misparse, several programs)
- [x] 6.4 Check #362 exposure: assert no node id is emitted by two different source files in the three graphs (a `jq` group-by over ids and `source_file`); record any collision in #362 instead of fixing it here
- [x] 6.5 Run the full suite (`cabal test`, devenv shell) and `openspec validate c-declaration-prototypes --strict`; both pass

## 7. Delivery

- [x] 7.1 Open the implementation PR against `main` from `feature/<issue>-c-declaration-prototypes` with the corpus table of 6.1–6.4; archive this change only after `declaration-symbol-shapes` is archived (its MODIFIED requirement lives in that change until then), and verify `openspec archive c-declaration-prototypes` succeeds without "not found" — implementation PR #373 merged; archived in this PR after `declaration-symbol-shapes` (archived in #364)
