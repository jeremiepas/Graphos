## 1. Baseline and check criteria (before any code)

- [x] 1.1 Add the two-file TypeScript fixture of the proposal under `test-corpus/`, with the expected call pairs listed at the top of the spec that uses it. Check: fixture builds; the list has 3 pairs (`verdict → helper`, `wrap → verdict`, `K.run → verdict`). Done: `test-corpus/ts-calls/`; pairs listed in `tests/Graphos/UseCase/CallGraphSpec.hs` and `README.md`.
- [x] 1.2 Record the baseline in the change's `README.md`: node and edge counts of the fixture at `function` and `fine`, and of one real repository at `function`. Check: the table matches M1 and M2 of the design, or states the difference. Done: `README.md` §1.2 (fixture 8/0 and 12/3, matches M1 and M2; `gpu-mig-presentation` 7,286 nodes, 2 `calls` edges).
- [x] 1.3 Confirm the state of `extraction-semantic-enrichment`: archived or not, and whether the main `extraction` spec holds the per-language call node types. Check: one line in `README.md`; if it is not archived, note that this change must archive after it. Done: not archived; this change archives after it (`README.md` §1.3).
- [x] 1.4 Write the failing specs: converter (function-granularity edges, equal node ids, function/fine agreement), build stage (cross-file, renamed import, outside corpus, ambiguous), queries (callers, callees, depth, other relations ignored, ambiguous name, no call edges, empty result). Check: `cabal test` lists them, red or pending. Done, not red-first: the specs were written alongside the code (they use the new API); the baseline of 1.2 is the red evidence (`README.md` §5.1).

## 2. Call edges at function granularity

- [x] 2.1 Make `callEdgePairs` descend into opaque bodies while keeping the nearest emitted definition as the source. Check: converter specs pass; the node-id-equality spec passes. Done: `callEdgeTriples` in `Convert.hs`.
- [x] 2.2 Add one Java and one Python case to the converter specs. Check: each emits its same-file call edge at `function` granularity. Done.
- [x] 2.3 Change the extraction fingerprint so cached extractions from before the change are not reused. Check: a spec shows the fingerprint differs from the previous constant. Done: `callEdges=1` (`callEdgesVersion`).

- [x] 2.4 Emit calls nested in another call's arguments or receiver; skip only the `call` in the `method` field of a Ruby `method_call` (design D5). Bump `callEdgesVersion` to `2`. Check: the three `extraction` scenarios of the change's `specs/extraction/spec.md` pass in `ConvertSpec` (nested argument, chained receiver, wrapper counted once); the Ruby `method_call` spec still passes; `CacheSoundnessSpec` expects `2`. Done: `wrapped` replaces `inside` in `callEdgeTriples`; 2064 examples, 0 failures, 4 pending.

## 3. Cross-file callee resolution

- [x] 3.1 Read how the Build use case merges import targets, then fix the shape of the pending call record and where the pass runs; write it in `README.md`. Check: the note names the functions touched. Done: `README.md` §3.1.
- [x] 3.2 Record pending calls in the extractor for callees bound by an import, including the original name of a renamed import. Check: converter spec asserts the records for the fixture. Done.
- [x] 3.3 Resolve the records in the build stage and write the final edges. Check: the four build-stage scenarios pass; `graph.json` of the fixture has no pending-call data. Done: `UseCase/CallResolution.hs`, called from `UseCase/Pipeline/Core.hs`.

## 4. Queries

- [x] 4.1 Add the pure relation-and-direction traversal to `UseCase/Query.hs`. Check: query specs pass. Done: `relationTraversal`, `callQuery`.
- [x] 4.2 Add `callers` and `callees` to `CLI/Parser.hs` and `app/Main.hs` with the common query options, `--depth` and `--path`. Check: `--help` works on both; the uniform-flag spec of the query family covers them. Done.
- [x] 4.3 Implement the `no_call_edges` outcome for text and JSON. Check: both scenarios pass. Done.
- [x] 4.4 Add both commands to the command reference in `docs/`. Check: the docs drift guard passes. Done: `docs/reference/cli.md`; the command reference stays within 60 lines.

## 5. Verification and close-out

- [x] 5.1 `cabal build --flag dev` and `cabal test` pass. Check: test summary line in `README.md`. Done: 2062 examples, 0 failures, 5 pending.
- [x] 5.2 Rebuild the repository of 1.2 at `function` granularity. Record node count, `calls` edge count, share of `calls` edges ending on a function or method node, build time, community count and modularity, against 1.2. Check: node count is equal. Done: node count equal (identical id set), `README.md` §5.2.
- [x] 5.3 Add the `CHANGELOG.md` entry. Check: entry present under Unreleased. Done.
- [x] 3.4 An edge whose pending calls only partly resolve: add the edges of the resolved calls and keep the module edge for the others (spec "Calls into one file that partly resolve"). Bind only the local names of an import clause, so a same-file function named like the original name of a renamed import is not taken for the import. Check: two `CallGraphSpec` cases. Done (review of PR #303).
- [x] 5.4 Check against an LSP reference on a large TypeScript repository: build solario-core at `9f45bb2f5` at `function` granularity with this change, and compare its `calls` edges with the LSP build of the same commit (design, Verification strategy). Record in `README.md` §5.4: `calls` edge count, share ending on a function or method node, share left on a module node, build time, and against the LSP reference the edges in both, only in the LSP build (misses, split by cause: member call, re-export, other) and only in this build. Check: node count equal to the build without the change; the table is in `README.md`. Done: `README.md` §5.4, against the LSP builds of `src/api` and `src/infrastructure` at `9f45bb2f5` (recall 1.00 and 0.92); the single-session LSP build of the whole repository was still running at merge time, and its comparison goes to #297.
- [x] 5.5 Comment on #297, #78 and #164 with the measured outcome. Check: each links the pull request. Done: #297, #78, #164; follow-ups #304, #305.
