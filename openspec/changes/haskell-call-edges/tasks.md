## 1. Baseline and check criteria (before any code)

- [ ] 1.1 Confirm `function-call-graph` is merged on `main` and read the pending call record shape and the Build pass it added. Check: the record type and the pass are named in the change's `README.md`; if the change is not merged, stop and say so.
- [ ] 1.2 Record the baseline in the change's `README.md`: node count, edge count, and `calls` edges on Haskell nodes for this repository at `--granularity function`, with the command. Check: Haskell `calls` edges = 0, or the difference is stated.
- [ ] 1.3 Define the precision sample: a script that draws 50 Haskell `calls` edges at random (fixed seed) from a built graph and prints caller body and callee for manual labelling. Check: it runs on a graph and prints 50 rows.
- [ ] 1.4 Write the failing specs: the ten scenarios of `specs/haskell-call-graph/spec.md` on inline Haskell snippets and a two-module fixture under `test-corpus/haskell-calls/`. Check: `cabal test` lists them, red or pending.

## 2. Bodies and same-file edges

- [ ] 2.1 Extend the line classifier output with a body token list per declaration: signature head dropped, comments and string and character literals removed, identifiers with their qualifier. Check: token specs on comments, strings, block comments and qualified names pass.
- [ ] 2.2 Emit same-file `calls` edges (confidence 0.8, one per pair, no self edge) from function declarations to lower-case names declared in the file. Check: same-file, repeated-call, recursion, comment/string and signature scenarios pass.
- [ ] 2.3 Bump `haskellDeclsVersion` so cached Haskell extractions are not reused. Check: the fingerprint spec passes with the new version.

## 3. Imports and cross-file edges

- [ ] 3.1 Extend `parseHaskellImports` to return module, qualified flag, alias, import list and hiding list; keep the module-name list the existing import edges use. Check: import parsing specs pass; existing `imports` edges are unchanged on the fixture.
- [ ] 3.2 Write pending call records for names not declared in the file, filtered by D4, tagged with the candidate count. Check: the records of the fixture match the expected list in the spec file.
- [ ] 3.3 Teach the Build pass of `function-call-graph` to keep a Haskell record only when exactly one candidate module declares the name. Check: unqualified, qualified-alias, ambiguous and outside-corpus scenarios pass on the built fixture graph.

## 4. Verification and close-out

- [ ] 4.1 `cabal build --flag dev` and `cabal test` pass. Check: test summary line in `README.md`.
- [ ] 4.2 Rebuild the graph of this repository. Record Haskell `calls` edges (same file, cross file), the node set and the edges of 1.2. Check: node sets equal; every edge of 1.2 still present.
- [ ] 4.3 Label the 50-edge sample of 1.3 and record the precision. Check: precision ≥ 90 %, or the binder exclusion of design Risks is implemented and the sample re-run.
- [ ] 4.4 Run `graphos callers extractViaTreeSitterFFI` and `graphos callees extractHaskellStub` on that graph. Check: the output lists Haskell functions, each verified by reading its body with `graphos source`.
- [ ] 4.5 Add the `CHANGELOG.md` entry and comment on #297 with the measured outcome. Check: entry present under Unreleased; the issue links the pull request.
