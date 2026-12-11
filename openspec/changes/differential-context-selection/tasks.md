## 1. Differential strategy (UseCase)

- [ ] 1.1 Write failing tests for "Empty known set", "Known nodes removed" and "Strategy marker"
- [ ] 1.2 Implement the differential wrapper over `selectContextWithHistory` returning the reduced context and the removed nodes grouped by community; check: tests from 1.1 pass and a QuickCheck property that the result is a subset of the normal selection
- [ ] 1.3 Add the reference line to `FormatContext` for differential results; check: golden test of the formatted output

## 2. Server state (Infrastructure)

- [ ] 2.1 Add the sent set to the live state, updated after every `select_context` call and pruned by the structural-mutation path; check: unit test on the state update functions
- [ ] 2.2 Accept `differential` and `reset`, return `omitted_known` and `strategy`, and update the tool description; check: MCP tests for "Repeated question in differential mode", "Follow-up question returns a smaller context" and "Reset restores a full context"
- [ ] 2.3 Check deletion pruning end to end; check: MCP test for "Deleted node is not reported as known"

## 3. Verification

- [ ] 3.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate differential-context-selection --strict`; check: both pass
