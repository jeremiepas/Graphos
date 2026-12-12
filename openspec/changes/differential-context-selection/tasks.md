## 1. Differential strategy (UseCase)

- [x] 1.1 Write failing tests for "Empty known set", "Known nodes removed" and "Strategy marker"
- [x] 1.2 Implement the differential wrapper over `selectContextWithHistory` (`selectContextDifferential`; the server subtracts after its prepared `selectContextClassifiedWith`, design D4a) returning the reduced context and the removed nodes grouped by community; check: tests from 1.1 pass and a QuickCheck property that the result is a subset of the normal selection
- [x] 1.3 Add the reference line to `FormatContext` for differential results; check: golden test of the formatted output

## 2. Server state (Infrastructure)

- [x] 2.1 Add the sent set to the live server state (`McpServer.msSent`, beside the `LiveGraph` state, design D4a), updated after every completed `select_context` call and pruned on every state publish; check: unit test on the state update functions
- [x] 2.2 Accept `differential` and `reset`, return `omitted_known` and `strategy`, and update the tool description; check: MCP tests for "Repeated question in differential mode", "Follow-up question returns a smaller context" and "Reset restores a full context"
- [x] 2.3 Check deletion pruning end to end; check: MCP test for "Deleted node is not reported as known" (and "Changed node is sent again")

## 3. Verification

- [x] 3.1 Run `devenv shell -- cabal test graphos-test` and `openspec validate differential-context-selection --strict`; check: both pass
