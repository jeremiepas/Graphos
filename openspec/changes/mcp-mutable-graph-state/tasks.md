## 1. Pure state model (Domain/UseCase)

- [ ] 1.1 Define the conversation overlay type and a pure `addConversationToState` in `UseCase.Conversation` (reusing `conversationNodeToNode` and `chatEdgesForConversation`); check: unit test shows the overlay gains the node, its one-way edges and community 0 membership while the code graph is untouched
- [ ] 1.2 Add a pure history-view builder (code graph plus overlay); check: QuickCheck property that removing the overlay's nodes and edges from the view gives back the code graph
- [ ] 1.3 Add a pure `refreshDerived` that rebuilds index, FGL cache and analysis from a graph and prunes deleted ids from the community map; check: unit test where a deleted node is absent from the index and from every community

## 2. Server state (Infrastructure)

- [ ] 2.1 Replace `IORef McpState` and the captured `idx`/`cfg`/`commMap`/`analysis` arguments with one `TVar McpState` plus a write lock; check: `cabal build --flag dev` passes and the existing `MCPQuerySpec` cases still pass
- [ ] 2.2 Make every read handler take one state snapshot per request; check: grep shows no handler reading the `TVar` more than once
- [ ] 2.3 Route `cypher_mutate` through the write path (evaluate, `refreshDerived`, publish); check: tests for the scenarios "Index-backed tools see a Cypher mutation", "Deleted node disappears from every tool" and "Failed mutation leaves state unchanged"
- [ ] 2.4 Route `add_conversation` through the write path (write file, then publish overlay) and report `in_chat_community` from the new state; check: test for "New conversation visible in the same session"
- [ ] 2.5 Make `select_context include_history=true` and `conversation_history` read the history view; check: tests for "New conversation reachable by select_context with history" and "Code structure unchanged by conversations"

## 3. Integration

- [ ] 3.1 Add a concurrency test that runs readers in parallel with a stream of mutations and asserts each read sees a state whose index matches its graph; check: passes 100 iterations under `cabal test graphos-test`
- [ ] 3.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate mcp-mutable-graph-state --strict`; check: both pass
