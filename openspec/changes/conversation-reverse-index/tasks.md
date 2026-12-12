## 1. Reverse index (UseCase)

- [x] 1.1 Write a failing QuickCheck property: after any sequence of conversation additions, the reverse map equals the inversion of every conversation's referenced nodes
- [x] 1.2 Add the reverse map to the overlay, maintain it in the add and restore paths, and export `conversationsForNode` (newest first); check: property from 1.1 passes

## 2. Configuration (Domain)

- [x] 2.1 Add `HistoryBoostConfig` (`weight` 0.25, `cap` 2.0) and parse `history_boost`; check: config tests for absent and explicit sections and rejection of `cap < 1`

## 3. Selection boost (UseCase)

- [x] 3.1 Apply `min(cap, 1 + weight * S)` to code node relevance when history is included, using the recency boost from `temporal-context-scoring`; check: tests for "Recently discussed node ranks higher" and "Boost capped"
- [x] 3.2 Assert history-excluded selection is unchanged; check: test for "No boost without history" and `ContextNoiseRegressionSpec` still passes

## 4. MCP tool (Infrastructure)

- [x] 4.1 Add `node_id` to `conversation_history` (query optional when present, error when both absent) and update the tool description; check: MCP tests for "Conversations that discussed a node", "Index follows add_conversation" and "Neither query nor node_id"
- [x] 4.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate conversation-reverse-index --strict`; check: both pass

## 5. Review fixes

- [x] 5.1 Community-aware selection never returns an empty selection for a match: a best match in no community is selected alone (engine and frozen reference); check: MCP tests selecting a re-created node and a `cypher_mutate`-created node, `SelectContextEquivalenceSpec` green
- [x] 5.2 Reject infinite `history_boost` values, document that an unparsable timestamp counts 1.0, pass the boost through `openMcpServerFromFile`; check: config tests, full suite, `openspec validate conversation-reverse-index --strict`
