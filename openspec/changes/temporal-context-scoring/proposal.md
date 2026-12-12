## Why

Issue #9: `select_context` ignores time. With `include_history=true`, a
conversation from six months ago weighs exactly as much as one from yesterday,
although the code it discussed has likely changed since. On `main` the only
timestamp in the graph is the conversation's capture time
(`setNodeExtraCapturedAt` in `conversationNodeToNode`, read back by
`nodeExtraCapturedAt`); no selection strategy reads it.

## What Changes

- Add a pure recency boost
  `max(minBoost, maxBoost * exp(-ln 2 * age_hours / halfLife_hours))`, applied
  as a multiplier to the relevance score of nodes that carry a capture
  timestamp.
- Nodes without a timestamp (all code nodes today) get a neutral factor of
  `1.0`, not the issue's `minBoost`: code nodes are not "old", and penalising
  them would push every code node below any conversation. Code-only selection
  is therefore unchanged.
- Accept both the ISO 8601 form and the compact `YYYY-MM-DDTHHMMSSZ` form that
  `add_conversation` writes today; an unparsable timestamp counts as undated.
- New `temporal` section in `graphos.yaml`: `half_life_days` (7), `max_boost`
  (2.0), `min_boost` (0.1).
- The issue's decay table does not match its formula; the spec uses the values
  the formula gives (1 day ≈ 1.81, 30 days ≈ 0.10).

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `context-selection`: adds the recency-weighting requirement for history-aware
  selection.

## Impact

- New `src/Graphos/UseCase/Temporal.hs` (pure boost and timestamp parsing).
- `src/Graphos/UseCase/SelectContext.hs`: strategies take a "now" and a
  `TemporalConfig`, and multiply dated nodes' relevance by the boost.
- `src/Graphos/Domain/Config*`: `TemporalConfig` and parsing.
- `src/Graphos/Infrastructure/Server/MCP.hs`: reads the clock once per
  `select_context` call and passes it in.
- Used by `conversation-reverse-index` for its discussed-node boost.
- **No runtime effect on its own.** On `main` nothing calls `conversationNodeToNode` in production: the MCP server loads disk conversations into community 0 but never inserts them as graph nodes, and selection drops ids that are missing from the graph. Until conversations become graph nodes (`mcp-mutable-graph-state`), every node selected at runtime is undated and gets a factor of 1.0. This change ships the scoring, the config and the wiring, and it takes effect once dated nodes exist in the loaded graph.
