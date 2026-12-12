## Context

See proposal.md for the motivation. On `main`, `UseCase.SelectContext` ranks by
`relevanceScore` (weighted BFS) and `matchScore` (community-aware and path
strategies); neither sees time. Conversation nodes get a capture timestamp in
their node extras; `add_conversation` writes it as `%Y-%m-%dT%H%M%SZ` (no
colons), while the documented file example uses full ISO 8601.

Agent memory is also handled by the separate mnemo tool; recency weighting stays
in Graphos because it changes how Graphos' own `select_context` ranks the
conversation nodes it mixes with code nodes.

## Goals / Non-Goals

**Goals:**

- Deterministic, pure recency weighting with an injected reference time.
- No change to code-only selection.

**Non-Goals:**

- Timestamps on code nodes (for example from git history). If those appear
  later, the same boost applies to them automatically.
- Changing `conversation_history` ordering, which the `mcp-server` capability
  already fixes as newest first.

## Decisions

### D1 — Pure function in UseCase, clock in Infrastructure

`UseCase.Temporal` exports the boost and the timestamp parser. The MCP handler
reads `getCurrentTime` once per call and passes it down. Alternative: read the
clock inside selection — rejected, it would make `selectContext` impure and
untestable. Alternative: put the boost in Domain — acceptable but
`UseCase.Temporal` matches the issue and sits next to its only caller.

### D2 — Multiplicative boost on relevance

| Option | Verdict |
| --- | --- |
| Multiply the existing relevance score | **Chosen**: keeps zero-relevance nodes at zero, so recency never pulls in an unrelated conversation |
| Add the boost to the score | Rejected: a recent but irrelevant conversation would outrank relevant code |
| Filter out conversations older than N days | Rejected: a hard cut loses rare but relevant history |

### D3 — Undated nodes get 1.0, not `minBoost`

The issue proposes `minBoost` for nodes without timestamps. Since every code
node is undated, that would scale all code relevance by 0.1 when history is
included, so any conversation of moderate age would outrank all code.
Alternative: apply recency only inside community 0 — equivalent today, but
needlessly special-cases a community instead of the presence of a timestamp.

### D4 — Corrected decay table

With `halfLife = 7 days` and `maxBoost = 2.0`, the formula gives 1.99 at 1 hour,
1.81 at 1 day, 1.00 at 7 days, 0.103 at 30 days and 0.005 at 60 days (clamped to
0.1). The issue's 1.91 and 0.17 do not follow from its own formula; the spec
uses the formula's values.

### D5 — Configuration (Domain)

`TemporalConfig` with the three fields, parsed from `temporal` in
`graphos.yaml`, validated (`half_life_days > 0`, `0 <= min_boost <=
max_boost`); an invalid section fails config validation like other sections.

### D6 — Reported match score

The relevance-weighted BFS strategy reports `scMatchScore` as the sum of its top three weighted relevance scores, because it ranks by that weighted value. The community-aware and path-based strategies keep the raw match-score sum, so for them only the ranking is weighted.

## Risks / Trade-offs

- [Only this session's conversations are dated graph nodes] → since `mcp-mutable-graph-state`, conversations recorded with `add_conversation` are nodes of the history view, which `select_context` reads with `include_history=true`, so they are weighted. Conversations from earlier sessions are loaded from disk into community 0 but are not graph nodes yet, so they are not weighted (follow-up).

- [Compact and ISO timestamps coexist on disk] → the parser accepts both; a
  property test generates both forms.
- [Boost interacts with the node budget: old but relevant conversations may be
  cut] → that is the intended trade-off; `half_life_days` is configurable.
- [Strategy signatures change] → the only production caller is the MCP
  `select_context` handler; tests pass a fixed reference time.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with unit tests for the decay values, a QuickCheck monotonicity
property, and selection tests with a fixed reference time.
