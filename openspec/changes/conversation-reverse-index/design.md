## Context

See proposal.md for the motivation. After `mcp-mutable-graph-state`, the live
state holds a conversation overlay (conversation records, their one-way edges,
community 0 membership) beside the code graph; `mcp-conversation-persistence`
fills it at startup; `temporal-context-scoring` provides the pure recency boost
and the reference time passed into selection.

Agent memory is also handled by the separate mnemo tool; this index stays in
Graphos' MCP server because it maps Graphos' code node ids to the conversations
that cite them, which only the process holding both can maintain.

## Goals / Non-Goals

**Goals:**

- Node → conversations lookup proportional to the answer size.
- A bounded, opt-in (history-aware) relevance signal from past discussion.

**Non-Goals:**

- Back-edges in the code graph (they would change degrees, god nodes and
  bridges).
- Showing conversations in `get_node` or `get_neighbors` output.
- Conversation-to-conversation links (`FollowUpFrom`).

## Decisions

### D1 — Explicit reverse map in the overlay (UseCase)

| Option | Verdict |
| --- | --- |
| `Map NodeId (Set ConversationId)` stored in the overlay, updated by the same pure function that adds a conversation | **Chosen**: one source of truth per state value, O(k log n) per add |
| Derive from the history view's backward adjacency on each request | Rejected: correct but couples the lookup to the history view's rebuild, and filtering conversation sources out of mixed adjacency is easy to get wrong |
| Add reverse edges to the code graph | Rejected: violates the community 0 non-polluting contract |

A QuickCheck property states the map equals the inversion of every
conversation's referenced nodes.

### D2 — Boost multiplies relevance, history-aware only

Multiplying keeps irrelevant nodes at zero, like the recency boost. Applying it
only with `include_history=true` keeps default `select_context` a pure function
of the code graph, so existing regression fixtures
(`ContextNoiseRegressionSpec`) are unaffected. Alternative: always apply —
rejected, results would drift with conversation volume for clients that never
asked for history.

### D3 — Recency-weighted sum with a cap

Summing recency boosts lets several recent discussions count more than one old
one; the cap stops a heavily discussed node from dominating every query.
Alternatives: plain conversation count (ignores age, which #9 exists to
capture), or log of count (no age either).

### D4 — `node_id` on `conversation_history`, not a new tool

The lookup returns the same conversation shape as `conversation_history`;
a parameter keeps the tool list stable. Alternative: a new
`conversations_for_node` tool — rejected as a near-duplicate.

## Risks / Trade-offs

- [Feedback loop: boosted nodes get discussed more and boosted again] → the
  cap and the recency decay bound it.
- [Dangling references after re-extraction] → #6 drops edges to missing nodes
  at restore, and the index is built from the same filtered references.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with the inversion property, the MCP scenarios, and selection
tests at a fixed reference time.
