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

As implemented (the design predates the merged #346/#349/#352 code): the map
is `coReverse` in `ConversationOverlay`, maintained by
`addConversationToState` (a re-recorded id first drops its old references)
and `addConversationsToState` (startup restore). The LiveGraph also carries
`lgDiscussed`, the per-node capture times of the referencing conversations
(`discussedTimes`), built lazily by `addConversationLive` and
`restoreConversations` and kept by `refreshDerived`. The property runs over
random sequences of adds, restores and code-graph mutations.

### D2 — Boost multiplies relevance, history-aware only

As implemented: the boost is an argument of selection
(`DiscussedBoost`, passed to `selectContextClassifiedWith`), not part of the
prepared `SelectionContext` (#352). A prepared context therefore stays a
function of its graph, communities and analysis, and the
`SelectContextEquivalenceSpec` comparison of the live contexts against the
frozen reference is untouched. An undated conversation, or any conversation
under `NoRecency`, contributes 1.0 to the sum, like an undated node's
recency factor.

Review fix: the community-aware strategy returned an empty selection when
its best match was listed in no community at all (a node created by
`cypher_mutate` joins no community, and the boost can make such a node the
best match). It now selects that match alone, the narrowest reading of
"find the matching node, include its community". A match listed only in a
community the view leaves out (a conversation, in the chat community,
without history) still selects nothing, so history-off selection is never
polluted. This also changes history-off selection for unlisted code nodes;
the frozen reference in `tests/Graphos/UseCase/SelectContextReference.hs`
received the same rule, commented: its community-aware and path-based
strategies are told whether a node is listed in the full community map
(`communityAwareIn` / `pathBasedIn`), nothing else changed.

Multiplying keeps irrelevant nodes at zero, like the recency boost. Applying it
only with `include_history=true` keeps default `select_context` a pure function
of the code graph, so existing regression fixtures
(`ContextNoiseRegressionSpec`) are unaffected. Alternative: always apply —
rejected, results would drift with conversation volume for clients that never
asked for history.

### D3 — Recency-weighted sum with a cap

`history_boost` lives in `Graphos.Domain.Config.Temporal` beside the
`temporal` section; validation rejects `cap < 1`, a negative `weight` and
infinite values. `openMcpServerFromFile` takes the configuration beside the
`TemporalConfig`; `withHistoryBoost` sets it on a server built with
`newMcpServer`/`newSessionServer`.

Summing recency boosts lets several recent discussions count more than one old
one; the cap stops a heavily discussed node from dominating every query.
Alternatives: plain conversation count (ignores age, which #9 exists to
capture), or log of count (no age either).

### D4 — `node_id` on `conversation_history`, not a new tool

As implemented, the result also gains a `conversation_ids` list (in the
order of `in_memory`) in both modes, so a client can tell conversations
apart without parsing the summaries.

The lookup returns the same conversation shape as `conversation_history`;
a parameter keeps the tool list stable. Alternative: a new
`conversations_for_node` tool — rejected as a near-duplicate.

## Risks / Trade-offs

- [Feedback loop: boosted nodes get discussed more and boosted again] → the
  cap and the recency decay bound it.
- [Dangling references after re-extraction] → as merged, #6 keeps every
  conversation's relevant-node list unfiltered and only the history view
  leaves out edges to missing nodes. The index follows the recorded
  references: a node absent from the code graph (re-extraction, or deleted by
  `cypher_mutate`) still lists its conversations in `conversation_history
  node_id=...`, cannot be selected so its boost has no effect, and is boosted
  again once re-created under the same id. Code-graph mutations therefore
  leave the index unchanged.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with the inversion property, the MCP scenarios, and selection
tests at a fixed reference time.
