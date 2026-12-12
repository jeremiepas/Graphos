## Context

See proposal.md for the motivation. `Domain.Context.SelectionStrategy` already
has `DifferentialContext` (with JSON `differential_context`); nothing builds it.
An MCP stdio server serves exactly one client connection for its lifetime, so
"session" equals "server process". After `mcp-mutable-graph-state`, per-session
data can live in the single live state and be updated by the same serialized
write path as other mutations.

Agent memory is also handled by the separate mnemo tool; this stays in Graphos'
MCP server because it tracks which parts of Graphos' own `select_context` output
the client already received, which no external memory store can see.

## Goals / Non-Goals

**Goals:**

- Fewer repeated tokens on follow-up questions, under the client's control.
- Pure, testable subtraction; the server only stores the sent set.

**Non-Goals:**

- Detecting that the client's context window dropped earlier output; the client
  uses `reset` for that.
- Filling the freed budget with further nodes (the result is just smaller).
- Differential output for `query_graph`.

## Decisions

### D1 — Known set is the union of everything sent, not only the last context

| Option | Verdict |
| --- | --- |
| Union of all nodes and edges returned since the last reset | **Chosen**: the client still holds every earlier answer in its context, so anything sent before is known |
| Only the previous call's context (the issue's sketch) | Rejected: a third question would resend nodes from the first answer |
| Client sends the ids it holds | Rejected: costs the tokens the change tries to save |

### D2 — Subtraction after normal selection (UseCase)

The differential function wraps the existing strategy: select, then subtract.
This guarantees the differential result is always a subset of what a normal
call would return, which makes the scenarios simple invariants. Alternative:
make each strategy skip known nodes while selecting — rejected, it changes
which nodes are reachable and duplicates logic across four strategies.

### D3 — Every call updates the known set

Non-differential calls also record what they returned, so a client can start
differential mode at any time. `reset` is the explicit way to forget.
Alternative: record only in differential mode — rejected, the first
differential call would then resend everything.

### D4 — Prune on deletion (Infrastructure)

The sent set is part of the live state; the structural-mutation write path
removes deleted node ids and incident edges from it. A node deleted and
recreated is therefore new to the client.

### D4a — As implemented: values, not ids; the record beside the state (follows the merged code)

The design predates `mcp-mutable-graph-state` (#346) and
`context-selection-performance` (#352). The implementation follows the
merged code:

- **Where it lives.** The record (`SentContext`,
  `Graphos.UseCase.DifferentialContext`) is a second `TVar` of `McpServer`
  (`msSent`), not a field of `LiveGraph`: `LiveGraph` is the graph state
  shared by every derived structure and rebuilt by `refreshDerived` /
  `addConversationLive`, while the record is per session (one stdio server
  process = one client) and changes on reads. `newMcpServer` starts it empty.
- **Values, not ids.** Each entry keeps the node or edge value it was sent
  with. An entry counts as known only while the graph holds the same value,
  so a node a mutation *changed* is re-sent too, not only a deleted and
  re-created one.
- **Pruning on every publish.** `publishState` writes the new state and
  prunes the record to the entries the new history view (`lgHistory`, code
  graph plus conversations) still holds with the same value, in one STM
  transaction. Every writer — `cypher_mutate`, `add_conversation`, and any
  future mutation tool that publishes — prunes without its own code path;
  the record never holds more nodes or edges than the graph (memory bound).
- **Recording.** Only a completed call records, and only what the budgeted
  formatter rendered (`formatContextForLLMRendered`): nodes the token budget
  cut, and calls that failed or timed out, sent nothing. Recording keeps
  only entries whose value the *current* state still holds, so a mutation
  published while the call ran on an older snapshot is never masked.
- **Prepared path.** The server subtracts after
  `selectContextClassifiedWith` on the prepared `SelectionContext` (recency
  and discussed-node boost included); `selectContextDifferential` is the
  graph-taking form over `selectContextWithHistory`. The non-differential
  path and its response are unchanged byte for byte (no `strategy` or
  `omitted_known` field); the equivalence spec against the frozen reference
  is untouched.
- **Reset.** `reset=true` clears the record before the selection, in either
  mode, even if the call then fails.

### D5 — Reference line in the formatter

`FormatContext` emits one line such as "Already provided: 12 nodes in
communities 3, 7 (omitted)". Alternative: a separate JSON field only — kept as
`omitted_known` too, but the line makes the markdown self-explanatory to the
model reading it. As implemented (`differentialReferenceLine`): "Already
provided: 12 nodes in communities 3, 7 (omitted; assumes you still hold
them)", emitted on every differential result (with 0 when nothing was
skipped) and never on a non-differential one; the response also carries
`omitted_known_edges` and `omitted_known_communities`. The line names only
communities: a skipped node listed in no community (e.g. created by
`cypher_mutate`) counts in N and in `omitted_known` but adds no community,
so N can exceed what the named communities suggest, and the line has no
"in communities" part when no skipped node has one. The line's tokens are
reserved out of the formatter's budget (`formatContextWithReference`), so it
does not push the nodes and edges past the budget the formatter enforces
(the formatter's own soft spots — the first node and first edge always kept,
the omitted footer and the expansion hints — are unchanged).

## Risks / Trade-offs

- [Client lost earlier context but uses differential mode] → it receives
  incomplete context; documented in the tool description with `reset`.
- [Sent set grows over a long session] → bounded by the graph size: every
  state change prunes it to the nodes and edges the graph still holds.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with pure tests for the strategy and MCP tests for each
`select_context` scenario.
