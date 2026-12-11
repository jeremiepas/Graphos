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

### D5 — Reference line in the formatter

`FormatContext` emits one line such as "Already provided: 12 nodes in
communities 3, 7 (omitted)". Alternative: a separate JSON field only — kept as
`omitted_known` too, but the line makes the markdown self-explanatory to the
model reading it.

## Risks / Trade-offs

- [Client lost earlier context but uses differential mode] → it receives
  incomplete context; documented in the tool description with `reset`.
- [Sent set grows over a long session] → bounded by the graph size (ids and
  edge keys only).

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with pure tests for the strategy and MCP tests for each
`select_context` scenario.
