## Context

`extractCallHierarchyWith` (graphos-lsp-extract `Graphos.LSP.Extraction`) sorts a file's symbols
by kind priority (Class, Method, Function, Constructor, Interface, …) and asks
`prepareCallHierarchy` then `callHierarchy/incomingCalls` for the first `lspSessionMaxSymbols`
of them. The default, `defaultCallHierarchyMaxSymbols = 5` in `Graphos.LSP.Settings`, was set as
a cost control when the call hierarchy was first wired. Every request has a 5 s timeout and a
timeout or error yields no edge and no log line.

The edges are incoming calls: the cap applies to the callee's file. That is why the reporter saw
"only the first five callers": `use01`…`use05` call the first five methods of the port and of its
implementation; the other 25 methods were never asked.

## Goals / Non-Goals

**Goals:**

- A default LSP build gives every incoming call the server knows.
- A run that leaves calls out says so, with the option that controls it.

**Non-Goals:**

- Faster call hierarchy (parallel requests, a pool of sessions). A later change can measure that.
- Changing the reference-edge cap (10 symbols); see `lsp-reference-edges`.
- Outgoing calls.

## Decisions

### D1. Default 0, not a larger number

A larger default (50, 100) only moves the cliff to bigger files, and a port or a service class is
exactly the file that crosses it. The cost of no cap is linear in symbols and is already bounded
per request by the timeout. Rejected: keeping 5 with a WARN only. The user reads the warning
after a six-minute build and has to rebuild; the default should be the correct graph.

### D2. Count in the library, log in the library

The counters (asked, cut, timed out) live in the `LSPClient` as `IORef`s next to
`lspCallHierarchyDisabled`; the summary is printed when the session ends (the same place as the
server-death summary). Rejected: returning counters through `Extraction`. It would change the
domain type for a log line.

### D3. Timeouts are counted, not retried

A retry doubles the worst case on a slow server. Counting them makes the gap visible; the
`timeout_seconds` option already exists for initialize, and a per-request timeout option can
follow if the counts show the need.

## Risks / Trade-offs

- [Builds that relied on the default become slower] → the CHANGELOG entry and the init comment
  give the measured cost on the repro and state that `call_hierarchy_max_symbols: 5` restores the
  old behaviour.
- [A slow server times out on many symbols] → the WARN line reports the count; the reporter's
  317-file tree is the first measurement to record in the change README.

## Migration Plan

Release with the library bump. Users who want the old speed set `call_hierarchy_max_symbols: 5`.
No data migration: graph.json gains edges only.

## Implementation notes

- The library ships as `graphos-lsp-extract` **0.2.1.0**, not the 0.1.2 of the
  proposal: the change is stacked on `lsp-extraction-edges`, which moved the
  library to 0.2.0.0.
- D2: the counters are in the library (`LSPClient.lspCoverage`) and the line
  is built by the library (`callHierarchyCoverageLine cmd ext counts`), but
  Graphos prints it at the end of the server's group, because only Graphos
  knows the `lsp:` extension the spec asks the WARN to name. See README.md for
  this and the other deviations (measured capped counts: 3 files cut, 77
  symbols not asked).
