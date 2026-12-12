## Context

See proposal.md for the motivation. Depends on `mcp-mutable-graph-state`, whose
D2 keeps conversations in an overlay of the live state rather than in the code
graph; this change fills that overlay at startup instead of only appending ids
to community 0.

Startup on `main` after `mcp-mutable-graph-state` (#346), which this design
originally predated: `startFromFile` loads `graph.json` → loads `memory/` →
`enrichWithChatHistory` (ids only) → `analyze` → builds the `LiveGraph` → the
`McpServer`, whose `msMemDir` already reaches `add_conversation` and
`conversation_history`. Two defects remained: `app/Main.hs` calls
`startMCPServerFromFileWith`, which hard-codes `defaultMCPMemoryDir`; and
`loadConversationsFromDir` tested the directory with `doesFileExist`, so it
always returned no conversation (startup and the per-call re-scan alike).
The overlay of #346 is `lgOverlay` of the `LiveGraph`; restored conversations
go there, next to the ones `addConversationLive` records.

Agent memory is also handled by the separate mnemo tool; restoring these
conversations stays in Graphos' MCP server because they are edges onto the code
graph's node ids, which only the server that loaded that graph can resolve.

## Goals / Non-Goals

**Goals:**

- A restarted server answers history-aware calls exactly as the previous
  session ended (minus references to nodes that no longer exist).
- One memory directory per server, the configured one.
- Conversation files that survive crashes and arbitrary text.

**Non-Goals:**

- Writing conversations into `graph.json` (rejected in D1).
- Automatic graph snapshots (rejected in D2).
- Migrating existing files: the new loader reads the current format.

## Decisions

### D1 — `memory/` stays the source of truth for conversations

| Option | Verdict |
| --- | --- |
| Restore from `memory/` into the live overlay at each startup | **Chosen**: one store, already written per call, human-readable, untouched by re-extraction |
| Merge conversations into `graph.json` (the issue's plan) | Rejected: every extraction run rewrites `graph.json` and would erase them; it duplicates `memory/`; and it puts non-code nodes into the file every other consumer (HTML, Neo4j push, Cypher) reads as code |

### D2 — No automatic snapshot policy

The issue asks for a `graph.json` snapshot every 10 mutations and on SIGTERM.
Conversations are already durable once `add_conversation` returns (file written
before state is published, per #5 D4), so they need no snapshot. Graph
mutations through `cypher_mutate` are in-memory by default and persisted only on
`persist=true`, which the `cypher-mutation` capability specifies on purpose
("Mutation persistence opt-in"); snapshotting them automatically would silently
override that contract. Alternative considered: an explicit `snapshot` MCP tool
— rejected as a duplicate of `cypher_mutate persist=true`.

### D3 — Memory directory resolved once, passed everywhere (Infrastructure)

`startMCPServerFromFileWith` (the entry point `app/Main.hs` uses, since it
also carries the `mcp:` limits and `temporal:` config) takes the memory
directory as an argument, and `app/Main.hs` passes
`mcpMemoryDir <effective output dir>` = `<outDir>/memory` (the same resolution
`multi-source-graphs` uses for the other artifacts). The directory is stored in
the server (`msMemDir`, already there since #346), so no handler can fall back
to the default; `defaultMCPMemoryDir` remains only in the fallback entry points
without an output directory (`startMCPServerFromFile`,
`startMCPServerFromFileOn`, `startMCPServer`). The startup itself is
`openMcpServerFromFile` (load graph, restore, build the server, return a
`RestoreReport`) followed by `serveMcpServer`, so tests drive a real restart
without stdin. Alternative: keep the default and document it — rejected, it is
the current bug.

### D4 — File format: same layout, JSON-escaped scalars (Infrastructure)

Values stay in the YAML front matter, written as JSON strings (a valid YAML
double-quoted scalar), and are parsed back with Aeson, which gives correct
escaping for free. The format is decided once per file: the writer opens the
front matter with `format: 2`, and only marked files are JSON-decoded. An
unmarked file comes from the previous writer, whose values are quote-wrapped
and unescaped, so it is read with legacy rules for every field (backslashes
stay literal). Its question and summary may span lines, including a `---`
line, so its front matter is anchored on the single-line `timestamp:` +
`relevant_nodes:` pair that precedes `tokens_used:` and the closing `---`.
A file of either format without `timestamp` or `relevant_nodes` is rejected
(counted and named) rather than restored half-empty. A leading UTF-8 BOM is
ignored. Alternatives: a full YAML library (heavier, a new dependency) or
switching to `.json` files (breaks the human-readable `.md` layout the
`context-selection` capability specifies).

### D5 — Unique ids from timestamp plus a counter

Id = `conv_<UTC timestamp to the second>`, then `_2`, `_3`, ...: the first
candidate that the live state does not hold and whose file the server can
create exclusively: the complete temp file is hard-linked onto the target,
which fails with EEXIST when another process (or an older file) holds it,
and the next suffix is tried. The write lock from #5 serializes one server's
calls; the exclusive create covers several processes on one directory. #346 already introduced the suffix
scheme for ids taken in the live state; this change adds the file check, so a
file the startup restore skipped is never overwritten. (The earlier draft
suffixed every id with `_<n>`; the merged scheme keeps today's ids unchanged.)
Alternatives: UUIDs (lose chronological file order, which the loader's sort
relies on) or millisecond timestamps (still collide in tests).

### D6 — Atomic write

Use `Infrastructure.FileSystem.AtomicWrite.writeTextFileAtomic` (temp file,
fsync, rename), already used for other artifacts.

## Risks / Trade-offs

- [Large memory directories slow startup] → loading is linear in the number of
  files; at 10k conversations it stays well under a second. Pruning old
  conversations is a separate concern.
- [Removing the per-call disk re-scan hides conversations written by another
  process] → two servers sharing one memory directory was never coordinated;
  the stderr startup count makes the restored set visible.
- [`from_disk` consumers] → the field is kept, empty, for one release and the
  tool description says so.

## Migration Plan

No data migration. After upgrade, the first startup restores every existing
conversation. Rollback: revert; files written with escapes remain readable by
the old loader except values that actually contain escaped characters.

## Verification

`devenv shell -- cabal build all` (with the `-Werror` `cabal.project.local`)
and `devenv shell -- cabal test graphos-test` with round-trip, restart and
output-directory specs (`MCPConversationPersistenceSpec`).
