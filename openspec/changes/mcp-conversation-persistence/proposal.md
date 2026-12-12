## Why

Issue #6: conversations saved in a previous session do not come back as graph
memory. On current `main`, startup reads `memory/conv_*.md` but only appends the
conversation *ids* to community 0 (`enrichWithChatHistory`); the conversation
nodes and their edges are never added, so `select_context include_history=true`
cannot select them and `conversation_history`'s in-memory search
(`queryConversationsFromCommunity`) finds nothing — only its per-call disk
re-scan does. Three defects make the disk store itself unreliable:
`startMCPServerWith` drops the memory directory it was given and serves
`add_conversation`/`conversation_history` from `defaultMCPMemoryDir`, so a
configured `output:` directory splits reads from writes; conversation ids have
one-second resolution, so two exchanges in the same second overwrite one file;
and files are written in place with unescaped quoted values, so a crash or a
question containing `"` leaves a file the loader rejects.

This change depends on `mcp-mutable-graph-state` (#5), which provides the live
state and conversation overlay that restored conversations are loaded into.

## What Changes

- At startup, load every conversation from the effective memory directory into
  the live state's conversation overlay (nodes, one-way edges, community 0),
  dropping edges to node ids absent from the loaded graph and logging the count.
- Serve `add_conversation` and `conversation_history` from the same effective
  memory directory that startup read, and let `graphos --mcp` resolve it from
  the configured output directory.
- `conversation_history` searches the live state only; the per-call disk
  re-scan and its duplicate `from_disk` results go away. **BREAKING** for
  clients reading `from_disk`: the field stays, always empty, for one release.
- Conversation files are written atomically (temp file and rename), values are
  escaped so every field round-trips, and ids are unique within a session.
- Out of scope, with reasons in design.md: writing conversations into
  `graph.json` and the issue's "snapshot every 10 mutations / on SIGTERM"
  policy. `memory/` stays the durable store for conversations, and graph
  mutations keep the explicit `cypher_mutate persist=true` opt-in that
  `cypher-mutation` already specifies.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `mcp-server`: startup restores conversations into the live state; the memory
  directory is the effective output directory's; conversation files are
  written atomically with unique ids.

## Impact

- `src/Graphos/Infrastructure/Server/MCP.hs`: startup sequence, memory-dir
  threading, `conversation_history`.
- `src/Graphos/Infrastructure/FileSystem/Conversation.hs`: atomic write via
  `Infrastructure.FileSystem.AtomicWrite`, escaping, tolerant parsing.
- `app/Main.hs`: pass `<outDir>/memory` to `startMCPServerFromFileWith` (the
  entry point it uses since #346; see design.md D3).
- Tests: conversation round-trip and MCP restart specs.
