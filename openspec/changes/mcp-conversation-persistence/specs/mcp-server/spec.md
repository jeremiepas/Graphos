## ADDED Requirements

### Requirement: Conversations restored into the live state at startup
When the MCP server starts, it SHALL load every conversation file from its effective memory directory into the live state as community 0 conversation nodes with one-way edges to the code nodes they reference, before the first request is answered. Edges whose target node id is absent from the loaded graph SHALL be dropped and counted on stderr; the conversation itself SHALL still be restored. A file that cannot be parsed SHALL be skipped and named on stderr without stopping the server. `conversation_history` SHALL answer from the live state and SHALL NOT re-read the memory directory per call.

#### Scenario: Conversation from a previous session is selectable
- **WHEN** a session calls `add_conversation` with `source_nodes=["node_X"]`, the server is restarted on the same graph and memory directory, and the new session calls `select_context` with a matching question and `include_history=true`
- **THEN** the restored conversation SHALL be selectable, and `conversation_history` with a matching query SHALL list it in `in_memory`

#### Scenario: Dangling reference after re-extraction
- **WHEN** a stored conversation references `node_gone`, which no longer exists in `graph.json`, and the server starts
- **THEN** the conversation SHALL be restored without an edge to `node_gone`, and stderr SHALL report one dropped conversation edge

#### Scenario: Corrupt conversation file
- **WHEN** the memory directory contains one valid conversation file and one file without front matter, and the server starts
- **THEN** the valid conversation SHALL be restored, the invalid file SHALL be named on stderr, and the server SHALL answer `initialize`

### Requirement: Single effective conversation memory directory
The MCP server SHALL read and write conversations in one memory directory, `<effective output directory>/memory`, for startup restore, `add_conversation` and `conversation_history` alike. The effective output directory SHALL be the one the rest of the artifacts use, honouring a configured `output:`.

#### Scenario: Configured output directory
- **WHEN** `graphos.yaml` sets `output: build/graph` and the MCP server is started on that graph
- **THEN** `add_conversation` SHALL write `build/graph/memory/conv_<id>.md`, and a restart SHALL restore it from that directory

### Requirement: Durable conversation files
Each conversation file SHALL be written atomically, so that the final path holds either the complete previous content or the complete new content. Every front-matter value SHALL be escaped so that a question, summary or node id containing quotes, backslashes or newlines loads back equal to the value saved. Conversation ids SHALL be unique: two `add_conversation` calls in the same second SHALL produce two ids and two files.

#### Scenario: Round-trip of awkward text
- **WHEN** a conversation whose question is `say "hi"\nthen leave` is saved and the memory directory is loaded again
- **THEN** the loaded conversation SHALL equal the saved one in every field

#### Scenario: Two conversations in one second
- **WHEN** `add_conversation` is called twice within the same second
- **THEN** the two responses SHALL carry different `conversation_id` values and the memory directory SHALL contain two files
