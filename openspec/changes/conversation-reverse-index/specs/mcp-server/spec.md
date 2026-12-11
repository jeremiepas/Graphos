## MODIFIED Requirements

### Requirement: MCP tool conversation_history
Tool `conversation_history` SHALL accept `query :: String`, `limit :: Int` (default 10). SHALL search past conversation nodes by matching `query` against `convQuestion` and `convSummary` fields. Return matching conversations sorted by `convTimestamp` descending. (PRD §8.2 tool #11)

The tool SHALL also accept an optional `node_id :: String`. When `node_id` is given, the tool SHALL return the conversations whose referenced nodes include `node_id`, sorted by `convTimestamp` descending and capped at `limit`; when `query` is also given, only those conversations that also match `query` SHALL be returned. `query` SHALL be required only when `node_id` is absent. The lookup by `node_id` SHALL use a reverse index maintained with the conversations, so its cost depends on the number of matching conversations, not on the total number of conversations or edges.

#### Scenario: Search conversation history
- **WHEN** client calls `conversation_history` with `query="auth"`, `limit=5`
- **THEN** server SHALL return up to 5 conversations whose question or summary matches "auth", newest first

#### Scenario: Conversations that discussed a node
- **WHEN** two conversations reference `node_X`, one conversation does not, and client calls `conversation_history` with `node_id="node_X"`
- **THEN** server SHALL return exactly the two referencing conversations, newest first

#### Scenario: Index follows add_conversation
- **WHEN** client calls `add_conversation` with `source_nodes=["node_Y"]` and then `conversation_history` with `node_id="node_Y"` in the same session
- **THEN** the new conversation SHALL be returned

#### Scenario: Neither query nor node_id
- **WHEN** client calls `conversation_history` with neither `query` nor `node_id`
- **THEN** server SHALL return an error naming both arguments
