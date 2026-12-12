## ADDED Requirements

### Requirement: MCP tool search_semantic
Tool `search_semantic` SHALL accept `query :: String` (required), `mode :: String` (`hybrid`, `text` or `embedding`; default `hybrid`) and `limit :: Int` (default 10). SHALL rank nodes with the `semantic-node-search` capability and return at most `limit` entries, each with `id`, `label`, `kind`, `source_file`, `community_id`, `score`, `text_score`, `embedding_score` and `community_score`, plus top-level `mode_used` and, when a fallback happened, `fallback_reason`. An unknown `mode` or a missing `query` SHALL return an error naming the argument.

#### Scenario: Hybrid search through MCP
- **WHEN** client calls `search_semantic` with `query="authentication"` and `limit=5` on a graph with embeddings and a reachable embedding provider
- **THEN** the server SHALL return at most 5 ranked nodes with per-component scores and `mode_used = "hybrid"`

#### Scenario: Fallback reported through MCP
- **WHEN** client calls `search_semantic` with `mode="embedding"` while the embedding provider is unreachable
- **THEN** the server SHALL return text-ranked nodes with `mode_used = "text"` and `fallback_reason = "provider_error"`, not a JSON-RPC error

#### Scenario: Provider slower than the request deadline
- **WHEN** client calls `search_semantic` in `hybrid` mode with `requestTimeoutMs=200` while the embedding provider does not answer within that time
- **THEN** the server SHALL answer once the deadline passes with `timed_out = true` and a `partial` holding the text-mode ranking with `fallback_reason = "embedding_timeout"`

#### Scenario: Invalid mode
- **WHEN** client calls `search_semantic` with `mode="fuzzy"`
- **THEN** the server SHALL return an error naming `mode` and the accepted values
