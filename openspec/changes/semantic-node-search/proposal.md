## Why

Issue #7: every MCP lookup matches query terms by substring (`T.isInfixOf` in
`UseCase.Query`, `UseCase.SelectContext`, `UseCase.Conversation`), so an agent
asking "how does authentication work" gets nothing for a node labelled
`LoginService`. Most of the issue's groundwork is now on `main`: the build
pipeline embeds nodes into the `embeddings.json` sidecar (capability
`embedding`), `UseCase.Load` attaches the vectors to `gEmbeddings`,
`EmbeddingConfig` already carries a `queryPrefix` "for search/similarity",
`LLMPort.lpGenerateEmbedding` embeds a single text, and `cosineSimilarity`
exists. What is missing is the query side: nothing embeds a query at request
time, ranks nodes by similarity, or exposes that to an agent.

## What Changes

- Add hybrid node search: a normalised text-match score, a cosine similarity
  between the embedded query and each node vector, and a community-proximity
  bonus for nodes sharing a community with the top hits, combined with weights
  `1.0 / 0.7 / 0.3` (configurable).
- Add the MCP tool `search_semantic(query, mode = hybrid|text|embedding,
  limit = 10)`, returning ranked nodes with per-component scores and the mode
  actually used.
- Fall back to text-only ranking, and say so in the response, when the graph
  has no embeddings, the embedding provider is disabled or unreachable, or the
  query vector's dimension differs from the stored vectors'.
- The MCP server receives the project's `EmbeddingConfig` at startup so it can
  embed queries with the same model and `queryPrefix` the sidecar was built
  with.
- Out of scope because `main` already has it: a `Domain.Embedding` vector type,
  a `nodeEmbedding` field on `Node`, an OpenAI embeddings client and the
  `embeddings.json` storage. Wiring semantic scores into `select_context` and
  `query_graph` is left to a follow-up once this ranking is measured.

## Capabilities

### New Capabilities

- `semantic-node-search`: hybrid text and embedding ranking of graph nodes for a
  free-text query, with its fallback rules.

### Modified Capabilities

- `mcp-server`: adds the `search_semantic` tool.

## Impact

- New `src/Graphos/UseCase/SemanticSearch.hs` (pure ranking over a graph, a
  community map and an optional query vector).
- `src/Graphos/Infrastructure/Server/MCP.hs`: tool definition and handler;
  embedding the query through `LLMPort`.
- `app/Main.hs`: pass the loaded `EmbeddingConfig` into the MCP server.
- `src/Graphos/Domain/Config/Vision.hs` or a new config section: the three
  weights.
- Network: one embedding request per `search_semantic` call in `hybrid` or
  `embedding` mode, to the already configured local endpoint.
