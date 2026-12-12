## Context

See proposal.md for the motivation. What `main` already provides:

| Piece | Location |
| --- | --- |
| Node vectors in memory | `gEmbeddings :: Maybe (Map NodeId (Vector Double))`, filled by `UseCase.Load.loadEmbeddingsSidecar` |
| Query-side prefix | `EmbeddingConfig.embQueryPrefix` (`Domain.Config.Vision`) |
| Embedding call | `LLMPort.lpGenerateEmbedding`, implemented by `Infrastructure.LLM.Embedding.generateEmbedding` |
| Similarity | `LLMPort.cosineSimilarity` (unboxed vectors) |

What is missing: the MCP server is started from a path only and never sees an
`EmbeddingConfig` or an `LLMPort`; no pure ranking function exists.

Found while implementing: the embedding client (`generateEmbeddings`)
prepares every text it sends with `Domain.Embedding.prepare`, which prepends
`embDocPrefix`. A query sent through `lpGenerateEmbedding` unchanged would get
the document prefix in front of the query prefix, so the query side clears
`embDocPrefix` and prepends `embQueryPrefix` itself
(`UseCase.SemanticSearch.queryEmbeddingInput`); truncation still applies.

Since this design was written, `main` gained a live server state
(mcp-mutable-graph-state, #346: `McpServer`, `LiveGraph`, `refreshDerived`),
conversation restore at startup (#349), recency weighting (#344) and a
prepared `SelectionContext` for `select_context` (#352). See D6.

Agent memory is also handled by the separate mnemo tool; this search stays in
Graphos' MCP server because it ranks the code graph's own nodes with the vectors
Graphos' pipeline produced, which mnemo neither has nor indexes.

## Goals / Non-Goals

**Goals:**

- A pure, deterministic ranking function testable without a network.
- One embedding request per search; nothing else on the network.
- Graceful text fallback in every degraded case.

**Non-Goals:**

- An approximate nearest-neighbour index (HNSW): brute force is about 7.7 M
  multiply-adds for 10k × 768, well under the 100 ms target.
  `context-selection-performance` records when to revisit.
- Changing `select_context` or `query_graph` ranking.
- Embedding conversation nodes.

## Decisions

### D1 — Pure ranking in UseCase, query embedding in Infrastructure

`UseCase.SemanticSearch.rankNodes` takes the graph, the community map, the
weights, the mode and a `Maybe` query vector, and returns ranked results plus
the mode used. The MCP handler (Infrastructure) embeds the query through the
`LLMPort` and passes the vector or the failure reason in. Alternative: let the
UseCase call the port in IO — rejected, it breaks the "UseCase has no IO
implementation" rule and makes tests need a fake HTTP server.

### D2 — Additive weighted score with clamped cosine

| Option | Verdict |
| --- | --- |
| Weighted sum, text normalised to [0, 1], cosine clamped at 0 | **Chosen**: matches the issue's formula and is explainable per component |
| Reciprocal rank fusion | Rejected: hides the component scores the agent sees in the response |
| Re-ranking only the text hits by cosine | Rejected: cannot surface nodes with no textual overlap, the issue's core case |

### D3 — Fallback is a result, not an error

Every degraded case (no vectors, provider disabled, provider error, dimension
mismatch) yields a text-mode result with `mode_used` and `fallback_reason`
(`no_embeddings`, `embeddings_disabled`, `provider_error`,
`dimension_mismatch`, checked in that order). A returned query vector with a
zero norm or a non-finite component cannot be compared and counts as
`provider_error` (review of #356). Alternative: a JSON-RPC error —
rejected, an agent would then need two tools to get any result. A node with no
vector simply scores 0 on that component, since the pipeline embeds only some
node kinds. The stored dimension is that of the first non-empty vector by node
id; a node whose vector has another length scores 0 on the embedding
component.

"Provider disabled" means the server has no query embedder (`sssPort =
Nothing`: the library entry points other than `graphos --mcp`) or
`semantic_search.embed_queries: false` (default `true`, added in review so a
user can keep the vectors but send no query text to the provider), not
`embedding.enabled: false`. The build embeds nodes when `--embed` is passed and
does not read `embedding.enabled`, so keying the fallback on that flag would
make every graph built with `--embed` fall back under the default config. When
the graph has no vectors no request is sent at all; a port exception counts as
`provider_error`.

### D4 — Configuration threading (Infrastructure)

`app/Main.hs` already loads `graphos.yaml`; it passes the `EmbeddingConfig`, the
new `SemanticSearchConfig` (three weights) and the production `LLMPort` to the
MCP entry point. The weights live in a new `semantic_search` section
(`text_weight`, `embedding_weight`, `community_weight`, each a finite number
`>= 0`, not all 0, and `embed_queries`, validated at load) in a new module `Domain.Config.SemanticSearch`,
following the `temporal:` section's pattern. Alternative: read the config
inside the MCP module — rejected, config loading belongs to the CLI wiring.

As implemented: the three values travel in one record, `SemanticSearchSetup
{ sssWeights, sssEmbedding, sssPort :: Maybe LLMPort }`, stored on `McpServer`
(`msSemantic`, set with `withSemanticSearch`, like `withTemporal`).
`startMCPServerFromFileWith` takes it; the other entry points use
`defaultSemanticSearchSetup` (default weights, no port).

### D5 — Community proximity from the top five

The community bonus applies to nodes sharing a community with any of the top 5
nodes by text-plus-embedding score. Five keeps the bonus local; the number is a
constant, not configuration, until someone needs to tune it.

### D6 — Reads the live state; no new derived structure

`search_semantic` is a read-only tool: it takes one `LiveGraph` snapshot and
ranks `lgGraph` (the code graph, conversations excluded) with `lgNodeComm`
(node → community). Both are kept current by every producer of a `LiveGraph`
(`mkLiveGraph`, `refreshDerived`, `addConversationLive`,
`restoreConversations`), and node vectors ride along in `gEmbeddings` through
Cypher mutations (record updates), so a `cypher_mutate` rename is searchable at
once. The ranking adds no field to `LiveGraph`: lower-casing labels and
computing node norms per call fits the latency target (BENCHMARK.md), and it
keeps the live-state producers untouched. `select_context` and its prepared
`SelectionContext` are unchanged (non-goal), so its equivalence spec against
the frozen reference is unaffected.

### D7 — Timeout keeps the text ranking

The call runs under the read-tool deadline (`requestTimeoutMs`). Before the
embedding request the handler publishes the text-mode ranking with
`fallback_reason = "embedding_timeout"` (it is only ever seen when the
deadline passed), so a call that times out while the provider is slow still
returns that ranking as `partial`. This needed a fix in the embedding client:
its catch-all turned the deadline's asynchronous exception into a provider
error, so the call ran on past the deadline. `catchProviderErrors` now
re-throws asynchronous exceptions; the ingest and build embedding paths go
through the same client, so a heap-budget overflow during embedding now
reaches their heap guard instead of failing one batch.

## Risks / Trade-offs

- [Sidecar built with another model than the configured one, same dimension] →
  undetectable from vectors alone; the tool description says queries are
  embedded with the configured model, and the `embedding` capability already
  keys the cache by model.
- [Embedding provider latency adds to each call] → bounded by the provider's
  request timeout; the fallback keeps the call useful when it trips.
- [Memory: vectors already resident] → no new copy; ranking streams over the
  map.

## Verification

`devenv shell -- cabal build all` (dev flag, `-Werror`); `devenv shell -- cabal
test graphos-test` with ranking unit tests over a hand-built graph with fixed
vectors (`Graphos.UseCase.SemanticSearchSpec`), config parsing
(`Graphos.Domain.Config.SemanticSearchSpec`) and the tool end to end through
`newSessionServer`/`callTool` with a stub port
(`Graphos.Infrastructure.Server.MCPSemanticSearchSpec`); latency checked by the
`select-context-timing` benchmark from `context-selection-performance`, which
now times `semanticSearch` too (results in BENCHMARK.md).
