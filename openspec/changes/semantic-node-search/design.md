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
mismatch) yields a text-mode result with `mode_used` and `fallback_reason`.
Alternative: a JSON-RPC error — rejected, an agent would then need two tools to
get any result. A node with no vector simply scores 0 on that component, since
the pipeline embeds only some node kinds.

### D4 — Configuration threading (Infrastructure)

`app/Main.hs` already loads `graphos.yaml`; it passes the `EmbeddingConfig`, the
new `SemanticSearchConfig` (three weights) and the production `LLMPort` to the
MCP entry point. The weights live in a new `semantic_search` section next to
`embedding` in `Domain.Config`. Alternative: read the config inside the MCP
module — rejected, config loading belongs to the CLI wiring.

### D5 — Community proximity from the top five

The community bonus applies to nodes sharing a community with any of the top 5
nodes by text-plus-embedding score. Five keeps the bonus local; the number is a
constant, not configuration, until someone needs to tune it.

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

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` with ranking unit tests over a hand-built graph with fixed
vectors; latency checked by the `select-context-timing` benchmark from
`context-selection-performance` (or a local criterion run until it lands).
