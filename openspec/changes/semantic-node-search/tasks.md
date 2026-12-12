## 1. Configuration (Domain)

- [x] 1.1 Add `SemanticSearchConfig` (three weights, defaults 1.0 / 0.7 / 0.3) and parse the `semantic_search` section of `graphos.yaml`; check: config parsing test with the section absent, partial and complete
  (`Domain.Config.SemanticSearch`, validated at load; `tests/Graphos/Domain/Config/SemanticSearchSpec.hs`)

## 2. Ranking (UseCase)

- [x] 2.1 Write failing tests first for the "Conceptual match without shared words", "Deterministic tie-break" and "Text mode ignores embeddings" scenarios over a hand-built graph with fixed vectors
- [x] 2.2 Implement `UseCase.SemanticSearch.rankNodes` (text score, clamped cosine, top-5 community bonus, community 0 excluded); check: the tests from 2.1 pass
  (also: nodes without a vector, negative cosine clamped, total-0 exclusion, configured weights)
- [x] 2.3 Implement the fallback decision (no vectors, disabled, provider error, dimension mismatch) as a pure function returning mode and reason; check: one test per reason, including "Graph built without embeddings" and "Model mismatch"
  (`resolveMode`; reasons `no_embeddings`, `embeddings_disabled`, `provider_error`, `dimension_mismatch`; see design D3 for what "disabled" means)

## 3. MCP wiring (Infrastructure)

- [x] 3.1 Thread `EmbeddingConfig`, `SemanticSearchConfig` and the production `LLMPort` from `app/Main.hs` into the MCP server; check: `cabal build --flag dev` passes and existing MCP tests are unchanged
  (`SemanticSearchSetup` on `McpServer` via `withSemanticSearch`; `startMCPServerFromFileWith` takes it, design D4; no `LiveGraph` change, design D6)
- [x] 3.2 Add the `search_semantic` tool definition and handler that embeds `queryPrefix <> query` and calls `rankNodes`; check: MCP tests for "Hybrid search through MCP" (stub port), "Fallback reported through MCP" and "Invalid mode", plus a test that the prefixed text reaches the port
  (the document prefix is cleared for queries, see design Context; `tests/Graphos/Infrastructure/Server/MCPSemanticSearchSpec.hs`, through `newSessionServer`/`callTool`, including a search after `cypher_mutate`)

## 4. Performance and verification

- [x] 4.1 Measure ranking on a synthetic 10,000-node, 768-dimension graph; check: median under 100 ms, result recorded in this change directory
  (18.4 ms median in `select-context-timing`; BENCHMARK.md)
- [x] 4.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate semantic-node-search --strict`; check: both pass

## 5. Review fixes (PR #356)

- [x] 5.1 Re-throw asynchronous exceptions in the embedding client (`catchProviderErrors`), so the request deadline interrupts a slow provider; check: MCP test with a port blocking behind that guard past `requestTimeoutMs` returns `timed_out` with the text ranking as `partial` in under 5 s; ingest/embedding specs unchanged
- [x] 5.2 Publish the pre-request ranking with `fallback_reason = "embedding_timeout"` instead of `provider_error`; check: the timeout test above and a `resolveMode` test
- [x] 5.3 Treat a zero-norm or non-finite query vector as `provider_error`; check: UseCase and MCP tests
- [x] 5.4 Reject `semantic_search` weights summing to 0; check: config test
- [x] 5.5 Add `semantic_search.embed_queries` (default true; false sends no request, reason `embeddings_disabled`), wired from `app/Main.hs` through `SemanticSearchSetup.sssConfig`; check: config and MCP tests, docs
- [x] 5.6 Document that the text score is substring matching and drops terms of two characters or fewer; check: `docs/reference/mcp-tools.md`
