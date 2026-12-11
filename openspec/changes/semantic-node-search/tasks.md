## 1. Configuration (Domain)

- [ ] 1.1 Add `SemanticSearchConfig` (three weights, defaults 1.0 / 0.7 / 0.3) and parse the `semantic_search` section of `graphos.yaml`; check: config parsing test with the section absent, partial and complete

## 2. Ranking (UseCase)

- [ ] 2.1 Write failing tests first for the "Conceptual match without shared words", "Deterministic tie-break" and "Text mode ignores embeddings" scenarios over a hand-built graph with fixed vectors
- [ ] 2.2 Implement `UseCase.SemanticSearch.rankNodes` (text score, clamped cosine, top-5 community bonus, community 0 excluded); check: the tests from 2.1 pass
- [ ] 2.3 Implement the fallback decision (no vectors, disabled, provider error, dimension mismatch) as a pure function returning mode and reason; check: one test per reason, including "Graph built without embeddings" and "Model mismatch"

## 3. MCP wiring (Infrastructure)

- [ ] 3.1 Thread `EmbeddingConfig`, `SemanticSearchConfig` and the production `LLMPort` from `app/Main.hs` into the MCP server; check: `cabal build --flag dev` passes and existing MCP tests are unchanged
- [ ] 3.2 Add the `search_semantic` tool definition and handler that embeds `queryPrefix <> query` and calls `rankNodes`; check: MCP tests for "Hybrid search through MCP" (stub port), "Fallback reported through MCP" and "Invalid mode", plus a test that the prefixed text reaches the port

## 4. Performance and verification

- [ ] 4.1 Measure ranking on a synthetic 10,000-node, 768-dimension graph; check: median under 100 ms, result recorded in this change directory
- [ ] 4.2 Run `devenv shell -- cabal test graphos-test` and `openspec validate semantic-node-search --strict`; check: both pass
