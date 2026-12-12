# semantic-node-search Specification

## Purpose
Rank graph nodes against a free-text query by combining substring matching,
embedding similarity and community proximity, so conceptual queries find nodes
whose labels share no words with the query.

## Requirements

### Requirement: Hybrid score
For a query and a graph, the system SHALL compute for each candidate node a text score in `[0, 1]` (matched query terms divided by query terms), an embedding score in `[0, 1]` (cosine similarity between the prepared query vector and the node vector, clamped below at 0), and a community score of `1` when the node shares a community with one of the top 5 nodes by text-plus-embedding score and `0` otherwise. The total SHALL be `wText * text + wEmb * embedding + wComm * community`, with default weights `1.0`, `0.7` and `0.3`, configurable under `semantic_search` in `graphos.yaml`; each weight SHALL be a finite number `>= 0` and a configuration whose weights sum to `0` SHALL be rejected at load. Results SHALL be ordered by total descending, ties broken by node id ascending, and SHALL exclude nodes whose total is `0`. Conversation nodes (community 0) SHALL NOT be candidates.

#### Scenario: Conceptual match without shared words
- **WHEN** the graph holds `LoginService` and `CsvExporter` with vectors such that the query "how does authentication work" is closer to `LoginService`, in `hybrid` mode
- **THEN** `LoginService` SHALL rank above `CsvExporter` although neither label contains a query term

#### Scenario: All-zero weights rejected
- **WHEN** `graphos.yaml` sets `text_weight`, `embedding_weight` and `community_weight` to `0`
- **THEN** config loading SHALL fail with an error naming `semantic_search`

#### Scenario: Deterministic tie-break
- **WHEN** two nodes receive equal totals
- **THEN** the node with the lexicographically smaller id SHALL rank first, on every run

### Requirement: Search modes
The search SHALL accept a mode: `text` (text score only), `embedding` (embedding score plus community bonus) or `hybrid` (all three). The query text SHALL be embedded with the configured embedding model after prepending the configured `queryPrefix`.

#### Scenario: Text mode ignores embeddings
- **WHEN** the search runs in `text` mode on a graph with embeddings
- **THEN** the ranking SHALL equal the ranking computed with every embedding score set to 0 and the community weight set to 0

#### Scenario: Query prefix applied
- **WHEN** `embedding.queryPrefix` is `search_query: ` and the query is `auth`
- **THEN** the text sent to the embedding provider SHALL be `search_query: auth`

### Requirement: Text fallback
When the requested mode needs embeddings and the graph carries no vectors (`no_embeddings`), query embedding is disabled (`embeddings_disabled`: no query embedder, or `semantic_search.embed_queries: false`, in which case no request SHALL be sent), the query embedding request fails or returns a vector with a zero norm or a non-finite component (`provider_error`), or the query vector's dimension differs from the stored vectors' dimension (`dimension_mismatch`), the search SHALL fall back to `text` mode and SHALL report the mode actually used and the reason. Nodes without a vector SHALL receive an embedding score of 0 without triggering the fallback.

#### Scenario: Graph built without embeddings
- **WHEN** `hybrid` search runs on a graph whose `graph.json` has no embeddings sidecar
- **THEN** the result SHALL equal the `text` mode result and SHALL report `mode_used = text` with reason `no_embeddings`

#### Scenario: Query embedding opted out
- **WHEN** `semantic_search.embed_queries` is `false` and a `hybrid` search runs on a graph with embeddings
- **THEN** no request SHALL reach the embedding provider and the result SHALL report `mode_used = text` with reason `embeddings_disabled`

#### Scenario: Unusable query vector
- **WHEN** the provider returns a query vector whose norm is 0 or that contains a non-finite component
- **THEN** the search SHALL fall back to `text` and report reason `provider_error`

#### Scenario: Model mismatch
- **WHEN** the stored vectors have dimension 768 and the query vector has dimension 1024
- **THEN** the search SHALL fall back to `text` and report reason `dimension_mismatch`

### Requirement: Search latency
Ranking SHALL complete in under 100 ms for a 10,000-node graph with 768-dimension vectors, excluding the query embedding request, as measured by the context-selection benchmark harness.

#### Scenario: 10k-node benchmark
- **WHEN** the benchmark ranks a query against a synthetic 10,000-node graph with 768-dimension vectors
- **THEN** the median ranking time SHALL be under 100 ms
