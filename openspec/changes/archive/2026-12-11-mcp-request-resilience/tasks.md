## 1. Domain / Graph query

- [x] 1.1 Add bounded neighborhood expansion helper (stop at N nodes, report omitted) — `Graphos.Domain.Graph.Bounded`: `boundedNeighbors`, depth-limited `boundedExpand`, `Capped` result with `cappedOmitted`
- [x] 1.2 Add bounded community-member enumeration — `boundedCommunityMembers`
- [x] 1.3 QuickCheck: expansion never exceeds cap; omitted count correct — `tests/Graphos/Domain/Graph/BoundedSpec.hs` (capList, boundedNeighbors, boundedExpand exact-or-full against an unbounded reference BFS)

## 2. UseCase / SelectContext

- [x] 2.1 Honor a node budget during context selection expansion — `selectContextBounded`: every strategy expands at most the cap (community members, BFS neighbourhood, path neighbours, community representatives); `nub`/`elem` replaced by set operations and edge scoring reads one key range of `gEdges` instead of scanning every edge per node
- [x] 2.2 Return truncation metadata from selection — `selectContextBounded` returns the omitted candidate count; `MCPResilienceSpec` "selectContextBounded" checks the cut and equality with the unbounded selection below the cap

## 3. Infrastructure / MCP server

- [x] 3.1 Wrap each tool request in a configurable wall-clock timeout (STM/async) — `runToolBounded` (System.Timeout + STM snapshot); result fully evaluated inside the deadline; `add_conversation` is never interrupted; `cypher_mutate` evaluates under the deadline and applies (live graph, optional persist) outside it, reporting `applied: false` on timeout
- [x] 3.2 On timeout, harvest and return partial results with `truncated: true` — `{truncated, timed_out, timeout_ms, omitted: null, partial}`; `select_context` publishes its selection before formatting
- [x] 3.3 Add `maxRequestNodes` and timeout params to `get_community`, `get_neighbors`, `select_context` — `maxRequestNodes`, `requestTimeoutMs` (may lower, never raise, the configured ceilings)
- [x] 3.4 Add `truncated` and `omitted` fields to affected tool responses — `get_neighbors` (now an object), `get_community`, `select_context` (`truncated`, `expansion_omitted`)
- [x] 3.5 Isolate malformed, oversized and failing requests — bounded line reader (8 MiB, raw bytes), `-32700`/`-32600`/`-32602`/`-32603` errors, notifications unanswered, exceptions caught per call, integer arguments parsed without unbounded rounding
- [x] 3.6 Drive the request loop with bad input in tests — `tests/Graphos/Infrastructure/Server/MCPResilienceSpec.hs`
- [x] 3.7 Remove per-call O(graph) passes from the bounded tools — the node → community index and the bridge set are built once per session (`newServerEnv`); `get_community` is O(log n + listed members), `bridge_nodes` and every `select_context` strategy read `analysisArticulation`, `query_graph`/`shortest_path` reuse the warm FGL until a mutation; tested with `get_community` on 40,000 generated path nodes under a 2 s deadline
- [x] 3.8 Clamp the remaining caller-set sizes to the node cap — `query_graph` `max_nodes`, `cypher_query`/`cypher_mutate` row `budget`, `god_nodes` `top_n`, `conversation_history` `limit`; per-tool bounds table in `docs/reference/mcp-tools.md`
- [x] 3.9 Add the `mcp-server` MODIFIED delta for the changed tool contracts (breaking `get_neighbors` shape)

## 4. Config & CLI

- [x] 4.1 Add config `mcp.maxRequestNodes` and `mcp.requestTimeout` — `Graphos.Domain.Config.MCP` wired into `GraphosConfig` (`gcMcp`), the graphos.yaml loader and `graphos --mcp`
- [x] 4.2 Document defaults in tool descriptions — `allTools` descriptions and `docs/reference/mcp-tools.md` ("Request limits")

## 5. Verification

- [x] 5.1 `cabal build --flag dev` with `-Werror` — `devenv shell -- cabal build all` (cabal.project.local `flags: +dev`) clean
- [x] 5.2 `cabal test` green — `devenv shell -- cabal test graphos-test`
- [x] 5.3 MCP smoke test on a mega-community graph: `get_community`/`get_neighbors`/`select_context` return bounded results, no `-32001` — synthetic 45,000-node graph, one 45,000-member community, a hub with 40,000 neighbours: all calls answered in one 8 s session (4 s of it loading; 18 s before the bridge set and community index were precomputed), `select_context` capped (`expansion_omitted` 40,000); the previous build gave no answer to the same `select_context` within 120 s
