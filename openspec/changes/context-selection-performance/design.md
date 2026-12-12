## Context

See proposal.md for the motivation. The proposal was written before
`mcp-request-resilience`, `mcp-mutable-graph-state` (#346) and
`temporal-context-scoring` (#344) merged; on the `main` this change starts
from (5524480d) some hot paths of the proposal were already gone, and the
measured baseline (`BENCHMARK.md`) points at the remaining ones:

| Per-call cost on `main` before this change | Status |
| --- | --- |
| `articulationPoints g` per strategy | Gone already: `analysisBridges` reads `Analysis.analysisArticulation` (mcp-request-resilience); still re-sorted per call |
| `relevanceScore` scanning the edge map per node | Gone already: outgoing edges are a key range of `gEdges` (mcp-request-resilience) |
| `get_community` articulation points and linear community scan | Gone already: `lgNodeComm` / `lgBridges` of the live state (mcp-mutable-graph-state) |
| `shortestPath g` converting the whole graph to FGL on every path-based call | **Dominant** (1.7 s at 100k nodes) |
| Two full label scans with `T.toLower` per label (classification in the handler and in selection, then the strategy's own scan) | Open |
| `nodeCommunityMap` rebuilt per call; community lookup by `elem` over every community | Open |
| `edgesWithin` scanning the whole edge map | Open |
| One representative per community sorted by degree per architectural call | Open |
| Capture timestamp parsed per scored node when the recency boost is on | Open |

Available precomputed structures:

| Structure | Where | Used by selection after this change |
| --- | --- | --- |
| Articulation points | `Analysis.analysisArticulation` | Yes, filtered and sorted once per state |
| Label index | `Domain.Graph.Index.GraphIndex` | No — it indexes whole words, selection matches substrings (see D5) |
| FGL traversal cache | `LiveGraph.lgCachedFGL` | No — path-based selection runs its own breadth-first search over a prepared successor table (D7) |
| Outgoing edges | key ranges of `gEdges` | Yes, for scoring and edge selection |
| Node → community | `nodeCommunityMap`, per call before | Built once per state, both with and without the chat community |

`mcp-mutable-graph-state` keeps the graph, communities and analysis of the
live state consistent (`LiveGraph`), so the prepared selection context is
rebuilt where that state is rebuilt.

Agent memory is also handled by the separate mnemo tool; this change stays in
Graphos because it only speeds up Graphos' own context selection over its code
graph.

## Goals / Non-Goals

**Goals:**

- Remove per-call whole-graph work from selection.
- Measured, recorded latency at 10k, 50k and 100k nodes.
- Bit-for-bit identical results.

**Non-Goals:**

- Changing scoring or strategy choice.
- HNSW or any approximate index (deferred, see D4).
- Request caps and timeouts (`mcp-request-resilience`).

## Decisions

### D1 — Selection takes a prepared context record (UseCase)

A `SelectionContext` (`UseCase.SelectContext`) bundles the graph, its
communities (chat community included), the analysis and everything derived
from them that does not depend on the query: lowercased labels, parsed
capture timestamps, a successor table for shortest paths, the bridge list and set, every
community of each node, and per view (with or without the chat community) the
node → community map, community labels and architectural candidates. Its
derived fields are lazy: each is built on first use and shared by every later
call on the same context. `prepareSelection` builds one;
`withSelectionCommunities` swaps communities and analysis while keeping the
graph-derived fields (used when a conversation changes community 0 but not
the code graph).

The live state holds two of them (`LiveGraph.lgSelection` over the code graph,
`lgHistorySelection` over the history view), rebuilt by `mkLiveGraph`,
`refreshDerived` and `addConversationLive`; the MCP `select_context` handler
picks one by `include_history` (`handleSelectContextPrepared`). The
graph-taking entry points (`selectContextBoundedAt` and friends) keep their
signatures and prepare a context per call.

*Updated from the proposal:* the context lives in `LiveGraph` (UseCase), not
in the MCP server record, so the change stays out of the server's startup and
conversation-loading code. Alternative: memoise inside `selectContext` —
rejected, Haskell has no cheap cross-call memoisation without IO, and passing
prepared data is explicit.

### D2 — Reference implementation kept for equivalence tests

The pre-change module is copied verbatim into the test-only
`tests/Graphos/UseCase/SelectContextReference.hs`. QuickCheck
(`SelectContextEquivalenceSpec`) compares reference and optimised selection —
classification, the graph-taking entry point, a prepared context reused across
calls, swapped communities, shortest paths against fgl's `esp` for every node pair, the per-strategy entry points,
`relevanceScore`, and the live state across `addConversationLive` and
`refreshDerived` — on random graphs with dated nodes (several timestamp
forms, some unparsable), the recency boost on and off, nodes in several
communities, stale community members, empty communities, collapsed nodes,
custom articulation lists, every expansion cap and every budget class.
Coverage of every complexity class and of a found path is required
(`checkCoverage`). A deterministic 3,000-node graph and, when present, a real
`graph.json` are compared on fixed queries. The generator is this spec's own
(the temporal spec's undated generator has no timestamps or multi-community
nodes). Alternative: golden files only — rejected, they cover a handful of
graphs.

### D3 — Benchmark as an explicit cabal benchmark (Infrastructure-free)

`benchmarks/select-context-timing` follows the `nway-fold-timing` pattern: not
built by `cabal build all` or `cabal test`, run with `devenv shell -- cabal bench
select-context-timing`. Graphs are generated with a fixed seed (splitmix64),
three links per node, 80% inside a planted community of 100 nodes and 20% by
preferential attachment (heavy-tailed degrees, connected graph), 1% of the
nodes dated. It times three arms per query: the reference implementation
(compiled from `tests/`), the graph-taking entry point and a prepared context,
and checks that the three results are identical. `--graph FILE` adds a real
`graph.json`.

*Updated from the proposal:* communities are planted by the generator instead
of computed with Leiden — selection only reads the community map, and Leiden
on 100k nodes would dominate the benchmark's run time without changing what
is measured. Alternative: a test with a time assertion — rejected, flaky on CI
runners.

### D4 — HNSW deferred with a recorded trigger

Brute-force cosine is O(N × d); the benchmark also times it at 50k and 100k
nodes. An approximate index is proposed separately only if that exceeds the
`semantic-node-search` latency target at the graph sizes users have.
Alternative: adopt HNSW now — rejected, a new native dependency for an
unmeasured need.

### D5 — Labels matched by substring over precomputed lowercase labels

Selection matches a query term anywhere in a label (`T.isInfixOf`), while
`GraphIndex.giLabelIndex` maps whole lowercased words to nodes; answering
substring queries from it would change which nodes match. The prepared
context instead holds every label lowercased once, and one pass over it per
call yields the matching nodes with their match counts, shared by
classification and the strategy (`selectContextClassified`, which the handler
uses so it no longer classifies twice). A substring index (n-grams) would make
the pass sublinear; it is not needed for the targets (see `BENCHMARK.md`).

### D6 — Edge selection and scoring through key ranges of `gEdges`

Outgoing edges of a node are a contiguous key range of `gEdges` (keyed by
`(source, target)`); both relevance scoring (already, since
mcp-request-resilience) and edge selection now read those ranges for the
selected sources in ascending order, which yields exactly the order of a scan
of the whole edge map. `gAdjFwd` is not used: on an undirected graph it may
list neighbours whose edge is keyed the other way, and the range keeps the
edge values without a second lookup.

### D7 — Shortest paths by breadth-first search over a successor table

Path-based selection called `shortestPath g`, which converts the whole graph
to FGL (`toCachedFGL`) on every call and then runs fgl's `esp`, an inductive
search that decomposes the graph node by node — 1.6 s per call at 100k nodes,
and still about 300 ms with a cached FGL. The prepared context holds instead a
successor table indexed by node position in `gNodes`, built from `gEdges`
exactly as `toCachedFGL` embeds them (each edge, plus its reverse on an
undirected graph), each list ascending. `selectionShortestPath` runs a
breadth-first search over it with an unboxed visited/predecessor array and
stops when the target is reached. It returns the path `esp` returns: `esp`
dequeues paths in FIFO order and expands a node's successors in ascending
index order, so a node's predecessor is the first visited node that reaches
it — the rule this search applies. A property compares the two on every node
pair of random directed and undirected graphs. This keeps fgl's inductive
algorithms off the request path (they are already banned on enriched graphs
for analysis). Alternative: reuse `LiveGraph.lgCachedFGL` — rejected, `esp`
over it still exceeded the 200 ms target at 100k nodes.

## Risks / Trade-offs

- [Optimisation changes tie order] → the equivalence property compares order;
  the label pass iterates in node id order, as the scan of `gNodes` did, and
  the stable sorts are unchanged.
- [A stale prepared context] → every `LiveGraph` constructor and update
  rebuilds both contexts; the equivalence spec checks them after a
  conversation and a structural refresh. Code that builds a `LiveGraph` by
  record update must rebuild `lgSelection`/`lgHistorySelection` as well.
- [Memory] → the lowercased labels (and, when `include_history` is used, the
  history view's) stay in memory with the state: a few MB at 100k nodes.
- [Every `add_conversation` re-prepares the history context] →
  `addConversationLive` keeps the code-graph context (only its community data
  is rebuilt) but prepares a new context over the new history view, whose
  lowercased labels, timestamps and successor table are rebuilt on the next
  `include_history=true` call — a whole-graph cost (a few hundred ms at 100k
  nodes) per recorded conversation, noticeable in chatty sessions. Follow-up:
  extend the history context incrementally from the code context plus the
  overlay's nodes and edges. `refreshDerived` with an empty overlay shares the
  code context instead of preparing a second one.
- [First call after a state change pays the preparation] → measured as the
  "prepare" line of the benchmark.
- [Reference machine differs from CI] → targets are checked on the recorded
  machine; CI only builds the benchmark.

## Verification

`devenv shell -- cabal build --flag dev`; `devenv shell -- cabal test
graphos-test` (equivalence property and regression fixtures); `devenv shell --
cabal bench select-context-timing`, results in `BENCHMARK.md` with date and
hardware.
