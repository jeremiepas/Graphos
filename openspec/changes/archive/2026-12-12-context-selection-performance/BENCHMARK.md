# select-context-timing results

Benchmark: `benchmarks/select-context-timing` (see its README). Times are
milliseconds, median / best of 11 runs after two warm-up runs, for
classification plus selection with the recency boost on and the MCP default
node cap (5000); graph loading, analysis and formatting are excluded.

## Reference machine

- Date: 2026-12-12
- CPU: AMD Ryzen AI 9 HX 370 (24 threads), 62 GB RAM
- OS: Linux 6.18.56 (NixOS), devenv shell
- Compiler: GHC 9.10.3, cabal-install 3.16.1.0; library at cabal's default
  `-O1`, benchmark executable `-O2 -A64m`
- Base commit: `5524480d` (origin/main)

## Graphs

| Graph | Nodes | Edges | Communities |
| --- | ---: | ---: | ---: |
| synthetic 10k | 10,000 | 29,077 | 100 |
| synthetic 50k | 50,000 | 145,448 | 500 |
| synthetic 100k | 100,000 | 290,866 | 1,000 |
| `graphos-out/graph.json` (this repository, enriched) | 23,253 | 82,854 | 1,417 |

## Baseline (task 1.2, before any optimisation)

Run on `5524480d` with the benchmark's first version (the production entry
point as `handleSelectContextAt` called it: `classifyComplexity` then
`selectContextBoundedAt`). 10k: 5 runs; the others: 11 runs.

| Class | Query | 10k | 50k | 100k |
| --- | --- | ---: | ---: | ---: |
| Focused | `zephyrine` | 8.04 | 51.00 | 86.04 |
| ModuleLevel | `quasarite` | 8.15 | 53.66 | 95.39 |
| CrossModule | `nebulite pulsarite` | 61.59 | 922.35 | 1,723.60 |
| Architectural | `how does the architecture work` | 9.89 | 55.44 | 102.38 |
| Exploratory | `parse token` | 18.70 | 99.46 | 188.69 |

Real graph (`graphos-out/graph.json`, 23k nodes):

| Class | Query | Median |
| --- | --- | ---: |
| CrossModule | `selectContext` | 419.73 |
| Exploratory | `parse cypher query` | 70.91 |
| Exploratory | `relevanceScore budget` | 76.70 |
| Architectural | `how does the query pipeline work` | 27.32 |
| Exploratory | `graph community analysis` | 78.78 |

Where the time went (from reading the code and the per-class spread): the
path-based (CrossModule) strategy converted the whole graph to FGL on every
call (`shortestPath g` → `toCachedFGL`) and ran fgl's inductive `esp`; every
class paid three full label scans with `T.toLower` per label (the handler's
classification, selection's own classification and the strategy's match scan),
the node → community map rebuilt per call, a scan of every edge to select
edges, and per architectural call one degree sort per community.

## After (task 5.1)

Final run on the branch. "before" is the reference implementation (the
pre-change module, compiled from `tests/`) timed in the same run; "per call"
is the graph-taking entry point (`selectContextBoundedAt`, which prepares a
context on every call); "prepared" is the path the MCP server takes (context
prepared once per state, `selectContextClassified`). All three returned
identical results for every query ("same: yes" in the raw output below).

Medians (ms), prepared path against the targets:

| Class | 10k before | 10k after | 100k before | 100k after | Target 10k / 100k |
| --- | ---: | ---: | ---: | ---: | --- |
| Focused | 8.92 | 1.14 | 97.06 | 6.32 | < 50 / < 200 — met |
| ModuleLevel | 9.28 | 0.70 | 92.30 | 5.85 | met |
| CrossModule | 58.15 | 1.08 | 1,553.83 | 14.01 | met |
| Architectural | 8.67 | 0.20 | 110.47 | 0.71 | met |
| Exploratory | 19.00 | 6.67 | 182.47 | 45.75 | met |

50k: 47.38 → 4.16 (Focused), 49.31 → 3.00 (ModuleLevel), 852.34 → 11.02
(CrossModule), 50.83 → 0.38 (Architectural), 87.91 → 24.79 (Exploratory).

Real graph (`graphos-out/graph.json`, 23k nodes): `selectContext`
(CrossModule) 372.43 → 9.03, the three Exploratory queries 63.52 → 22.77,
66.97 → 31.99, 70.85 → 29.62, `how does the query pipeline work`
(Architectural) 24.23 → 0.40.

One-off cost of a fresh prepared context (lowercased labels, timestamps,
community maps, bridges, representatives, successor table — measured as the
first call of each of the five queries): 33 ms at 10k, 253 ms at 50k, 438 ms
at 100k, 185 ms on the real graph. The MCP server pays it once after loading
and after each mutation or recorded conversation (the history-view context
only when `include_history` is used), spread over the first calls that need
each structure.

The graph-taking entry point prepares a context per call, so at 50k–100k
nodes its Focused and ModuleLevel calls are 5–20% slower than before (the
preparation scans every node once more); every other class is faster, the
path-based one by 5×. Callers that select repeatedly should prepare once.

What remains per call on the prepared path: one pass over the lowercased
labels with `T.isInfixOf` (about 5 ms at 100k nodes, the floor of the
Focused and ModuleLevel rows) and work proportional to the matches and
candidates — the Exploratory query `parse token` matches about 10% of the
nodes and scores each of them. A substring (n-gram) index would remove the
pass; it is not needed for the targets.

### Brute-force embedding ranking (design D4)

Cosine of a 768-dimension query vector against every node vector, top 10:

| Nodes | Median | Best |
| ---: | ---: | ---: |
| 10,000 | 90.4 | 89.5 |
| 50,000 | 458.0 | 454.2 |
| 100,000 | 941.1 | 893.5 |

Linear in the node count. The `semantic-node-search` target (under 100 ms at
10k nodes) holds, barely; at 50k and 100k nodes brute force is 4.6× and 9.4×
over that budget, which is the recorded trigger for proposing an approximate
index once graphs of that size use semantic search.

### Raw output

```text
select-context-timing — linux-x86_64, ghc 9.10, 11 runs (median / best, ms)

== synthetic graph: 10000 nodes, 29077 edges, 100 communities (build 133 ms, analysis 203 ms)
   prepare (once per state change: first call of each query on a fresh context): 33.4 ms
   class          query                                 nodes before (reference)    after, per call    after, prepared same
   Focused        "zephyrine"                              10     8.92 /    8.30     7.63 /    7.49     1.14 /    1.12 yes
   ModuleLevel    "quasarite"                              30     9.28 /    8.67     7.77 /    7.67     0.70 /    0.69 yes
   CrossModule    "nebulite pulsarite"                     36    58.15 /   56.92    21.37 /   20.54     1.08 /    1.03 yes
   Architectural  "how does the architecture work"         40     8.67 /    8.44     5.97 /    5.89     0.20 /    0.18 yes
   Exploratory    "parse token"                            40    19.00 /   18.66    14.49 /   14.27     6.67 /    6.50 yes
   brute-force embedding ranking (10000 x 768, top 10): 90.4 / 89.5 ms

== synthetic graph: 50000 nodes, 145448 edges, 500 communities (build 785 ms, analysis 1500 ms)
   prepare (once per state change: first call of each query on a fresh context): 253.0 ms
   class          query                                 nodes before (reference)    after, per call    after, prepared same
   Focused        "zephyrine"                              10    47.38 /   46.57    54.91 /   51.89     4.16 /    3.69 yes
   ModuleLevel    "quasarite"                              30    49.31 /   44.61    50.65 /   50.18     3.00 /    2.89 yes
   CrossModule    "nebulite pulsarite"                     50   852.34 /  845.92   167.41 /  166.01    11.02 /   10.73 yes
   Architectural  "how does the architecture work"         40    50.83 /   48.68    33.28 /   32.30     0.38 /    0.36 yes
   Exploratory    "parse token"                            40    87.91 /   87.18    75.85 /   74.29    24.79 /   24.44 yes
   brute-force embedding ranking (50000 x 768, top 10): 458.0 / 454.2 ms

== synthetic graph: 100000 nodes, 290866 edges, 1000 communities (build 1730 ms, analysis 2907 ms)
   prepare (once per state change: first call of each query on a fresh context): 438.3 ms
   class          query                                 nodes before (reference)    after, per call    after, prepared same
   Focused        "zephyrine"                              10    97.06 /   93.84   112.52 /  106.01     6.32 /    6.16 yes
   ModuleLevel    "quasarite"                              30    92.30 /   90.99   113.13 /  106.50     5.85 /    5.44 yes
   CrossModule    "nebulite pulsarite"                     50  1553.83 / 1546.87   316.64 /  312.87    14.01 /   13.87 yes
   Architectural  "how does the architecture work"         40   110.47 /  105.52    69.21 /   67.70     0.71 /    0.66 yes
   Exploratory    "parse token"                            40   182.47 /  178.80   158.82 /  156.96    45.75 /   44.35 yes
   brute-force embedding ranking (100000 x 768, top 10): 941.1 / 893.5 ms

== graphos-out/graph.json: 23253 nodes, 82854 edges, 1417 communities
   prepare (once per state change: first call of each query on a fresh context): 185.2 ms
   class          query                                 nodes before (reference)    after, per call    after, prepared same
   CrossModule    "selectContext"                          50   372.43 /  369.56    84.96 /   80.80     9.03 /    8.25 yes
   Exploratory    "parse cypher query"                     40    63.52 /   62.15    52.43 /   51.84    22.77 /   22.37 yes
   Exploratory    "relevanceScore budget"                  40    66.97 /   65.42    60.18 /   57.70    31.99 /   29.62 yes
   Architectural  "how does the query pipeline work"       40    24.23 /   23.45    14.66 /   13.82     0.40 /    0.38 yes
   Exploratory    "graph community analysis"               40    70.85 /   68.34    60.73 /   59.49    29.62 /   28.58 yes
```
