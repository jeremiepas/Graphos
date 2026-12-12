# search_semantic ranking latency (task 4.1)

Harness: `benchmarks/select-context-timing` (the context-selection-performance
benchmark), new line `search_semantic ranking`. It runs
`Graphos.UseCase.SemanticSearch.semanticSearch` on the benchmark's synthetic
graphs (fixed seed, communities of 100 nodes) with a 768-dimension vector on
every node, the query `"how does the parse token cache work"` and a fixed query
vector, top 10, default weights. The query embedding request is outside the
timed region (the requirement excludes it). Two warm-up runs, a GC before each
timed run, 21 timed runs.

```bash
devenv shell -- cabal bench select-context-timing \
  --benchmark-options="--sizes 10000 50000 100000 --runs 21 --no-reference"
```

Machine: linux-x86_64, AMD Ryzen AI 9 HX 370 (24 threads, single-threaded
run), GHC 9.10.3, library at cabal's default -O1, 2026-12-12.

| Nodes | Hybrid, median / best (ms) | Text only, median / best (ms) | Brute-force cosine of the earlier benchmark (ms) |
|------:|---------------------------:|------------------------------:|-------------------------------------------------:|
| 10,000 | **18.4** / 17.8 | 5.5 / 5.2 | 88.8 / 85.1 |
| 50,000 | 98.6 / 94.6 | 40.0 / 37.7 | 493.7 / 487.5 |
| 100,000 | 195.7 / 192.9 | 83.8 / 78.6 | 1059.7 / 978.6 |

Requirement "Search latency": median under 100 ms at 10,000 nodes × 768
dimensions. Met: 18.4 ms.

A first version computed the cosine with a `zip`/`foldl'` over unboxed
vectors and measured 103 ms at 10,000 nodes; it did not fuse into one unboxed
loop at the library's -O1. The cosine is now a strict index loop
(`cosineWithNorm`), with the query norm computed once per call, which is what
the table shows. The "brute-force cosine" column is the earlier benchmark line
(`Graphos.UseCase.Port.LLMPort.cosineSimilarity` with a full sort), left as it
was for comparison with BENCHMARK.md of context-selection-performance.

The design's non-goal holds: an approximate index is not needed at 10k. At
100k the hybrid ranking takes about 0.2 s per call, a quarter of it the text
pass (each label is lower-cased per call); that is the point to revisit if
graphs of that size become the common case.
