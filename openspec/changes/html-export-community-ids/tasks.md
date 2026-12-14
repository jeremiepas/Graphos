## 1. Single community assignment

- [x] 1.1 Regression test: `ClusterOnlySpec` "graph.html carries the same community ids as graph.json" (`--cluster-only` and full build), failing before the fix (every payload node `-1`)
- [x] 1.2 Replace `coEnrichedGraph`/`coGraphToWrite` with one joined `coGraph` in `clusterGraph`, `writeClusterOutput`, the full build and `--cluster-only` export calls; verify 1.1 passes
- [x] 1.3 Same for the watch tick (`tickClusterOutput`) and the single-file ingest export
- [x] 1.4 Check the other exporters (Obsidian, canvas, GraphML, SVG, Cypher, Neo4j/Memgraph push) for a dependency on node community ids; record the result in the proposal

## 2. Docs and verification

- [x] 2.1 CHANGELOG.md Unreleased entry naming GH #404
- [x] 2.2 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
