## 1. Fixtures and properties, red first

- [ ] 1.1 Store the module dependency graphs of the three measured corpora as fixtures (`tests/fixtures/bunch-hierarchy/*.tsv`: file pairs and weights, no source code) with the level-1 partition each gives at seed 0; verify each fixture loads into a `FileMDG` with the file and pair counts of the proposal.
- [ ] 1.2 Write `tests/Graphos/Domain/Community/BunchHierarchySpec.hs` with QuickCheck properties on random `FileMDG`s (checks first: the suite builds and these fail): nesting, strictly decreasing cluster counts, level 1 equal to `bunchCluster`, determinism under node permutation, isolated clusters alone; verify with `cabal test`.
- [ ] 1.3 Add the example cases of the spec: the weight-3 cluster graph, a level that does not coarsen, a graph with no edge, the three stop rules; verify they fail for the right reason.

## 2. The cluster graph and the level loop

- [ ] 2.1 Add `clusterGraph :: FileMDG -> VU.Vector Int -> FileMDG` built with `mdgFromPairs` from the file graph and an assignment, nodes indexed by ascending smallest member file; verify the weight case and the "no crossing edge" case.
- [ ] 2.2 Add `HierarchyConfig` (levels as a count or auto, target cluster count) and `BunchLevel` (assignment of files, cluster count, MQ, parents); verify `cabal build --flag dev`.
- [ ] 2.3 Implement `bunchHierarchy`: isolated nodes set aside, search on the rest with the configured population and seed, composition with the level below, the "strictly fewer clusters" rule, the stop rules, canonical numbering; verify every property and case of group 1 passes.
- [ ] 2.4 Check what level 1 does today with a file that has no edge and write the answer in the module header; verify with a test that pins the behaviour.

## 3. Options and the community level

- [ ] 3.1 Add `clustering.bunch.levels`, `clustering.bunch.target_clusters` and `clustering.bunch.level` to `Domain/Config/Clustering.hs` with their validation (levels ≥ 1 or `auto`, target ≥ 1, level ≥ 1); verify the configuration tests.
- [ ] 3.2 Add `--bunch-levels`, `--bunch-target-clusters` and `--cluster-level` to `CLI/Parser.hs`, overriding the configuration; verify `graphos --help` lists them and a parser test reads each.
- [ ] 3.3 In `UseCase/Cluster.hs`, build the hierarchy after level 1 when more than one level is asked, and push the chosen level to the symbols; verify "Communities at level 2" and "A level beyond the last".
- [ ] 3.4 Report the level options as not applied when Bunch falls back to Leiden; verify "Leiden fallback".
- [ ] 3.5 Verify the default path is unchanged: a build with no level option gives a `graph.json` and a report identical to those of the commit before, on the Graphos repository itself.

## 4. Outputs

- [ ] 4.1 Write `community_hierarchy` in the JSON export when more than one level is kept, and read it in the loader into an optional field; verify the four scenarios of the `graph-json-contract` delta and the reader/writer key symmetry test.
- [ ] 4.2 Add the per-level lines and the community level to `GRAPH_REPORT.md`; verify "Three lines for three levels" and that a one-level report is unchanged.
- [ ] 4.3 Log once how many levels were kept and which rule ended the loop; verify the three "stop rules" scenarios read that line.

## 5. Comparison and documentation

- [ ] 5.1 Compare `--bunch-levels 3 --seed 0` on the three fixtures with the stopgap of `reference/` (cluster counts 45/14/5, 25/10/5 and 65/22/7): the counts may differ because isolated clusters are now kept alone; write the counts obtained and each difference in the pull request.
- [ ] 5.2 Measure the time of levels 2 and 3 against level 1 on the largest fixture and on the Graphos repository; write the numbers in the pull request.
- [ ] 5.3 Document the three options in `docs/reference/cli.md` and the section in `docs/reference/graph-json.md`; verify the documented example against a real build.
- [ ] 5.4 Add the change to `CHANGELOG.md`; verify `openspec validate bunch-hierarchy --strict`, `cabal build --flag dev` and `cabal test` pass.
