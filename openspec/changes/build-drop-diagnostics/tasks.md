## 1. Record

- [x] 1.1 Add `DroppedEdge` and `droppedEdges` to `UseCase/Build.hs`. Verify: property test that `length (droppedEdges ex)` equals the library's unknown-endpoint count for generated extractions.
- [x] 1.2 Add `dropBreakdown :: [DroppedEdge] -> [(Relation, MissingEnd, Int, EdgeId)]` (top 10, largest first). Verify: unit test of the scenario "Breakdown names relation and missing end".

## 2. Report

- [x] 2.1 Log the breakdown after the `Build drops:` line, WARN above one half. Verify: pipeline test capturing log lines for the 154/142 case.
- [x] 2.2 Log one DEBUG line per dropped edge under `--verbose`. Verify: log-capture test.
- [x] 2.3 Write or remove `cache/build-drops.jsonl` through the atomic writer. Verify: two-build test (drops then none).

## 3. Docs

- [ ] 3.1 Troubleshooting entry "Build drops" in `docs/how-to/`: what each missing-end group usually means and how to read the JSONL. Verify: doc reviewed. (Written as the section "Troubleshooting: Build drops" of `docs/workflows/01-full-pipeline.md`; awaiting review.)
- [x] 3.2 CHANGELOG entry. Verify: present.
