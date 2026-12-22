# build-drop-diagnostics

## Why

Stage 3 Build drops every edge whose source or target is not a node, and reports only a count:
`Build drops: N edges with unknown endpoints`. Field feedback (2026-12-16) had 142 of 154 edges
dropped on a small repro and 15,384 of 18,797 on solario-core, and the reporter "could not tell
which edges they were". The answer on the repro took reading the LSP library source
(`lsp-extraction-edges`). A count with no breakdown hides extractor bugs: a drop rate of 82% looks
the same as a handful of edges to a deleted file.

## What Changes

- The Build stage keeps, for each edge dropped for an unknown endpoint: edge id, relation, source,
  target, which end is missing (source, target or both) and the source file of the extraction
  that produced it.
- The INFO line stays, and is followed by a breakdown by relation and missing end, largest first
  (at most 10 rows).
- `--verbose` logs every dropped edge at DEBUG, one line each.
- The full list is written to `<output>/cache/build-drops.jsonl` on every build, replaced each
  time; no file is written when nothing was dropped.
- When more than half of the edges are dropped, the summary is a WARN.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `01-full-pipeline`: Stage 3 Build reports what it dropped, not only how many.

## Impact

- `UseCase/Build.hs`: a drop record next to the existing counts (a pass over the merged
  extraction's edges against its node map; `Graphos.Graph.buildGraphWithStats` is not changed).
- `UseCase/Pipeline/Core.hs`: breakdown and DEBUG lines, JSONL write through the existing atomic
  writer.
- Docs: troubleshooting entry "Build drops" in the how-to guides.
- Cost: one extra pass over edges; the JSONL size is bounded by the dropped edge count (about
  3 MB for the solario-core case).
