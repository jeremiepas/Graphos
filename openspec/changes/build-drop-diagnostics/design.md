## Context

`buildGraphFromExtractionsWithStats` (`UseCase/Build.hs`) calls `Graphos.Graph.buildGraphWithStats`
from the extracted `graphos-types` library, which returns only `(unknownEndpointDrops,
duplicateKeyDrops)`. The pipeline logs them on one INFO line (`Pipeline/Core.hs`, Step 3).
`--verbose` maps to DEBUG and `--debug` to TRACE in `Infrastructure/Logging.hs`.

## Goals / Non-Goals

**Goals:** say which edges were dropped and where they came from, at three levels of detail
(summary, verbose log, file).

**Non-Goals:** repairing the edges; listing duplicate-key collapses (they are not lost data).

## Decisions

### D1. Compute in Graphos, not in the library

A pure function `droppedEdges :: Extraction -> [DroppedEdge]` in `UseCase/Build.hs` checks each
edge against the merged node map. Its count must equal the library's `unknownEndpointDrops`; a
test asserts it. Rejected: extending `buildGraphWithStats` in `graphos-types`. It would bump a
published library for a diagnostic.

### D2. Source file from the edge's endpoints

`Edge` carries no source file. The record takes the `nodeSourceFile` of the endpoint that exists;
when both are missing it takes the file part of the edge id when present, else `unknown`.
Rejected: threading the file through `mergeExtractions`. It changes a hot path for a log.

### D3. JSONL in `cache/`, always written

Writing the file on every build costs one pass and makes the answer available after the fact, the
reporter's actual need. `cache/` already holds build byproducts and is not read by consumers of
`graph.json`. Rejected: a flag; a flag is found only after the build that needed it.

### D4. WARN above one half

Below that, drops are usually edges to excluded files; above it, an extractor is broken. The
threshold is a constant, not an option.

## Risks / Trade-offs

- [Large drop lists] → JSONL is streamed by the atomic writer; DEBUG lines appear only with
  `--verbose`.
- [Source file is a guess for both-missing edges] → the record says `unknown` rather than guess.

## Implementation notes (deviations)

- The reporting (log lines, JSONL write/removal) lives in a small module
  `UseCase/Pipeline/BuildDrops.hs` rather than inline in `Pipeline/Core.hs`, so the full
  build and the `--watch` tick (`Pipeline/Incremental.hs`) share it. The watch tick rebuilds
  the whole corpus into the same output directory, so it reports drops and refreshes
  `cache/build-drops.jsonl` too. The single-file `ingest` path and the post-inference rebuilds
  (inferred edges between existing nodes, which cannot drop for an unknown endpoint) are left
  unchanged; neither logged drops before.
- The `Build drops:` line now also says how many edges were handed to Build
  (`(of N handed to Build)`), which is the denominator of the WARN threshold. The breakdown rows
  are logged at the same level as the summary (WARN above one half), so a WARN-level log keeps
  them.
- "Edge id file part" (D2) is the text before the first `->` of the edge id when it has a `/` or
  a file extension and no `:`.
- Docs: there is no `docs/how-to/` directory; the how-to guides are `docs/workflows/`, so the
  troubleshooting entry is a section "Troubleshooting: Build drops" of
  `docs/workflows/01-full-pipeline.md`.
- Task 2.1 is verified at the `reportBuildDrops` level with a capturing logging port on a
  synthetic 154/142 extraction (a full pipeline run cannot be fed a synthetic extraction); the
  real-world run on the LSP repro is recorded in the PR.
