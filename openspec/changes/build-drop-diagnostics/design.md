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
