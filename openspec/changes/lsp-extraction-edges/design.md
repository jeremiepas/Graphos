## Context

`graphos-lsp-extract` 079531d builds an `Extraction` per file in `extractViaLSP`: nodes from
`documentSymbol`, `contains` edges from `symbolTreeToEdges`, `references` from
`extractReferencesAt`, `calls` from `extractCallHierarchyWith`. Graphos merges every extraction and
drops edges whose endpoints are not nodes (`buildGraphWithStats`). Three defects send most LSP
edges to that drop (proposal, Why). Calls survive because both ends are symbol nodes built with
`makeNodeId`.

## Goals / Non-Goals

**Goals:**

- An LSP build of the repro drops 0 edges.
- Reference edges mean "this code refers to that symbol", from a real node.

**Non-Goals:**

- Raising the 10-symbol reference cap. The calls edges carry the blast-radius use case; a later
  change can align the reference cap with `call_hierarchy_max_symbols` if needed.
- Merging LSP and tree-sitter graphs of the same file.

## Decisions

### D1. Module id shared with tree-sitter

The `Module` node takes the id the tree-sitter path gives the same file (the library exports a
`moduleNodeId :: FilePath -> NodeId` that Graphos also uses), so imports resolved by Graphos and
LSP symbols meet on one node. Rejected: a new `lsp:` module id. It would split a file into two
modules whenever two extractors touch it.

### D2. Resolve references after the LSP pass, in Graphos

The enclosing symbol of a location in another file is known only once that file is extracted.
The library returns `PendingReference { prFile, prLine, prChar, prTarget }` in a new field of its
result; Graphos resolves them in `UseCase/Extract/LSP.hs` with an interval index per file built
from the extracted nodes' `nodeLineStart`/`nodeLineEnd`. Rejected: asking the server for the
referencing file's symbols on the spot. That opens extra files, doubles requests, and the order of
files decides which edges exist. Rejected: keeping a synthetic `ref_<line>` node. It adds
thousands of nodes no one can name.

### D3. Line granularity

The innermost span is chosen by lines, then by the narrowest span on a tie. Character positions
are kept in the pending record for a later refinement, but symbol nodes carry lines only today.

### D4. Fix the stack, keep the sweep

`go (sym : parent : ps)` after an edge instead of `go (sym : ps)`; the O(S log S) sweep stays.

## Risks / Trade-offs

- [LSP graphs change shape: more edges, new Module nodes, different clusters] → CHANGELOG entry;
  graph.json schema is unchanged.
- [A reference on a line shared by two sibling symbols goes to the first] → D3 tie rule; rare in
  formatted code.
- [Library API break] → version 0.2.0 and a single Graphos pin bump.

## Migration Plan

Library release, then the Graphos pin. A cached LSP extraction from an older version is
invalidated by the extractor version already part of the cache key; if it is not, `--fresh` is
documented in the CHANGELOG.
