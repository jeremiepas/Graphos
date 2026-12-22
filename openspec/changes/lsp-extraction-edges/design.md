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

## Implementation notes

- **D1, where the id function lives.** The tree-sitter module id is built in
  Graphos (`Infrastructure.Extract.TreeSitter.Core.makeNodeId` with
  `extractedSourceFile`, used by `Imports.pythonModuleId`), which the library
  cannot depend on. `moduleNodeId` is therefore written in
  `graphos-lsp-extract` (`Graphos.LSP.Extraction`), with the same layout
  and stem rules (full file name for C/C++, shell, HCL and COBOL; name and a
  dot for an extensionless file; base name otherwise). Graphos uses it for
  the module fallback of reference resolution, and
  `tests/Graphos/UseCase/LSPExtractionEdgesSpec.hs` checks it against the
  tree-sitter id by a property over generated `.ts`, `.py` and `.hs` paths
  and against the Module node tree-sitter really emits for a `.ts` and a
  `.py` file. graphos-types was left unchanged.
- **The `Module` node's lines are 0-based** (0 to line count − 1), like the
  LSP symbol nodes it sits with, so the reference resolver compares like
  with like. It has a line span, so the import resolver treats it as the
  file's own module node, not a placeholder.
- **Resolution scope.** The interval index covers the nodes of every LSP
  extraction of the build (all server groups). A location in a file with no
  LSP `Module` node (outside the build, or extracted by another route) is
  counted as outside the build. A reference whose holder is the asked symbol
  itself (recursion) gives no edge.
- **Plumbing.** `extractViaLSP` returns `LSPExtraction { lxExtraction,
  lxPendingReferences }`; `extractGroup` returns `LSPGroupResult`; the
  extraction stage calls `finishLSPPass` once every group is extracted and
  before accumulation, which appends one edge-only extraction with the
  resolved `references` edges. `extractFromFile` (single file) resolves
  against its own nodes.
- **workspace/symbol path.** Its nodes are built for the pseudo-file
  `<workspace>`, so it keeps nesting edges only (`symbolNestingEdges`) and
  gets no `Module` node; that path is unchanged otherwise.
- **The Haskell parser fallback** now triggers when an LSP extraction has no
  node other than its `Module` node (it used to test for no node at all).
- **Cache (2.4).** LSP extractions never enter the extraction cache
  (`UseCase/Extract/Core.hs`: only tree-sitter, command and stub files
  consult it), so a library upgrade re-extracts every LSP file.
