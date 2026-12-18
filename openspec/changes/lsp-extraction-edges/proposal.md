# lsp-extraction-edges

## Why

The reporter of `lsp-call-hierarchy-coverage` also saw "Build drops: 142 of 154 edges with
unknown endpoints" on a 30-method repro and 15,384 of 18,797 on solario-core, with no way to tell
which. Reading `graphos-lsp-extract` 079531d and rerunning the repro on 2026-12-16 (162 drops,
`call_hierarchy_max_symbols: 0`) gives three causes in `Graphos.LSP.Extraction`. Together they
remove almost everything except `calls` edges from an LSP graph:

1. **No file node.** `symbolTreeToEdges` links each symbol to `takeWhile (/= '.')` of the file's
   base name (`ports`), an id no node carries, and `extractViaLSP` emits no `Module` node. All 92
   file→symbol `contains` edges of the repro are dropped, and an LSP file has no module to group
   by, cluster by or link imports to.
2. **Nesting keeps one child.** `buildHierarchyEdges` pushes the child in place of its parent
   (`go (sym : ps)`), so the second child no longer finds the parent on the stack. The repro's
   interface and object literal keep 1 `contains` edge each instead of 30.
3. **References point nowhere.** `parseRefLocation` makes the edge go *from* the asked symbol *to*
   `<file>_ref_<line>`, a node that is never created. The spec says a reference edge goes from the
   referencing node to the referenced node. All 70 remaining drops are these edges.

The graph is still built, so nothing fails; it is only much poorer than the server's answers.

## What Changes

- `extractViaLSP` emits one `Module` node per file, with the id the tree-sitter extractors use for
  that file, and a `contains` edge from it to each top-level symbol.
- Parent→child `contains` edges keep the parent on the stack: every child gets its edge.
- A `textDocument/references` location becomes a pending reference (file, line, character, target
  symbol). After every LSP file of the build is extracted, Graphos resolves it to the innermost
  node of that file whose line span holds the location, or to the file's `Module` node, and emits
  `references` from that node to the asked symbol. A location in a file outside the build
  produces no edge and is counted.
- On the repro, a build has 0 edges with unknown endpoints.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `lsp-edge-extraction`: the reference-edge rule is restated (source = enclosing node of the
  location), and file and nesting `contains` edges get requirements of their own.

## Impact

- `graphos-lsp-extract`: `symbolTreeToEdges`, `buildHierarchyEdges`, `parseRefLocation`, a module
  node builder, a new exported `PendingReference` type. Minor version bump (0.2.0: the
  `extractViaLSP` result changes shape).
- Graphos: `UseCase/Extract/LSP.hs` collects pending references and resolves them after the LSP
  pass, before Build. Node ids of LSP symbols are unchanged; LSP graphs gain `Module` nodes,
  `contains` and `references` edges, so clusters and reports of LSP builds change.
