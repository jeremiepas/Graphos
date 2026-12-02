## Why

"Function A calls function B" is not in any Haskell graph, and the two changes that add
call edges leave Haskell out: `function-call-graph` works on the tree-sitter converter,
which Haskell never reaches, and `lsp-project-session` needs a running
`haskell-language-server`. Since `function-source-access` (v0.3.1), every top-level
Haskell declaration knows its line range, so its body can be read without a parser.

Measured on 2026-11-28 on the graph of this repository (`main` at `10b8ac9`,
`--granularity function`), by matching the identifiers of each function body against the
Haskell declarations of the corpus:

| | Count |
|---|---|
| Haskell function declarations with a range | 2,851 |
| … whose body names at least one other corpus function declared in a single file | 1,830 |
| Candidate call edges, callee in the same file | 2,551 |
| Candidate call edges, callee in another file | 3,470 |
| Mentions skipped because the name is declared in several files | 757 |
| Mentions of types, classes and instances (not calls) | 1,093 |
| `calls` edges on Haskell nodes today | 0 |

## What Changes

- The Haskell extractor emits a `calls` edge from a function declaration to each
  function declared in the same file whose name appears in its body.
- A name declared in another file becomes a `calls` edge to that declaration when the
  caller's file imports the module that defines it; a qualified use (`M.name`) is
  resolved only against the module imported as `M`. A name that two imported modules
  define, or that no imported module of the corpus defines, gets no edge.
- Type signatures, comments, string literals, the declaration's own name and names of
  types, classes and data constructors never produce a `calls` edge.
- No node is added and no node id changes. `graphos callers` and `graphos callees`
  (from `function-call-graph`) work on Haskell graphs without change.

## Capabilities

### New Capabilities

- `haskell-call-graph`: `calls` edges between Haskell function declarations, inside a
  file and across files through imports, inferred from declaration bodies.

### Modified Capabilities

None. The `call-graph` capability of `function-call-graph` defines the `calls` relation,
the cross-file resolution in the built graph and the queries; this change only gives
Haskell files a source of call records.

## Impact

- **Depends on** `function-call-graph`: its pending call records and build-stage
  resolution carry the cross-file edges, and its `callers` / `callees` commands are the
  way to read them. This change is developed after that one is merged.
- **Code**: `UseCase/Extract/Haskell.hs` (body tokens, import aliases, same-file edges,
  pending records), its specs, and the extraction fingerprint.
- **Graph output**: about 6,000 more edges on this repository, no new node.
- **Out of scope**: type-level references (a function mentioning a type), instance
  method dispatch, names brought into scope by `RecordWildCards` or Template Haskell,
  and anything that needs a type checker; the LSP route stays `lsp-project-session`.
- **Issues**: #297 (the Haskell side).
