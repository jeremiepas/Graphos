## Context

See proposal.md for the motivation and the measurement. Current state, on `main` at
`10b8ac9` (v0.3.1):

| # | Observation | Evidence |
|---|---|---|
| M1 | Haskell files go to a line-based parser, never to the tree-sitter converter | `UseCase/Extract/TreeSitter.hs` (`haskell` guard) |
| M2 | Every top-level Haskell declaration carries `line_start`, `line_end` and `signature`; the parser classifies each line (code, indented, comment, pragma, CPP) and knows where a type signature ends | `UseCase/Extract/Haskell.hs` (`parseHaskellDecls`, `classifyLines`), change `function-source-access` |
| M3 | Declaration node ids are `<directory hash>_<name>`; two files of one directory that declare the same name share an id, and the merge keeps the node with a line span | `haskellStubNodesWith`, `Graph.Core.preferDeclared` |
| M4 | `parseHaskellImports` returns module names only; `qualified` is skipped and `as` aliases are dropped | `UseCase/Extract/Haskell.hs` |
| M5 | Tree-sitter `calls` edges carry confidence 0.9; the semantic edge filter drops edges under 0.7 | `TreeSitter/Convert.hs` (`mkCallEdge`), `UseCase/FormatContext.hs` (`isAmbiguousEdge`) |
| M6 | `function-call-graph` (D2) adds pending call records to `Extraction` (caller, import target, callee name) and resolves them in the Build use case against the merged node set | `openspec/changes/function-call-graph/design.md` |

## Goals / Non-Goals

**Goals:**

- Give Haskell graphs `calls` edges good enough for `callers` / `callees`, offline.
- Prefer a missing edge to a wrong one: an unresolvable or ambiguous name gives nothing.

**Non-Goals:**

- Scope analysis: a local binding that shadows a top-level name is not detected (see
  Risks).
- A second resolution pass: cross-file edges use the one `function-call-graph` adds.

## Decisions

### D1 — Read bodies through the declaration ranges, with the existing line classifier

A function's body is its range minus the type signature head, read from the classified
lines: comment, pragma and CPP lines are dropped, then line comments, block comments and
string and character literals are removed from the remaining code before tokenising. An
identifier is `[a-z_][A-Za-z0-9_']*` optionally preceded by a module qualifier
`([A-Z][A-Za-z0-9_']*\.)+`.

| Alternative | Why rejected |
|---|---|
| A Haskell parser (`ghc-lib-parser`, `haskell-src-exts`) | A heavy dependency for one heuristic, and CPP and extensions make it fail on real files; the line parser already handles this repository with a 100 % range sanity check. |
| The tree-sitter Haskell grammar | Moving Haskell to the converter changes every Haskell node id (rejected in `function-source-access` D1), and the grammar has no call node. |
| LSP call hierarchy | Needs a running server; that route is `lsp-project-session`. |

### D2 — Callees are function declarations only, matched by lower-case names

Only names of `Function` declarations are candidates. Upper-case identifiers are types,
classes or constructors and are never looked up. This removes the 1,093 type-level
mentions of the measurement by construction.

### D3 — Same-file edges in the extractor, cross-file through pending call records

The extractor knows every declaration of its file, so it writes same-file edges itself.
For a name not declared in the file it writes one pending call record per candidate
module, as `function-call-graph` D2 defines them: caller id, the import target (the
canonical module node id `mod_<Module>`), and the callee name. The Build use case
resolves the record to the declaration of that name in the file of that module, or
drops it.

To keep "two imported modules define it → no edge" (spec), the extractor writes a record
only when exactly one candidate module remains after the import filter below, and the
Build pass drops a record whose module file does not declare the name.

| Alternative | Why rejected |
|---|---|
| A Haskell-only corpus pass over all files | Duplicates the resolution `function-call-graph` adds, with its own merge-order issues. |
| Point unresolved calls at the module node | `function-call-graph` rejects exactly this (the callee is lost). |

### D4 — Import filter: aliases and qualification

`parseHaskellImports` is extended to return, per import, the module, whether it is
qualified, and its alias. An unqualified use `name` is a candidate for every
unqualified import (`import M`, `import M (name, …)`, `import M hiding (…)` minus the
hidden names); a qualified use `A.name` for every import whose alias, or module name when
there is no alias, is `A`. Import lists are honoured when present: `import M (f)` makes
only `f` a candidate from `M`.

Because the extractor does not know what an imported module declares, "exactly one
candidate module" is decided in the Build pass when more than one import is a candidate:
the extractor writes one record per caller, name and qualifier that carries the list
of candidate modules (`pcCandidates`), and the pass keeps the edge only when exactly one
of those modules declares the name. This is the only extension of the record shape; it
is fixed in task 3.1 against the shape `function-call-graph` merged (a count alone, as
first planned, cannot tell apart the records of `get` and `S.get` in one body).

### D5 — Confidence 0.8

Edges inferred from names carry confidence 0.8: above the 0.7 semantic filter, so
`callers` / `callees` and the semantic views keep them, and below the 0.9 of parsed
tree-sitter calls, so a consumer can tell them apart. The edge id uses the same
`<src>->call:<tgt>` scheme as tree-sitter call edges.

## Risks / Trade-offs

- [A local binding shadows a top-level name, for example `where go = …` in two
  functions while the file also declares `go`] → a false edge. Task 1.3 measures
  precision on a sample of 50 edges of this repository; the target is ≥ 90 %. If it is
  missed, binders on the left of `=` and `<-` inside the declaration are excluded before
  matching (one more pass over the same lines).
- [Record fields and functions share the name space] → a field selector named like a
  function of another module of the corpus resolves to it only through an import, so
  the import filter bounds the error.
- [Larger graphs] → about 6,000 edges on this repository, no node; acceptable against
  the 134,000 edges it already has.

## Migration Plan

Rebuild Haskell graphs. The extraction fingerprint changes (`haskellDecls` version), so
cached Haskell extractions are not reused. Older graphs keep loading; they have no
Haskell `calls` edges.

## Open Questions

- Should the Haskell edges also be produced for `Instance` method bodies (indented
  definitions inside `instance … where`)? They have no node of their own today, so the
  caller would be the instance node; deferred until someone needs it.
