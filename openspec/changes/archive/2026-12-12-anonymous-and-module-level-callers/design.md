## Context

See proposal.md - Why for the problem. Measured on `openspec/function-call-graph` at
`5ef4e50`, binary built from that head, TypeScript fixtures:

| # | Observation | Evidence |
|---|---|---|
| M1 | One file `a.ts` with a top-level `verdict(1)`, `const h1 = (x) => verdict(x)`, `export const handler = async () => { verdict(3) }` and a `forEach(function (y) { verdict(y) })` callback: only `b → verdict` (from a named function) is in `graph.json`, at `function` and `fine` | `graph.json` edges of both builds |
| M2 | Same shapes in `b.ts` calling an imported `verdict`: one edge `b.ts → verdict`, and `graphos callers verdict` lists `b.ts (Module)` | build and `callers` output |
| M3 | A nameless definition does not drop the call: the walk keeps the enclosing source when `definitionBaseId` is `Nothing`, so the call goes to the module | `callEdgeTriples` (`enc'`), M2 |
| M4 | The edge source only changes on a function-boundary or module node; a `variable_declarator` is never a source, though `Variable:h1` is emitted and is the target of calls to `h1` (`callsCtxLocal`, and the label index of `CallResolution`) | `callEdgeTriples`, `collectCallsCtx`, `definitionKinds` |
| M5 | The graph keys edges by (source, target); on a collision `keepStronger` keeps the lower `relationPrecedence` (`contains` 0, `imports` 1, `calls` 4) | `Domain/Graph/Core.hs`, `buildGraphWithStats` |
| M6 | The module node `contains` each top-level definition of its file, so a same-file module-level call always collides with that edge and is dropped (M1 against M2) | M1, M2, M5 |
| M7 | The tree-sitter grammars emit a nameless function as `arrow_function`, `function` (TS/JS function expression), `generator_function_declaration` without a name, or Perl `subroutine`; Python `lambda`, Go `func_literal` and Rust `closure_expression` are not whitelisted and are already transparent to the walk | `apiSurfaceTypes`, `functionBoundaryTypes` |

The issue attributes the loss to `definitionBaseId` alone. M2 and M3 show the
extractor does emit an edge, from the wrong source (the module) for bindings, and M6
shows the graph then drops the same-file ones.

| Concern | Module | Layer |
|---|---|---|
| Edge source of a call | `Infrastructure/Extract/TreeSitter/Convert.hs` (`callEdgeTriples`) | Infrastructure |
| Edge collapse on a shared (source, target) | `Domain/Graph/Core.hs` (`keepStronger`, `buildGraphWithStats`, merge) | Domain |
| `callers` / `callees` traversal, "no call edges" check | `UseCase/Query.hs` | UseCase |
| Cache key of extracted call edges | `UseCase/Extract/Core.hs` (`callEdgesVersion`) | UseCase |

## Goals / Non-Goals

**Goals:**

- Every resolved call has a caller in the built graph, and `callers` lists it.
- The caller of code written as `const f = () => …` is `f`, the same node calls to `f`
  end on, so `callers f` and `callees f` talk about one node.

**Non-Goals:**

- Changing the one-edge-per-pair model of the graph (Lean seam `NoSelfLoops`, adjacency
  maps, community weights all rely on it).
- New node kinds, renamed nodes, or names invented for anonymous functions.
- Callers inside object literals at `function` granularity (`pair` is a `fine`-only
  type; those calls go to the enclosing caller).

## Decisions

### D1 — A caller is a named function or a binding of a nameless function

The source of a call is the nearest enclosing node, emitted at the granularity in use,
that is a *caller*: a function boundary with an identifier of its own (function,
method, constructor), or a named binding (variable declarator, field) whose value is a
nameless function of M7. The module node is the fallback. A nameless function is
transparent for the source at every granularity.

| Alternative | Why rejected |
|---|---|
| Any emitted named definition is a source (`const cfg = load()` gives `cfg → load`) | Contradicts the `extraction` rule that a module-level call belongs to the module; a value binding is not called, and its calls run once at load time, which is what the module stands for. |
| Keep the current rule (function boundaries only) | The issue: arrow-style code has no caller but the module. |

### D2 — (b) A nameless function bound to a `const` is called by the binding

`const h1 = (x) => verdict(x)` and `export const handler = async () => …` give
`Variable:h1 → verdict` and `Variable:handler → verdict`. The binding node is already
emitted at `function` granularity, carries the name a reader searches for, and is the
node that `calls` edges *into* `h1` end on (same-file through the local definition
index, cross-file through `CallResolution`'s label index, M4).

| Alternative | Why rejected |
|---|---|
| The `Function:anonymous` node is the source | Its label is the source text, its id depends on its line (`#L<n>`), and `graphos callers` would print "anonymous"; calls *to* `h1` still end on `Variable:h1`, so a path through `h1` would break in two. |
| Rename the arrow node after its binding (`Function:h1`) | Changes node ids of existing graphs, and puts two definitions labelled `h1` in one file: `CallResolution` (`definitionKinds` holds both `Function` and `Variable`) would then find two candidates and leave every cross-file call to `h1` on the module. |
| The module node (today's behaviour) | Loses exactly the information the issue asks for. |

### D3 — (c) A truly anonymous function is never a caller

A callback argument, an IIFE or `export default () => …` has no name to answer to. Its
calls go to the nearest enclosing caller (D1), or to the module. This extends the
existing `call-graph` rule for callbacks (`wrap → helper`) to `fine` granularity and to
module level, so both granularities agree.

| Alternative | Why rejected |
|---|---|
| `Function:anonymous` is the caller at `fine` | Not reachable by name, unstable id, and makes `fine` and `function` disagree for every callback. |
| Synthesise a name (`forEach$callback`, `default`) | An identifier absent from the source; a reader cannot search for it, and it would collide across files. |
| Drop the call | Today's bug for same-file module-level code. |

### D4 — (a) A module-level call: the module node, kept through the collapse

The extractor's source for a module-level call stays the module node, as the
`extraction` spec says. To keep the edge in the built graph (M6), `keepStronger` (Domain,
pure) still keeps the stronger edge, and when it drops a `calls` edge in favour of a
non-`calls` one it adds `calls` to the kept edge's `extra.also_relations`. The `callers`
/ `callees` traversal and the "no call edges" check (UseCase) treat such an edge as a
call edge. The JSON writer already emits `extra`, and the loader reads it back.

```
extract:  Module:a.ts --contains--> Function:verdict
          Module:a.ts --calls-----> Function:verdict
build:    Module:a.ts --contains{also_relations:[calls]}--> Function:verdict
callers verdict:  a.ts (Module), distance 1
```

| Alternative | Why rejected |
|---|---|
| Key the graph by (source, target, relation) | Every adjacency map, the Lean `NoSelfLoops`/support-graph seam, community weights and the HTML view assume one edge per pair; far wider than #304. |
| Let `calls` outrank `contains` | The containment tree (HTML levels of detail, `contains`-based scoping) would lose its edges to every top-level function its module calls. |
| Accept and document the loss | `main()` at the bottom of a script, the most common entry point, would have no caller. |
| A separate list of absorbed calls at the top of `graph.json` | A second place to keep in sync with edges for every consumer, for what fits in the edge's open `extra` object. |

The same mechanism covers a call left on an imported module node that collides with the
module's `imports` edge (an unresolved re-exported name): it becomes visible to
`callees` instead of being dropped.

### D5 — Bump the call-edge cache version

`callEdgesVersion` goes from `2` to `3` so per-file extractions cached with the old
sources are re-extracted.

| Alternative | Why rejected |
|---|---|
| Rely on file hashes | Unchanged files would keep the old sources until edited. |

## Risks / Trade-offs

- [More edges from module nodes raise their degree] → They were already emitted for
  cross-file calls (M2); same-file ones ride an existing edge, so the edge count does not
  grow for them.
- [Consumers that read `relation` only (Neo4j push, Cypher) do not see absorbed calls] →
  Recorded in `extra`, pushed as an edge property; a relation-only consumer keeps
  today's view. Documented in the `callers` help.
- [A binding's value can be a function in a wrapper (`const h = memo(() => f())`)] → Not
  a direct function value, so D3 applies and `f`'s caller is the enclosing caller; listed
  in the open questions.
- [`fine` previously could not attribute anything to an anonymous node either] → D3 keeps
  it that way on purpose; no edge moves away from a named source.

## Migration Plan

No data migration: rebuilding a graph picks up the new edges (D5 invalidates the
cache). Rollback is a revert; an older loader ignores `also_relations` in `extra`.

## Open Questions

- Should a binding whose value is a call wrapping a nameless function
  (`memo(() => …)`, `useCallback(() => …)`) also be the caller? Deferrable: it widens D1's
  list of value shapes without changing the requirements' wording ("whose value is a
  nameless function") or the tasks.

## Verification strategy

- `cabal build --flag dev` after each task group.
- `cabal test`: converter specs for D1–D3 on the fixture of M1 at `function` and
  `fine`; Domain specs for D4 (`keepStronger` records and round-trips through JSON);
  query specs for `callers` over an absorbed call and the "no call edges" check.
- Rebuild the M1 and M2 fixtures with the built binary: `graphos callers verdict` lists
  `a.ts`, `h1` and `handler`.
- Before/after build of solario-core at `function` granularity: node count equal; count
  of `calls` edges whose source is a `Variable` node (expected around the 169 top-level
  arrow functions' calls) and of edges carrying `also_relations`.
