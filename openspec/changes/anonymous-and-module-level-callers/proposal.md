## Why

`graphos callers` (change `function-call-graph`) answers "who calls this function" only
for calls written inside a *named* function. Issue #304, found in the review of #303,
lists shapes where the call is lost. Rebuilt on the head of `openspec/function-call-graph`
(`5ef4e50`) with a one-file TypeScript fixture, at `function` and `fine` granularity:

| Source in `a.ts` | `calls` edges in `graph.json` | Expected caller |
|---|---|---|
| `function verdict(){}` and top-level `verdict(1);` | 0 | the module node `a.ts` |
| `const h1 = (x) => verdict(x);` | 0 (`Function:anonymous` is emitted) | `h1` |
| `export const handler = async () => { verdict(3); };` | 0 | `handler` |
| `[1].forEach(function (y) { verdict(y); });` | 0 | the module node `a.ts` |

The same shapes in `b.ts`, calling an *imported* `verdict`, give one edge,
`b.ts → verdict`: the calls of `h1` are attributed to the module, not to `h1`.

Two causes, not one:

1. **A binding whose value is a nameless function is never a caller.** The extractor
   gives a nameless function's calls to the enclosing caller, which for `h1` and
   `handler` is the module: the binding they are assigned to is never a source.
2. **The built graph keeps one edge per (source, target).** The module node already
   `contains` every top-level definition of its file, and `contains` outranks `calls`
   when two edges share both ends. Every same-file call made from module level is
   emitted by the extractor and then silently dropped by the graph.

Both specs already promise these edges: the `extraction` requirement names the module
as the source of a module-level call, and the `call-graph` requirement asks for an edge
for every call inside an emitted function. Fixing it before #303 ships keeps the two
new commands from answering "nothing calls it" for entry points called at the bottom
of their file (`main()`) and for every function called from arrow-style code
(handlers, components, hooks). On solario-core (`9f45bb2f5`) 169 top-level
`const x = (…) =>` functions sit beside 20,359 `function` declarations; on code bases
written in arrow style most functions have that shape.

## What Changes

- A nameless function or arrow function that is the value of a named binding
  (`const h1 = () => …`, `export const handler = async () => …`,
  `let f = function () {…}`) gives its calls the node of that binding as source, the
  node that `calls` edges *into* the binding already end on.
- A truly anonymous function (a callback passed as an argument, an IIFE,
  `export default () => …`) is never a caller: its calls go to the nearest enclosing
  caller, or to the module node when there is none, at every granularity.
- When the built graph collapses a `calls` edge into a stronger edge with the same two
  ends (`contains`, `imports`), the edge it keeps records that a call is also there,
  and `callers` / `callees` follow such an edge as a call. The kept edge's relation
  does not change.
- No node is added, removed or renamed. The call-edge cache version is bumped.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `call-graph`: "Call edges are emitted at function granularity" defines the caller of a
  call inside a nameless function and of a module-level call; "Callers and callees
  commands" and "A graph without call edges is reported as such" count a call recorded
  on a collapsed edge; a new requirement makes the built graph record a call absorbed
  by a stronger edge.
- `extraction`: "Tree-Sitter emits `calls` edges for call/new expressions" defines the
  source as the nearest enclosing *named* caller (a named function, or a binding whose
  value is a nameless function), and the module node otherwise.

## Impact

- **Code**: `Infrastructure/Extract/TreeSitter/Convert.hs` (`callEdgeTriples`: choice of
  the edge source); `Domain/Graph/Core.hs` (`keepStronger`: record the collapsed
  relation on the kept edge); `UseCase/Query.hs` (call traversal and the "no call
  edges" check); `UseCase/Extract/Core.hs` (`callEdgesVersion`).
  `UseCase/CallResolution.hs` is unchanged: pending calls carry the new sources as is.
- **Graph output**: new `calls` edges from `Variable`/`Constant` binding nodes; a
  `contains` or `imports` edge that absorbed a call carries an `also_relations` list in
  its `extra` object, an existing open field of `graph-json-contract`. No node change,
  no new relation.
- **Dependencies**: stacked on the open change `function-call-graph` (#303), which adds
  the `call-graph` capability and the code this change corrects.
- **Out of scope**: naming anonymous functions; object-literal members
  (`{ run: () => f() }`) as callers at `function` granularity, where they emit no node;
  keying the graph by relation; Haskell; LSP call hierarchy.
- **Issues**: #304.
