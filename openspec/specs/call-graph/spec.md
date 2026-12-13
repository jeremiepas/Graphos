# call-graph Specification

## Purpose
Record who calls whom: `calls` edges between functions (and module-level or bound-anonymous callers) across the supported languages, resolved within a file, through imports or includes, and counted rather than guessed when ambiguous, so `graphos callers`/`callees` and the MCP tools can answer call questions.

## Requirements

### Requirement: Call edges are emitted at function granularity

At `function` granularity the tree-sitter extractor SHALL emit a `calls` edge for every
call located inside the body of an emitted function, method or constructor, with the
same target and edge shape as at `fine` granularity, and for every call made at module
level. The source is the nearest enclosing caller that is emitted as a node at
`function` granularity, where a caller is a named function, method or constructor, or
a named binding (a variable, constant or field) whose value is a nameless function or
arrow function. A call inside a nested function or callback (`xs.map(y => helper(y))`)
is therefore attributed to the emitted caller around it, where `fine` attributes it to
the nested definition when that definition is a caller. A nameless function SHALL NOT
be the source of a `calls` edge at any granularity. A call with no enclosing caller
SHALL have the file's module node as its source. The
walk that collects call edges MUST descend into bodies that are opaque for node
emission. No node SHALL be emitted for a construct inside such a body. For a given file
without nested definitions, the set of `calls` edges whose two ends are nodes emitted
at `function` granularity SHALL be identical at `function` and `fine` granularity.

#### Scenario: Same-file call inside a body at function granularity

- **WHEN** a TypeScript file containing `function a() {}` and `function b() { a(); }` is extracted at `function` granularity
- **THEN** the extraction SHALL contain one `calls` edge from the node of `b` to the node of `a`, and no node for the call expression

#### Scenario: Function and fine granularity agree on call edges

- **WHEN** the same file, with no definition nested inside a function body, is extracted at `function` and at `fine` granularity
- **THEN** the `calls` edges between definition nodes SHALL be the same set in both extractions

#### Scenario: A call in a callback is attributed to the emitted function

- **WHEN** `function wrap() { return [1].map(y => helper(y)); }` and `function helper() {}` are extracted at `function` granularity
- **THEN** the extraction SHALL contain a `calls` edge from `wrap` to `helper`

#### Scenario: Node volume is unchanged

- **WHEN** a file is extracted at `function` granularity before and after this requirement
- **THEN** the set of emitted node ids SHALL be identical

#### Scenario: A const-bound arrow function is the caller

- **WHEN** `function verdict() {}` and `export const handler = async () => { verdict(); };` are extracted at `function` granularity
- **THEN** the extraction SHALL contain a `calls` edge from the node of `handler` to the node of `verdict`

#### Scenario: Callers of a function called from a const-bound arrow

- **WHEN** `graphos callers verdict --json` is run on a graph built at `function` granularity from `function verdict() {}` and `const h1 = (x) => verdict(x);`
- **THEN** the output SHALL list `h1` at distance 1

#### Scenario: A module-level call is attributed to the module

- **WHEN** `function verdict() {}` and the top-level statement `verdict(1);` are extracted at `function` granularity
- **THEN** the extraction SHALL contain a `calls` edge from the file's module node to the node of `verdict`

#### Scenario: A nameless function is never a caller

- **WHEN** a file containing a nameless function that calls a defined function is extracted at `fine` granularity, where the nameless function is emitted as a `Function:anonymous` node
- **THEN** no `calls` edge SHALL have that `Function:anonymous` node as its source

### Requirement: Built graph resolves an imported callee to its definition

The built graph SHALL end a call to an imported name on the definition of that name.
This applies when the import's target is a file of the corpus that emits exactly one
definition node with that name: the graph SHALL then contain a `calls` edge from the
caller's node to that definition node, and SHALL NOT contain a `calls` edge from that
caller to the imported file's module node for that call. When the target file is outside the corpus, emits no definition with that name,
or emits more than one, the edge SHALL keep the target the extractor gave it. When one
caller makes several calls into the same imported file, each resolvable call SHALL get
its edge to the definition, and the edge to the module node SHALL remain as long as at
least one of those calls does not resolve.
Resolution SHALL be name-based and SHALL NOT use type information.

#### Scenario: Cross-file call ends on the function

- **WHEN** `a.ts` exports `function verdict()` and `b.ts` contains `import { verdict } from './a.js'` and `function wrap() { return verdict(); }`, and both are built into one graph
- **THEN** the graph SHALL contain a `calls` edge from the node of `wrap` to the node of `verdict`, and no `calls` edge from `wrap` to the module node of `a.ts`

#### Scenario: Calls into one file that partly resolve

- **WHEN** `a.ts` exports `function verdict()` and re-exports `Missing` from another file, and `b.ts` imports both and calls them from `function wrap()`
- **THEN** the graph SHALL contain `wrap → verdict`, and the `calls` edge from `wrap` to the module node of `a.ts` SHALL remain for `Missing`

#### Scenario: Renamed import resolves through the binding

- **WHEN** `b.ts` contains `import { verdict as v } from './a.js'` and a function that calls `v()`
- **THEN** the `calls` edge SHALL end on the node of `verdict` in `a.ts`

#### Scenario: Callee outside the corpus keeps its target

- **WHEN** a function calls a name imported from a package that is not in the corpus
- **THEN** the `calls` edge SHALL keep the import target node the extractor emitted

#### Scenario: Ambiguous definition is not guessed

- **WHEN** the imported file emits two definition nodes with the callee's name
- **THEN** the `calls` edge SHALL keep the module node as its target

### Requirement: Callers and callees commands

The CLI SHALL provide `graphos callers <node>` and `graphos callees <node>`. Both SHALL
turn the argument into a node through `resolveNodeArg`, and SHALL render `NotFound` and
`Ambiguous` as the other node-argument commands do. `callers` SHALL return the nodes
that reach the argument through call edges in the incoming direction; `callees`, in
the outgoing direction. A call edge is an edge with relation `calls`, or an edge of
another relation that the built graph kept in place of a `calls` edge with the same
source and target and that records the absorbed `calls` relation. Both SHALL accept `--graph`, `--budget`, `--json`,
`--label-width`, `--edges`, `--max-nodes`, `--path` and `--depth` (default 1). Every
other edge SHALL be ignored. Each result row SHALL carry the node id, label,
kind, source file, line range when present, the distance from the argument, and the
confidence of the edge that reached it.

#### Scenario: Direct callers of a function

- **WHEN** `graphos callers verdict --json` is run on a graph where `wrap` and `K.run` call `verdict` and `verdict` calls `helper`
- **THEN** the output SHALL list exactly `wrap` and `K.run`, each at distance 1, and SHALL NOT list `helper`

#### Scenario: Direct callees of a function

- **WHEN** `graphos callees verdict --json` is run on the same graph
- **THEN** the output SHALL list exactly `helper`

#### Scenario: Depth extends the traversal

- **WHEN** `graphos callers helper --depth 2 --json` is run on the same graph
- **THEN** the output SHALL list `verdict` at distance 1 and `wrap` and `K.run` at distance 2

#### Scenario: Other relations are ignored

- **WHEN** a module node `contains` the argument and another file `imports` its module
- **THEN** neither SHALL appear in the output of `callers`

#### Scenario: Ambiguous name is not guessed

- **WHEN** `graphos callers main` is run on a graph where two files each define `main`
- **THEN** the command SHALL print both candidates with id, kind and source file, and exit with a non-zero status

#### Scenario: A same-file module-level call survives the contains edge

- **WHEN** `graphos callers verdict --json` is run on a graph built from one file containing `function verdict() {}` and the top-level statement `verdict(1);`
- **THEN** the output SHALL list the module node of that file at distance 1, and the edge between them SHALL keep the relation `contains`

### Requirement: A graph without call edges is reported as such

`graphos callers` and `graphos callees` SHALL report a graph that holds no call edges.
When the loaded graph contains no call edge (as defined by the `callers` and `callees`
requirement), both SHALL print that
fact and SHALL exit with a non-zero status. With `--json` the output SHALL be a JSON object with an `error` code
of `no_call_edges`. An empty result on a graph that does hold call edges SHALL remain a
successful, empty result.

#### Scenario: Graph built without call edges

- **WHEN** `graphos callers verdict` is run on a graph whose edges are only `contains` and `imports`
- **THEN** the command SHALL print that the graph holds no call edges and exit with a non-zero status

#### Scenario: Function with no caller in a graph that has call edges

- **WHEN** `graphos callers wrap --json` is run on a graph that holds `calls` edges, none of which ends on `wrap`
- **THEN** the output SHALL be an empty result and the exit status SHALL be zero

#### Scenario: A graph whose only calls are absorbed is not empty of calls

- **WHEN** `graphos callers verdict` is run on a graph whose single call was absorbed by a `contains` edge that records it
- **THEN** the command SHALL NOT report that the graph holds no call edges

### Requirement: Built graph records a call absorbed by a stronger edge

When the built graph keeps one edge for several edges with the same source and target
and the kept edge is not a `calls` edge while one of the dropped edges is, the kept
edge SHALL record the `calls` relation in its `extra` object, under the key
`also_relations` (a list of lowercase relation names, without duplicates). The kept
edge's relation, id, weight and confidence SHALL be those it has today. An edge that
absorbed no other relation SHALL carry no `also_relations` key. The record SHALL be
written to `graph.json` and read back when the graph is loaded.

#### Scenario: Module contains and calls the same function

- **WHEN** a file containing `function verdict() {}` and the top-level statement `verdict(1);` is built into a graph
- **THEN** the edge from the module node to `verdict` SHALL have relation `contains` and an `extra.also_relations` list containing `calls`

#### Scenario: Round trip through graph.json

- **WHEN** that graph is written to `graph.json` and loaded again
- **THEN** the loaded edge SHALL still record `calls` in `also_relations`

#### Scenario: An edge without a collapsed call is unchanged

- **WHEN** a module node contains a function that no module-level code calls
- **THEN** the `contains` edge between them SHALL carry no `also_relations` key

### Requirement: Built graph resolves a C or C++ call through included headers

The built graph SHALL end an unqualified call made in a C or C++ file to a name that the file does
not itself emit a node for on a symbol reachable through the file's includes. The reachable files
are the transitive closure of the `imports` edges that start at the file's module node and end on a
module node of a C or C++ file of the corpus; include placeholders outside the corpus
(`external:<path>`) and their targets are not followed. Among the nodes of those files whose kind is
`Function`, `Variable` or `Constant` (a `struct stat` tag is no candidate for a call to `stat`) and
whose label is the callee's name, each node marked `extra.declaration = true`
that has a linked definition (an `implements` edge from a definition) SHALL be replaced by that
definition, and duplicates SHALL be removed. When exactly one node remains the graph SHALL contain a
`calls` edge from the caller to it, with confidence 0.8; when none or more than one remains, no
`calls` edge SHALL be emitted for that call and the call SHALL be counted in the build log as
unresolved or ambiguous. A qualified call (`ns::f()`, `obj.f()`, `p->f()`) SHALL NOT be resolved
through includes. Resolution SHALL be name-based and SHALL NOT use parameter types.

A `calls` edge ended this way SHALL carry `extra.resolution = "includes"` and `extra.callee` (the
callee's name), and one moved from a linked declaration to its definition (next requirement)
`extra.resolution = "declaration"` and `extra.declaration` (the declaration's id). When the corpus a
build resolves already holds such edges (the retained graph of an incremental build), the build
SHALL resolve them again from that record, so a definition that disappeared or became ambiguous
does not keep the calls of unchanged callers. A call of an unchanged caller that had no edge
(unresolved or ambiguous) is not resolved again in an incremental build; a full build resolves it.

#### Scenario: Struct tag of the callee's name
- **WHEN** `compat.h` declares `struct stat { int a; };` and `int stat(const char *, struct stat *);`, `compat.c` defines `stat`, and a function of `use.c`, which includes `compat.h`, calls `stat`
- **THEN** the graph contains a `calls` edge from that function to the `stat` node of `compat.c`

#### Scenario: Definition removed in an incremental build
- **WHEN** after a build of the tmux-shaped corpus `window.c` changes so that it no longer defines `window_find_by_id`, and the graph is updated incrementally
- **THEN** the `calls` edge from `cmd_find_get_window` ends on the declaration in `tmux.h`, as in a full build of the changed corpus

#### Scenario: Call into a function declared in a header and defined elsewhere
- **WHEN** `cmd-find.c` contains `#include "tmux.h"` and `static int cmd_find_get_window(…) { return window_find_by_id(id) != NULL; }`, `tmux.h` declares `struct window *window_find_by_id(u_int);` and `window.c` defines it, all built into one graph
- **THEN** the graph contains a `calls` edge from `cmd_find_get_window` to the `window_find_by_id` node of `window.c`, and no `calls` edge from `cmd_find_get_window` to the declaration in `tmux.h`

#### Scenario: Header reached through another header
- **WHEN** `a.c` includes `tmux.h`, `tmux.h` includes `xmalloc.h`, `xmalloc.h` declares `char *xstrdup(const char *);`, `xmalloc.c` defines it and a function of `a.c` calls `xstrdup(s)`
- **THEN** the graph contains a `calls` edge from that function to the `xstrdup` node of `xmalloc.c`

#### Scenario: Library function declared in a repository header
- **WHEN** `compat.h` declares `size_t strlcpy(char *, const char *, size_t);`, no corpus file defines `strlcpy`, and a function of `a.c`, which includes `compat.h`, calls `strlcpy`
- **THEN** the graph contains a `calls` edge from that function to the `strlcpy` declaration node of `compat.h`

#### Scenario: System header call is not resolved
- **WHEN** a function of `a.c` calls `printf` and `a.c` includes only `<stdio.h>`, which is not in the corpus
- **THEN** no `calls` edge is emitted for that call

#### Scenario: Same name declared in two included headers with different definitions
- **WHEN** `a.c` includes `x.h` and `y.h`, each declares `void init(void);`, and `x.c` and `y.c` each define a non-static `init`
- **THEN** no `calls` edge is emitted for the call to `init`

#### Scenario: Function defined in an included header
- **WHEN** `a.c` includes `util.h`, which defines `static inline int clamp(int v) { … }`, and a function of `a.c` calls `clamp`
- **THEN** the graph contains a `calls` edge from that function to the `clamp` node of `util.h`

### Requirement: A call ending on a linked declaration ends on the definition

When the extractor ends a `calls` edge on a node marked `extra.declaration = true` (a prototype
declared in the caller's own file of a function defined in another file), and the built graph links
that declaration to a definition, the built graph SHALL replace that edge with a `calls` edge from
the same caller to the definition, keeping its confidence and weight. When the declaration has no
linked definition, the edge SHALL keep its target.

#### Scenario: Prototype in the calling source file
- **WHEN** `a.c` contains `int parse(const char *);` and `int run(void) { return parse("x"); }`, and `b.c` defines `int parse(const char *s) { … }`
- **THEN** the graph contains a `calls` edge from `run` to the `parse` node of `b.c` and none from `run` to the `parse` node of `a.c`

#### Scenario: Unlinked prototype keeps the call
- **WHEN** `a.c` contains `int ext_hook(void);` and calls it from `run`, and no corpus file defines `ext_hook`
- **THEN** the graph contains a `calls` edge from `run` to the `ext_hook` declaration node of `a.c`

### Requirement: COBOL static calls resolve to programs by name

For a COBOL file, a `CALL` statement whose target is a literal (`CALL "Name" …`) SHALL produce a
`calls` edge from the node of the program that holds the statement to the `Program` node of a
COBOL file named by the literal. Only `Program` nodes of COBOL files (`.cob`, `.cbl`, `.cpy`,
compared without case) SHALL be candidates: a function, method or class of another language, and a
COBOL `FUNCTION-ID`, SHALL never be a target and SHALL never make a name ambiguous. A `SET … TO ENTRY "Name"` statement SHALL produce a `references` edge
in the same way. A `CALL` whose target is a data name (`CALL WS-PROGRAM-NAME`) SHALL produce no
edge.

The target SHALL be looked up by name over the built corpus, nearest scope first:

1. a program nested in the calling program, or the program that encloses it, or a program nested in that same enclosing program;
2. a program declared in the same file;
3. the one program of the corpus with that name.

At each step the comparison SHALL be exact first and without case second, and a step that finds
more than one program SHALL end the lookup with no edge: the call is counted as ambiguous. A
literal that names no program of the corpus (a runtime routine such as `CBL_OPEN_FILE`, a C
function, a generated program) SHALL produce no edge and SHALL be counted as external. A program whose
own name the literal names, compared without case (a recursive program calling itself), SHALL
resolve to itself before any scope is searched: no edge is emitted, the call is counted as
resolved, and a program of the same name in another file SHALL NOT be its target. A call from
a statement outside any program (a template fragment) SHALL have the file's module node as its
source. Repeated calls from one program to one target SHALL produce one edge. Resolution SHALL
happen when the graph is built, so it sees programs of files extracted from cache. The build log
SHALL state the number of resolved, ambiguous and external COBOL call sites.

`graphos callers` and `graphos callees` SHALL answer on a `Program` node as they do on any other
definition node.

#### Scenario: Call into another file
- **WHEN** `src/server.cob` declares `PROGRAM-ID. Server.` holding `CALL "Region-Init"`, and `src/region.cob` declares `PROGRAM-ID. Region-Init.`, and no other program is named `Region-Init`
- **THEN** the graph holds a `calls` edge from the node of `Server` to the node of `Region-Init`

#### Scenario: Nested program shadows a same-named program elsewhere
- **WHEN** `torch.cob` and `door.cob` each declare a nested `PROGRAM-ID. Callback-Destroy.`, and the outer program of `torch.cob` holds `SET DESTROY-PTR TO ENTRY "Callback-Destroy"`
- **THEN** the graph holds a `references` edge from the outer program of `torch.cob` to the `Callback-Destroy` node of `torch.cob`, and none to the one of `door.cob`

#### Scenario: Duplicate name with no nearer scope is not guessed
- **WHEN** `a.cob` and `b.cob` each declare a program `Helper` and a program of `c.cob` holds `CALL "Helper"`
- **THEN** no `calls` edge is emitted for the statement and the build log counts 1 ambiguous call site

#### Scenario: Runtime routine is external
- **WHEN** a program holds `CALL "CBL_OPEN_FILE" USING …` and no program of the corpus has that name
- **THEN** no `calls` edge is emitted and the build log counts 1 external call site

#### Scenario: A function of another language is not a candidate
- **WHEN** a COBOL program holds `CALL "init"` and `CALL "Helper"`, the corpus holds a Python function `init` and a Python function `Helper` in `util.py`, and `helper.cob` declares `PROGRAM-ID. Helper.`
- **THEN** the graph holds a `calls` edge to the COBOL `Helper` only, `CALL "init"` is counted as external, and no call site is counted as ambiguous

#### Scenario: Recursive self-call
- **WHEN** `fact.cob` declares `PROGRAM-ID. FACT IS RECURSIVE.` holding `CALL "FACT"`, and `other.cob` also declares `PROGRAM-ID. FACT.`
- **THEN** no `calls` edge is emitted for the statement, none goes to the `FACT` node of `other.cob`, and the build log counts it as resolved

#### Scenario: Dynamic call is ignored
- **WHEN** a program holds `CALL CALLBACK-PTR USING …`
- **THEN** no edge is emitted and the statement is counted in none of the three totals

#### Scenario: Repeated calls are one edge
- **WHEN** a program holds `CALL "Registries-Create"` twelve times
- **THEN** exactly one `calls` edge goes from that program to `Registries-Create`

#### Scenario: Callee extracted from cache
- **WHEN** `region.cob` is unchanged and read from the extraction cache, and `server.cob` is changed to add `CALL "Region-Init"`
- **THEN** the built graph holds the `calls` edge from `Server` to `Region-Init`

#### Scenario: Callers of a program
- **WHEN** `graphos callers Region-Init` is run on a graph where two programs call `Region-Init`
- **THEN** the result lists those two programs
