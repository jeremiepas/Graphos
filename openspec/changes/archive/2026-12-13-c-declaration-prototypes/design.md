## Context

See proposal.md — Why. The state this design builds on:

- `Convert.hs` `normalizeTree` runs `markCFileScope` on a C/C++ `translation_unit`: it walks file
  scope and the transparent scopes of `cFileScopeTypes` (preprocessor conditionals, namespaces,
  `extern "C"`, templates), and renames each `init_declarator` of a `declaration` to the synthetic
  `c_constant_declarator` / `c_variable_declarator` (kinds `Constant` / `Variable`), with the name
  from `cDeclaratorName` and a childless copy of the `type` specifier for `Shape.hs`. A plain
  declarator (no `init_declarator` wrapper: prototypes, `extern` declarations, tentative
  definitions) is left alone and emits nothing (#353 D1). Misparsed declarations (an `ERROR` outside
  initialisers, a keyword as name) are skipped.
- Node ids (#351, `idScheme=5`) are keyed on the full file name and a 16-bit hash of the directory,
  so `foo.c` and `foo.h` never share an id; within one file, two nodes of the same label and kind
  would share one.
- Calls: `callEdgeTriples` resolves a callee against the file's import bindings, then against the
  file's own definitions (`callsCtxLocal`); anything else is dropped. A C `#include` binds no name
  (`bindingRuns` finds no `from`), so every C cross-file call is dropped today. `PendingCall`
  records (callEdges 4) cover import-bound calls (edge already emitted, retargeted to the imported
  file's single definition) and Haskell candidate-module calls (no edge until exactly one candidate
  declares the name). `resolvePendingCalls` runs once in `Pipeline/Core.hs` after import targets are
  resolved; records are consumed and never reach `graph.json`, but they are part of the cached
  per-file extraction.
- Include resolution (#351, `Imports.hs`) already gives every C/C++ file `imports` edges to in-corpus
  headers or `external:<path>` placeholders, with an ambiguity rule.

## Goals / Non-Goals

**Goals:**

- One node per declared external function or object, with a mark that tells declarations from
  definitions, so header-only APIs are visible and queryable.
- A cross-file C/C++ call graph that ends on definitions, using only what the graph already knows
  (include edges, labels, kinds), deterministic and order-independent.
- Unchanged output for every non-C-family file, and unchanged ids for every node emitted today.

**Non-Goals:**

- Macros (`#define`), object-like or function-like (D6).
- Member declarations inside class/struct/union bodies (C++ method prototypes), `friend`
  declarations, `using` declarations, typedef'd function types.
- Qualified C++ calls (`ns::f()`, method calls) through includes, overload resolution, ADL, or any
  type-based matching.
- Fixing #362 (16-bit directory hash collisions); fixing prototypes the parser misreads because of an
  attribute macro (`void printflike(1, 2) f(...)`).
- Reading build systems (compile_commands.json, Makefiles) to scope linkage per binary.

## Decisions

### D1. Declarations are nodes of the existing kinds, marked `extra.declaration = true`

A prototype is a `Function` node and an `extern` object a `Variable` / `Constant` node, both with
`extra.declaration = true`; definitions carry no such key. Consumers asking "every function" see
header APIs, and those that want definitions only filter on one key. `markCFileScope` gains a
second rename: a bare declarator of a file-scope `declaration` is renamed to synthetic types
`c_function_declarator` (when its chain reaches the name through a `function_declarator` that is
not under a `parenthesized_declarator`) or to the existing constant/variable types, with an
`extern` flag child the converter turns into the mark.

- *Rejected: a new kind `Prototype` / `Declaration`.* Every query, viewer filter, `definitionKinds`
  table and clustering weight keyed on `Function` would need a second entry, and `graphos symbols`
  would hide header APIs by default.
- *Rejected: merging a declaration into its definition node.* The definition lives in one file and
  the header in another; a merged node loses the header's `contains` edge (the very gap this change
  closes), merging is impossible for an unlinked library API, and an id that depends on what else is
  in the corpus breaks incremental builds.

### D2. Tentative definitions are definitions; `static` is recorded as `extra.linkage`

`int x;` at file scope without `extern` is a definition (tentative in C, a definition in C++), so it
becomes a `Variable` / `Constant` node without the mark — otherwise `extern struct options
*global_options;` in `tmux.h` would have nothing to link to. Its shape keys follow #353 unchanged:
`declared_type` present, `initializer_kind` absent. A `static` storage class sets
`extra.linkage = "internal"`; only the link pass needs it, but it is cheap and useful to consumers.

- *Rejected: an `extra.storage` key carrying every storage class.* `extern`, `register` and
  `thread_local` add vocabulary nothing consumes; `inline` without `static` still has external
  linkage. One key with one value is the only fact needed.

### D3. A forward declaration of a same-file definition is not emitted

Within one file a prototype and its definition would get the same id (same file, label, kind). The
extractor drops a declaration when the file emits a definition of the same label, and keeps only the
first of repeated prototypes. This is a per-file, order-independent filter, done after the walk and
before id assignment.

- *Rejected: a `:decl` id suffix for declarations.* Two nodes for one function in one file add noise
  with no information (the line range of a forward declaration is not useful), and would change ids
  if a file later gains the definition.

Implementation notes (added with the implementation): the filter also covers tentative
definitions, since `static const T tbl[];` ahead of `static const T tbl[] = {…};` (tmux
`input.c`) would otherwise shift the initialised node's id to `#L<line>`. Among declarators without
initialiser of one name and kind family a tentative definition wins over declarations, and any
function definition or initialised declarator of the name wins over all of them; only nodes of
declarators without initialiser are ever dropped, so every id emitted before is kept (measured: no
node removed or renamed on fmt, ugrep, tmux). Two misparse guards apply to declarators without
initialiser only: a declaration holding a MISSING token (the only zero-width node a declaration
has; gtest's `T A::f(…) LOCK_MACRO(m) { … }` parses as a declaration closed by a missing `;`) and a
prototype with a qualified name (`T A::f(…);` declares nothing at namespace scope). A `static`
file-scope function definition also carries `extra.linkage = "internal"`, which the link pass needs
for the "static definitions do not satisfy a declaration" scenario.

Review follow-up (PR #373):

- The filter keys raw nodes by (base id, row, column), not (base id, row): a prototype and its
  definition on one line (`int g(int); int g(int a) { … }`) are two raw nodes, and the definition
  must survive. When a declaration and a definition share a base id, the definition keeps the
  plain id and the declaration takes `#L<line>` (`resolveCollisions` sorts declarators without
  initialiser last), so no id of a definition moves even when both are kept.
- Groups are (label, kind family, scope). `extra.scope` holds the enclosing namespaces and the
  qualifier of a qualified name (`void A::f() {}` has scope `A`), so `namespace a { int k(); }`
  is not dropped by `namespace b { int k() {} }`. Prototypes carry their parameter list without
  names (a non-exported mark), so C++ overloads `int f(int); int f(double);` are two nodes; an empty
  list (`()`, `(void)`) is compatible with any, which keeps C's `int f();` a forward declaration.
- Anonymous-namespace members carry `extra.linkage = "internal"`. Namespace-scope `const` objects
  in C++ also have internal linkage, but headers parsed as C++ are often C, where they do not; they
  stay unmarked.

### D4. Declaration → definition link is a build-stage pass with an `implements` edge

A pure pass in `UseCase/CallResolution.hs` (`linkDeclarations`), run on the merged extraction after
import resolution and before call resolution, indexes non-declaration, non-internal nodes of C/C++
files by (label, kind family) and adds `definition -implements-> declaration` for every declaration
with exactly one candidate. Corpus-wide, not include-scoped: C has one namespace for external
linkage, so the unique external definition is what the linker would bind. The edge id follows the
existing `<src>-><tgt>:<relation>` pattern; it is extracted with confidence 1.0 like other structural
edges (the name match is exact).

- *Rejected: a new relation `declares` / `defines`.* `Relation` is a closed enum serialised in
  `graph.json`, documented in the relation registry, weighted by clustering and mapped by the Neo4j
  and viewer exports; a new constructor touches all of them for a meaning `implements` already
  carries (a body implementing a declared signature, as a Java class implements an interface
  method).
- *Rejected: linking only definitions in files that include the header, or that share its stem
  (`foo.h` ↔ `foo.c`).* Stems miss the umbrella-header layout (`tmux.h` declares functions defined in
  some 200 sources), and include scoping restates the linker's rule less faithfully: an external name
  has one definition per program whether or not the defining file includes the declaring header
  (a definition compiled with its own copy of the prototype, or none, is common in older C). Include
  scoping is kept as the disambiguation for *calls* (D5), where the caller's includes are the
  relevant scope.
- *Rejected: linking in the extractor.* A per-file extractor never sees the other file.

Review follow-up (PR #373): a `static` declaration is not linked at all. Its definition must be in
its own file, where D3 drops the declaration whenever the definition exists; a surviving `static`
declaration therefore has no definition in its file, and a same-named external definition elsewhere
is a different function. Candidates must also have the declaration's scope (`extra.scope`, both
absent or equal): a free prototype `f` is not implemented by `void A::f() {}`, and `namespace ns {
void f(); }` is implemented by `void ns::f() {}`. C/C++ files are the extractor's own list
(`cFamilyExtensions`, `.inl`, `.ipp`, `.tpp` included).

### D5. C/C++ calls resolve through the include closure, via a third pending-call scope

In a C-family file, an unqualified callee that is neither import-bound nor a same-file node becomes a
`PendingCall` with a new scope `ScopeIncludes` (a `pcScope` field replacing the implicit "candidates
empty or not" distinction, `ScopeImport | ScopeCandidates | ScopeIncludes`); no edge is emitted by
the extractor. `resolvePendingCalls` computes, once per caller file, the transitive closure of
`imports` edges from that file's module node over in-corpus C/C++ module nodes (visited set, no depth
limit: the closure of a header graph is small and cycles are cut by the visited set). The candidate
set is the definition-kind nodes of the closure files labelled with the callee; each linked
declaration is replaced by its definition (D4), duplicates removed; exactly one survivor gets the
edge with `inferredCallConfidence` (0.8), as other name-matched cross-file calls. A same-file call
already ending on a declaration node is retargeted to that declaration's linked definition, keeping
its confidence (the extractor's edge was a correct same-file binding).

- *Rejected: binding every included file's names in `callsCtxImports`.* The extractor knows only the
  direct includes as unresolved placeholder ids and none of their contents; transitive headers
  (`tmux.h` → `xmalloc.h`) are invisible per file.
- *Rejected: direct includes only.* Real C projects funnel through one umbrella header; measured
  calls from tmux sources to `xmalloc.h` and `compat.h` go through `tmux.h`.
- *Rejected: resolving to any unique corpus-wide definition, ignoring includes.* It would bind calls
  to libc names that happen to be defined in a test or compat file the caller never sees, and calls
  to `static` helpers of other files.
- *Rejected: emitting an edge to the module node of the header when ambiguous* (as import-bound calls
  keep theirs). Without a binding the header is a guess; the candidate-module precedent (Haskell)
  emits nothing, and so does this.

### D6. Macros are a non-goal

Function-like macros are the other half of tmux's symbol-less headers (`compat/queue.h`,
`compat/tree.h`), but a macro has no declaration/definition pair to link, its body is an unparsed
token string, its "calls" are expansions, and object-like macros are numerous (`tmux.h` alone has
about 430). Emitting them would roughly double header node counts for little call-graph value and
needs its own vocabulary decision (kind `Macro`, call edges to macros). They are left to a follow-up
change; the corpus check reports the macro-only headers that remain symbol-less.

### D7. Versioning

`callEdgesVersion` becomes `6` (`5` is taken by a concurrent change; include-scoped pending calls, a new `PendingCall` field in cached
extractions) and a new fingerprint entry `cDeclarations=1` covers the node changes; `idScheme` and
`declShapes` stay as they are — no existing id changes, and the shape rules are unchanged. Both
bumps are one-time full re-extractions of cached files.

### D8. A name resolves to the definition its declarations link to

Declarations make every header-declared C function a second node of its name, so
`resolveNodeArg "window_find_by_id"` would turn from a single match into an ambiguity and
`graphos callers <function>` would stop working on C code. When every candidate but one is a
declaration linked to the remaining one by an `implements` edge, the name resolves to that
definition; anything else stays ambiguous as before.

- *Rejected: excluding declaration nodes from the label index.* `graphos symbols strlcpy` must still
  find a library API that only a header declares.

Review follow-up (PR #373): candidates are `Function`, `Variable` and `Constant` nodes only (a
`struct stat` tag made a call to `stat` ambiguous). They come from one index of the corpus's C/C++
function and object nodes by label, kept when their file is in the caller module's closure, instead
of a walk over the closure's files per record. Records are resolved one caller module at a time,
each outcome forced, so only one module's closure file set is alive at once (a kernel-sized corpus
would otherwise hold one set per module). C++ overload prototypes carry their parameter list in
`extra.parameters` (outside `.c` files; names, comments, default values and namespace qualifiers
removed), and a definition does not link to a prototype whose recorded list differs.

### D9. Incremental builds re-resolve the edges this change made

`--watch` / `--update` resolve the retained graph (minus the changed files) merged with the changed
files' new extraction; only the changed files carry pending records. A `calls` edge an earlier
resolution ended through the includes, or moved from a declaration to its definition, would stay
on that definition after it disappears or becomes ambiguous. Such edges therefore record how they
were made (`extra.resolution = "includes"` with `extra.callee`, or `"declaration"` with
`extra.declaration`), and `resolvePendingCalls` first turns them back into an include-scoped record
or the extractor's edge to the declaration, then resolves the corpus as a full build does.
`linkDeclarations` drops and recomputes every `implements` edge to a declaration for the same
reason.

Known limitation: a call of an unchanged caller that had no edge (unresolved or ambiguous) leaves no
trace in the graph, so it is not looked up again when another file makes it resolvable (two
definitions of `init`, one removed); a full build resolves it. Keeping every unresolved record in
`graph.json` would cost one record per libc call site; this is left as is and covered by a test
that shows the current behaviour.

## Risks / Trade-offs

- [Graph growth on C corpora: tmux.h declares about a thousand functions, so tmux gains roughly that
  many nodes plus `contains` and `implements` edges] → Measured on fmt, ugrep and tmux before merge
  (tasks 6.x); file granularity is unaffected; non-C corpora unchanged.
- [Name-only linking mislinks when one repository builds several programs defining the same external
  name] → More than one candidate yields no link (counted in the build log); a single wrong candidate
  is possible only when the real definition is outside the corpus.
- [C++ overloads and namespaced declarations share an unqualified label] → Overloads give two
  candidates and stay unlinked; a namespaced prototype links to a same-named definition in another
  namespace only when it is the sole candidate. Accepted for this change, recorded per corpus.
- [Prototypes hidden behind attribute macros (`void printflike(1, 2) f(...)`, 32 in `tmux.h`) parse
  with an error and stay out] → The existing misparse guard is kept rather than guessing; listed as
  a known gap in the corpus report.
- [#362: more nodes per header raise the odds that two same-named headers in two directories whose
  16-bit directory hashes collide merge nodes (ugrep ships `msvc/include_pcre2/pcre2.h` and
  `msvc/include_ugrep/pcre2.h`)] → Out of scope; the corpus check asserts no duplicate-id merge on the
  three corpora and #362 tracks the fix.
- [Pending-call volume: every unresolved C call (libc included) becomes a record] → Records are
  per call site and consumed in one pass; the closure is memoised per file. Build time is compared
  before/after on tmux.

## Migration Plan

No data migration: the fingerprint bumps (D7) re-extract cached C/C++ files on the next build and
leave other caches valid only through the shared fingerprint (one full re-extraction, as for #353).
Rollback is reverting the change; graphs built with it carry extra nodes and edges that older
readers already accept (existing kinds, existing relation, extra keys ignored by readers that do not
know them).

## Open Questions

- Whether `graphos symbols` should gain a `--definitions-only` flag once consumers have used
  `extra.declaration` for a while; it changes no requirement here.
