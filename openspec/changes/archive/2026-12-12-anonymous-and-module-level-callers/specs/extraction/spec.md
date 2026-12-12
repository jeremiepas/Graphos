## MODIFIED Requirements

### Requirement: Tree-Sitter emits `calls` edges for call/new expressions

The tree-sitter extractor SHALL emit a Graphos `calls` edge for every
call-denoting node of the file's grammar — not only `call_expression` /
`new_expression` — matching the edge shape of the LSP extractor's
`parseIncomingCall`. The set of call-denoting node types SHALL be resolved per
grammar name (the one `grammarForFile` assigns), covering at minimum:

- typescript / tsx / javascript: `call_expression`, `new_expression`
- python: `call`
- ruby: `method_call` (the real invocation node; its `method` field may itself
  be a `call` subtree for the dotted form `recv.name(...)`) plus bare `call`
  (a dotted reference without parentheses, which Ruby's grammar does not
  distinguish from a zero-argument method invocation)
- go, c, cpp: `call_expression`
- rust: `call_expression`
- java (including `.kt` parsed with the java grammar): `method_invocation`,
  `object_creation_expression`
- c-sharp: `invocation_expression`, `object_creation_expression`
- php: `function_call_expression`, `member_call_expression`,
  `scoped_call_expression`, `object_creation_expression`

For each such call node the extractor SHALL emit exactly one edge:

- **Source** = the node of the call's caller, which is the nearest enclosing
  emitted definition that has a name of its own and is a caller: a named
  function, method or constructor, or a named binding (a variable, constant or
  field) whose value is a nameless function or arrow function. A nameless
  function is never the source: its calls go to the nearest such caller around
  it. A call with no such caller around it (a module-level call, or a call inside
  a nameless function that is itself at module level) SHALL have the file's
  module node as its source. Every call that resolves to a callee SHALL get an
  edge: no call is dropped for want of a source.
- **Target** = `makeNodeId filePath <calleeName>`, where `<calleeName>` is
  extracted from the call node's grammar *field* (`function`, `name`, `type`,
  `method`, per grammar) where the grammar exposes one; for a member or
  qualified callee the rightmost name-like leaf is the callee
  (`svc.save()` ⇒ `save`, `new a.b.C()` ⇒ `C`). The first-identifier-in-preorder
  heuristic (the class name for `new Foo()`, the receiver for
  `receiver.method()`) remains only as fallback for field-less grammars or
  field-less node types (confirmed field-less: PHP's
  `object_creation_expression`; unconfirmed for C# pending independent
  field-id verification).
- **Edge shape**: `edgeId = srcId <> "->call:" <> tgtId`,
  `edgeRelation = Calls`, `edgeConfidence = Confidence 0.9`, `edgeWeight = 0.9`,
  `edgeExtra = Nothing`.

Resolution of the callee is best-effort and name-based, consulting, in order:
the file's import bindings, then an index of **all** definitions emitted for
the file — including definitions nested inside classes, namespaces, impls and
modules — not only top-level ones:

- A **same-file** callee (top-level or nested) resolves to the in-file node
  `makeNodeId filePath <calleeName>`.
- An **imported** callee resolves to the matching `External` node produced by
  `resolveImport`/`extractSpecifier`.
- An **unresolvable** callee (e.g. a global such as `Date`) drops the edge; the
  extractor never crashes on such a call.

The extractor SHALL emit these edges only — call-denoting node types are NOT
whitelisted definition types and SHALL never be emitted as nodes. A call nested inside another call's arguments or receiver SHALL emit its own
edge. The `call` node in the `method` field of a Ruby `method_call` SHALL NOT emit an
edge: that pair is one call wrapped by the grammar. Any other call node directly
under a call node (a receiver call in Java `helper(1).other()` or PHP
`helper()->go()`) SHALL emit its own edge. This edge addition SHALL NOT alter the
behavior of `contains`, `imports`, or `depends_on` edges. Haskell function
application emits no `calls` edges (no call node in the grammar).

#### Scenario: Same-file call emits a calls edge

- **WHEN** a module contains `function a() {}` and `function b() { a(); }` at fine
  granularity
- **THEN** the extractor emits a `calls` edge whose source is `makeNodeId filePath
  "b"` and whose target is `makeNodeId filePath "a"`.

#### Scenario: `new Foo()` targets the class name

- **WHEN** a module contains `new Foo()` where `Foo` is imported from another file
- **THEN** the extractor emits a `calls` edge targeting the `External` node for
  `Foo`.

#### Scenario: A call nested in another call's arguments emits its own edge

- **WHEN** the body of `b` contains `c(a())` and the module defines `a` and `c`
- **THEN** the extractor emits two `calls` edges from `b`: one to `c` and one to `a`.

#### Scenario: A call in the receiver of a chained call emits its own edge

- **WHEN** the body of `b` contains `a(x).map(f)` and the module defines `a`
- **THEN** the extractor emits a `calls` edge from `b` to `a`.

#### Scenario: A Ruby method_call over its call node is one call

- **WHEN** a Ruby method body contains `helper(1)` (a `method_call` whose `method`
  field is a `call`) and the class defines `helper`
- **THEN** the extractor emits one `calls` edge to `helper`, not two.

#### Scenario: A receiver call under a call node emits its own edge

- **WHEN** a Java method `run` contains `helper(1).other()` and the class defines
  `helper` and `other`
- **THEN** the extractor emits `calls` edges from `run` to `helper` and to `other`.

#### Scenario: Calls addition does not regress other edges

- **WHEN** the extractor processes a TypeScript file with imports and calls
- **THEN** the counts and endpoints of `contains`, `imports`, and `depends_on` edges
  are unchanged relative to extraction without `calls`.

#### Scenario: Java intra-class call resolves to the sibling method

- **WHEN** a Java class declares `retrieveClient` whose body contains
  `helper(id)`, and a sibling method `helper`
- **THEN** a `calls` edge is emitted from the `retrieveClient` method node to
  the `helper` method node

#### Scenario: receiver call targets the method, not the receiver

- **WHEN** a Java method body contains `clientRepository.save(client)` and no
  local or imported binding matches `save`
- **THEN** no `calls` edge with target label `clientRepository` is emitted

#### Scenario: object creation targets the class

- **WHEN** a Java method body contains `new ClientData(key, id)` and
  `ClientData` is imported
- **THEN** a `calls` edge is emitted targeting the `ClientData` import node

#### Scenario: A module-level call has the module node as its source

- **WHEN** a TypeScript file contains `function verdict() {}` and, at top level,
  `verdict(1);`
- **THEN** the extractor emits a `calls` edge from the file's module node to the
  node of `verdict`, at `function` and at `fine` granularity.

#### Scenario: A function bound to a const has the binding as its source

- **WHEN** a TypeScript file contains `function verdict() {}` and
  `const h1 = (x) => verdict(x);`
- **THEN** the extractor emits a `calls` edge from the node of the binding `h1`
  to the node of `verdict`, and no `calls` edge whose source is a
  `Function:anonymous` node.

#### Scenario: An anonymous callback at module level has the module as its source

- **WHEN** a TypeScript file contains `function verdict() {}` and, at top level,
  `[1].forEach(function (y) { verdict(y); });`
- **THEN** the extractor emits a `calls` edge from the file's module node to the
  node of `verdict`.
