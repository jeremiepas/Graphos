# Extraction

## Purpose

Extract code/structure from files into graph nodes using tree-sitter parsers with configurable granularity.

## Requirements

### Requirement: Default extractors use tree-sitter for all code languages

The system SHALL default `defaultExtractors` to `ExtractTreeSitter` for all code languages, with an appropriate `grammar` field and `language_id` field. LSP extraction remains available via config override in `graphos.yaml`. The default extractors SHALL be:

| Extension | Mode | Grammar | Language ID |
|-----------|------|---------|-------------|
| `.ts` | tree-sitter | typescript | typescript |
| `.tsx` | tree-sitter | tsx | typescriptreact |
| `.js` | tree-sitter | javascript | javascript |
| `.jsx` | tree-sitter | javascript | javascriptreact |
| `.hs` | tree-sitter | haskell | haskell |
| `.lhs` | tree-sitter | haskell | haskell |
| `.go` | tree-sitter | go | go |
| `.rs` | tree-sitter | rust | rust |
| `.py` | tree-sitter | python | python |
| `.pyw` | tree-sitter | python | python |
| `.c` | tree-sitter | c | c |
| `.cpp` | tree-sitter | cpp | cpp |
| `.h` | tree-sitter | c | c |
| `.hpp` | tree-sitter | cpp | cpp |
| `.nix` | tree-sitter | nix | nix |
| `.rb` | tree-sitter | ruby | ruby |
| `.java` | tree-sitter | java | java |
| `.json` | tree-sitter | json | json (granularity: file) |
| `.md` | tree-sitter | markdown | markdown |
| `.rst` | tree-sitter | markdown | rest |
| `.adoc` | tree-sitter | markdown | asciidoc |

#### Scenario: Default extraction for Haskell uses tree-sitter
- **WHEN** no `extractors` section is provided in graphos.yaml
- **THEN** `.hs` files are extracted with `mode: tree-sitter, grammar: haskell, language_id: haskell`

#### Scenario: LSP override via config still works
- **WHEN** graphos.yaml contains `extractors: {".hs": {mode: lsp, language_id: haskell}}`
- **THEN** `.hs` files are extracted using the haskell-language-server

### Requirement: Extraction granularity defaults to function level

The system SHALL default `defaultGranularity` to `GranularityFunction`. This extracts module/structure nodes, API-surface definitions (functions, classes, types, fields, imports/exports), and module-level constants. Extraction stops at function bodies — no statement-level nodes are produced.

#### Scenario: Default granularity is function
- **WHEN** no `granularity` is specified in config or CLI
- **THEN** extraction produces function-level nodes (functions, classes, types, module constants) and does not descend into function bodies

#### Scenario: Fine granularity override
- **WHEN** `granularity: fine` is set in config or `--granularity fine` on CLI
- **THEN** extraction produces statement-level nodes including all AST detail

### Requirement: Tree-Sitter Grammar FFI Bindings for Configured Languages

`Infrastructure.Wiring.getGrammarPtr` SHALL return a valid `Ptr Language` for every grammar name that appears in the default `graphos.yaml` extractors configuration. Specifically, the following bindings SHALL be present when the corresponding Haskell package is available:

- `"ruby"` → `TSRuby.tree_sitter_ruby`
- `"java"` → `TSJava.tree_sitter_java`
- `"cpp"` → `TSCpp.tree_sitter_cpp`
- `"nix"` → `TSNix.tree_sitter_nix`
- `"markdown"` → `TSMarkdown.tree_sitter_markdown` (or the appropriate module name from the `tree-sitter-markdown` package)

The corresponding Haskell packages SHALL be added to `graphos.cabal` build-depends.

#### Known Limitation: cpp and nix bindings unavailable

`getGrammarPtr "cpp"` and `getGrammarPtr "nix"` currently return `Nothing` because no compatible Haskell package exists on Hackage and the upstream C grammar parsers require a newer `tree-sitter` C library (`LANGUAGE_VERSION` 13–15) than the version bundled with the `tree-sitter` Haskell package used by this project (`LANGUAGE_VERSION` 11). Until the base `tree-sitter` package is upgraded or the grammars are vendored with a compatible version, `.cpp`/`.hpp`/`.c` and `.nix` files fall back to stub extraction. A startup warning lists these missing bindings.

`getGrammarPtr "markdown"` also returns `Nothing`; however, `.md`, `.rst`, and `.adoc` files are handled by the existing native markdown extractor and therefore do produce file/header/tag/wikilink nodes, not stubs.

#### Scenario: Ruby file parsed with tree-sitter
- **WHEN** a `.rb` file is processed and `grammar: ruby` is configured
- **THEN** `getGrammarPtr "ruby"` returns `Just` with a valid language pointer, and the file produces function/class/method nodes (not a stub)

#### Scenario: Nix file parsed with tree-sitter
- **WHEN** `devenv.nix` is processed and `grammar: nix` is configured
- **THEN** the startup warning mentions nix as missing, and the file is stub-extracted (pending upstream grammar compatibility)

#### Scenario: Java file parsed with tree-sitter
- **WHEN** a `.java` file is processed and `grammar: java` is configured
- **THEN** `getGrammarPtr "java"` returns `Just` and the file produces class/method/field nodes

#### Scenario: C++ header parsed with tree-sitter
- **WHEN** a `.hpp` file is processed and `grammar: cpp` is configured
- **THEN** the startup warning mentions cpp as missing, and the file is stub-extracted (pending upstream grammar compatibility)

#### Scenario: Markdown file parsed with tree-sitter
- **WHEN** a `.md` file is processed and `grammar: markdown` is configured
- **THEN** the native markdown extractor handles the file and produces file/header/tag/wikilink nodes

### Requirement: Init template shows tree-sitter as default with LSP as commented alternatives

The `graphos init` command SHALL generate a YAML template where the `extractors` section lists tree-sitter as the active default for each language, with LSP mode as a commented-out alternative. Each language entry SHALL show the grammar and language_id fields.

#### Scenario: Init template for Haskell extractor
- **WHEN** `graphos init` is run
- **THEN** the generated YAML contains:
  ```yaml
  # Haskell (default: tree-sitter; uncomment for LSP)
  ".hs":
    mode: tree-sitter
    grammar: haskell
    language_id: haskell
    # mode: lsp
    # language_id: haskell
  ```

#### Scenario: Init template for Python extractor
- **WHEN** `graphos init` is run
- **THEN** the generated YAML contains:
  ```yaml
  # Python (default: tree-sitter; uncomment for LSP)
  ".py":
    mode: tree-sitter
    grammar: python
    language_id: python
    # mode: lsp
    # language_id: python
  ```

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

### Requirement: Tree-sitter grammar bindings for PHP

The system SHALL provide a tree-sitter language binding for the `php` grammar usable by `Infrastructure.Wiring.getGrammarPtr`, returning `Just` with a valid `Ptr Language` so `.php` files produce real symbol nodes in default tree-sitter mode. The binding SHALL be provided either via a compatible Hackage `tree-sitter-*` package or via a vendored source compiled at ABI 9–11 under `vendor/`, consistent with the existing cpp/yaml/sql grammars.

#### Scenario: PHP file parsed with tree-sitter
- **WHEN** a `.php` file is processed and `grammar: php` is configured
- **THEN** `getGrammarPtr "php"` returns `Just` with a valid language pointer, and the file produces function/class/method/module nodes rather than a single stub node

### Requirement: Tree-sitter grammar bindings for Kotlin

The system SHALL provide a tree-sitter language binding for the `kotlin` grammar usable by `Infrastructure.Wiring.getGrammarPtr`, returning `Just` with a valid `Ptr Language` so `.kt` and `.kts` files produce real symbol nodes in default tree-sitter mode.

#### Scenario: Kotlin file parsed with tree-sitter
- **WHEN** a `.kt` or `.kts` file is processed and `grammar: kotlin` is configured
- **THEN** `getGrammarPtr "kotlin"` returns `Just` with a valid language pointer, and the file produces function/class/method/module nodes rather than a single stub node

### Requirement: Tree-sitter grammar bindings for Perl

The system SHALL provide a tree-sitter language binding for the `perl` grammar usable by `Infrastructure.Wiring.getGrammarPtr`, returning `Just` with a valid `Ptr Language` so `.pl`, `.pm`, and `.psgi` files produce real symbol nodes in default tree-sitter mode.

#### Scenario: Perl file parsed with tree-sitter
- **WHEN** a `.pl`, `.pm`, or `.psgi` file is processed and `grammar: perl` is configured
- **THEN** `getGrammarPtr "perl"` returns `Just` with a valid language pointer, and the file produces subroutine/package/module nodes rather than a single stub node

### Requirement: Tree-sitter grammar bindings for C Sharp

The system SHALL provide a tree-sitter language binding for the `csharp` grammar usable by `Infrastructure.Wiring.getGrammarPtr`, returning `Just` with a valid `Ptr Language` so `.cs` files produce real symbol nodes in default tree-sitter mode.

#### Scenario: C Sharp file parsed with tree-sitter
- **WHEN** a `.cs` file is processed and `grammar: csharp` is configured
- **THEN** `getGrammarPtr "csharp"` returns `Just` with a valid language pointer, and the file produces class/method/namespace nodes rather than a single stub node

### Requirement: Default extractors for new language extensions

The system SHALL default `defaultExtractors` to `ExtractTreeSitter` for the new language extensions with the following grammar and language_id values:

| Extension | Mode | Grammar | Language ID |
|-----------|------|---------|-------------|
| `.php` | tree-sitter | php | php |
| `.kt` | tree-sitter | kotlin | kotlin |
| `.kts` | tree-sitter | kotlin | kotlin |
| `.pl` | tree-sitter | perl | perl |
| `.pm` | tree-sitter | perl | perl |
| `.psgi` | tree-sitter | perl | perl |
| `.cs` | tree-sitter | csharp | csharp |

#### Scenario: Newly supported extension uses tree-sitter by default
- **WHEN** no `extractors` section is provided in `graphos.yaml`
- **THEN** `.php`, `.kt`, `.pl`, and `.cs` files are extracted with `mode: tree-sitter` and the corresponding grammar shown above

### Requirement: Grammar extension registry includes new extensions

`Grammar.knownExtensions` SHALL contain entries for `.php`, `.kt`, `.kts`, `.pl`, `.pm`, `.psgi`, and `.cs`, each mapping to a `LanguageInfo` whose `liGrammarName` equals the configured grammar (`php`, `kotlin`, `perl`, `csharp` respectively) and whose `liFileType` is `CodeFile`.

#### Scenario: Extension lookup succeeds
- **WHEN** `languageForExt` is called with any of `.php`, `.kt`, `.pl`, or `.cs`
- **THEN** it returns `Just` with the matching `LanguageInfo`
"

### Requirement: Command extractor dispatch

Extract/Core.hs SHALL partition files into command extractors in addition to
tree-sitter, LSP and stub, dispatching with same streaming accumulation,
progress logging and cache write-through.

#### Scenario: Command files dispatched separately

- **WHEN** repository contains files configured mode command
- **THEN** they are not stubbed and processed by command runner

### Requirement: Runtime grammar counts as tree-sitter

A tree-sitter entry with grammar_path SHALL be treated as ExtractTreeSitter for
dispatch/fingerprint/cache but use runtime loader; incompatible grammars fall
back to stub without aborting.

#### Scenario: Runtime grammar files cached like tree-sitter

- **WHEN** runtime-grammar file unchanged
- **THEN** cached extraction reused without loading library

### Requirement: Config schema validation

Config loader SHALL reject inconsistent extractor entries and missing required
fields (command for command; grammar for tree-sitter) before build.

#### Scenario: Inconsistent config fails fast at load

- **WHEN** ".x": { mode: command } has no command
- **THEN** config loading fails naming extension and missing field

### Requirement: Tree-sitter grammar binding for C

The system SHALL provide a tree-sitter language binding for the `c` grammar, compiled at an ABI the
bundled tree-sitter runtime accepts (9–11), so that `getGrammarPtr "c"` returns a valid language
pointer. A `.c` file SHALL produce a module node and nodes for its function definitions, struct,
union and enum specifiers with a body, type definitions and `#include` directives, and SHALL NOT log
a missing-grammar warning.

#### Scenario: C file parsed with tree-sitter
- **WHEN** a `.c` file containing `#include "util.h"`, `struct item { int n; };` and `int main(void) { return 0; }` is extracted at function granularity
- **THEN** the extraction holds a `Module` node for the file, a `Struct` node `item`, a `Function` node `main` and an `Import` node for the include, and no `No grammar for c` warning is logged

### Requirement: C headers are parsed with the C++ grammar

The default extractor for `.h` SHALL use the `cpp` grammar with language id `cpp`, consistently with
the grammar extension registry, so that C headers and C++ headers both produce symbol nodes. `.c`
SHALL keep the `c` grammar.

#### Scenario: Header-only C++ library header
- **WHEN** a `.h` file declares `namespace fmt { template <typename T> class buffer {}; }` and no `extractors` section is configured
- **THEN** the file is extracted with the `cpp` grammar and produces `Namespace` `fmt` and `Class` `buffer` nodes, not a stub

#### Scenario: Forward declarations in C++
- **WHEN** a `.hpp` file declares `class Fwd;`, `struct fwd;` and `class Real { Fwd *f; };`
- **THEN** the file produces a `Class` node `Real` and no node for `Fwd` or `fwd`: a `class`, `struct`, `union` or `enum` specifier without a body is a reference, not a definition, in C and C++ alike

#### Scenario: Plain C header
- **WHEN** a `.h` file declares `struct cmd_entry { const char *name; };` and `int cmd_find(const char *);`
- **THEN** the file produces a `Struct` node `cmd_entry` and is not a stub

### Requirement: Tree-sitter grammar bindings for Scala and Elixir

The system SHALL provide tree-sitter language bindings for the `scala` and `elixir` grammars,
compiled at ABI 9–11. The default extractors SHALL route `.scala` and `.sbt` to `scala` (language id
`scala`) and `.ex` and `.exs` to `elixir` (language id `elixir`), and the grammar extension registry
SHALL list the same four extensions as code files.

#### Scenario: Scala file parsed with tree-sitter
- **WHEN** a `.scala` file containing `package shop`, `import shop.model.Item`, `object Main { def run(): Unit = () }` and `class Cart` is extracted with no `extractors` configured
- **THEN** the file produces an `Object` node `Main`, a `Class` node `Cart`, a `Function` node `run` and an `Import` node, rather than a stub

#### Scenario: Elixir file parsed with tree-sitter
- **WHEN** a `.ex` file containing `defmodule Shop.Cart do alias Shop.Item; def total(c), do: 0; defp helper, do: 1 end` is extracted with no `extractors` configured
- **THEN** the file produces a module node `Shop.Cart`, `Function` nodes `total` and `helper`, and an `Import` node for the alias, rather than a stub

### Requirement: Script blocks of single-file components are extracted

`.svelte` and `.vue` files SHALL be extracted by locating each `<script>` element of the file and
parsing its content with the TypeScript grammar when the element declares `lang="ts"` (or
`lang="typescript"`) and with the TSX/JavaScript grammar otherwise. The component file SHALL be the
module node; the symbols of all its script blocks SHALL be contained in it; every node's line range
SHALL be expressed in lines of the component file, not of the script block. A component with no
script block SHALL produce its module node only, without a warning. Import declarations in the
script blocks SHALL produce `imports` edges under the same rules as TypeScript and JavaScript files.

#### Scenario: Vue component with a TypeScript script block
- **WHEN** a `.vue` file has a `<template>` of 10 lines followed by `<script lang="ts">` whose third line is `export function useCart() {}` and which imports `./store`
- **THEN** the extraction holds a module node for the `.vue` file, a `Function` node `useCart` whose start line is the line of that declaration in the `.vue` file, and an `imports` edge from the component to the module node of `store.ts`

#### Scenario: Svelte component with an instance and a module script
- **WHEN** a `.svelte` file has `<script context="module">` declaring `export const prerender = true` and `<script>` declaring `function submit() {}`
- **THEN** both `prerender` and `submit` are contained in the component's module node

#### Scenario: Markup-only component
- **WHEN** a `.vue` file has a `<template>` and no `<script>` element
- **THEN** it produces exactly one module node and no warning

### Requirement: Every default extractor resolves to a linked grammar

Every extension that `defaultExtractors` routes to tree-sitter SHALL name a grammar for which
`getGrammarPtr` returns a language pointer, or a grammar handled by a built-in extractor (markdown,
single-file components). Extensions with no grammar SHALL be absent from `defaultExtractors` and
SHALL fall to stub extraction, which the stub-coverage report already counts; the one exception is
`nix`, which stays listed and is reported by the startup missing-grammar warning until a grammar is
linked.

#### Scenario: Default table is consistent with the linked grammars
- **WHEN** the test suite enumerates `defaultExtractors`
- **THEN** every tree-sitter entry other than `nix` has a grammar with a binding or a built-in extractor

#### Scenario: No per-file warning storm on a C repository
- **WHEN** the pipeline runs on a tree of 25 `.c` and 47 `.h` files with default configuration
- **THEN** no `No grammar for` warning is logged and every file produces at least one non-stub node

### Requirement: Top-level C and C++ declarations with initialisers are symbols

At function and fine granularity, tree-sitter extraction of a C or C++ file SHALL emit one node per
declarator of every declaration that stands at file scope or directly in a namespace and has an
initialiser. The node SHALL be labelled with the declarator's identifier, found through the
declarator chain only (pointer, reference, parenthesised, array and function declarators) and never
in the initialiser, contained in the file's module node (or its namespace node), and have kind
`Constant` when the declaration's specifiers carry a `const` or `constexpr` qualifier or the pointer
nearest the name is `*const`, and `Variable` otherwise. A declaration with no initialiser (function
prototypes, `extern` declarations, tentative definitions) SHALL NOT produce a node. A declaration
with a parse error in its specifiers or declarators, or whose declarator is named by a C/C++
keyword, SHALL NOT produce a node. Declarations
inside function bodies SHALL NOT produce nodes at function granularity. At file granularity none of
these nodes SHALL be emitted.

#### Scenario: tmux command table entry
- **WHEN** `cmd-attach-session.c` contains `const struct cmd_entry cmd_attach_session_entry = { .name = "attach-session", .exec = cmd_attach_session_exec };`
- **THEN** the extraction holds a `Constant` node labelled `cmd_attach_session_entry` contained in the module node of `cmd-attach-session.c`

#### Scenario: Reference and function-pointer declarators
- **WHEN** a `.cpp` file contains `int x = 3; int &ref = x;` and a `.c` file contains `void (*cb)(int) = 0; int (*other)(void) = 0;`
- **THEN** the nodes are labelled `x`, `ref`, `cb` and `other`, each with its own id

#### Scenario: Misread macro declaration
- **WHEN** a `.cc` file contains `FMT_END_NAMESPACE` followed by `static_assert(!std::is_copy_constructible<bigint>::value, "");`
- **THEN** no node `static_assert` is emitted

#### Scenario: Several declarators
- **WHEN** a `.c` file contains `static int a = 1, b;`
- **THEN** a `Variable` node `a` is emitted and no node `b` is emitted

#### Scenario: Prototype is not a symbol
- **WHEN** a `.h` file contains `int cmd_find_target(struct cmd_find_state *, int);` and `extern const struct cmd_entry cmd_attach_session_entry;`
- **THEN** neither declaration produces a node

#### Scenario: Local variable excluded
- **WHEN** a function body declares `int n = 0;` and extraction runs at function granularity
- **THEN** no node `n` is emitted

### Requirement: Module-level constants and variables carry their shape

Every node of kind `Constant` or `Variable` emitted at module or namespace level for C, C++,
TypeScript, JavaScript, Go or Rust SHALL carry in its `extra` object:

- `declared_type`: the type as written in the declaration, whitespace-normalised (e.g.
  `struct cmd_entry`, `Record<string, Handler>`, `[u8; 4]`), a C/C++ specifier with a body written
  up to its body (`struct pt`, or `struct <anonymous>` without a name), or absent when the
  declaration writes no type;
- `initializer_kind`: exactly one of `aggregate` (brace initialiser list, struct/composite literal,
  object literal), `array` (array literal or array expression), `string`, `number`, `boolean`,
  `function` (function, arrow function, lambda or closure), `call` (call or `new` expression),
  `reference` (a bare identifier or member path), or `other`; absent when there is no initialiser.

The keys SHALL be serialised under the node's `extra` in `graph.json`, next to the keys the node
already carries, and SHALL NOT change node ids, labels or kinds. A Go node stands for a whole `var` /
`const` declaration; one that declares more than one name (a grouped `var ( … )` or `var a, b = 1, 2`)
has no single shape and SHALL carry neither key. A TS/JS binding inside a block (`if (c) { const x = 1 }` at the top of a
file) is not module-level and SHALL carry neither key.

#### Scenario: C aggregate constant
- **WHEN** the tmux table entry of the previous requirement is extracted
- **THEN** its node has `extra.declared_type = "struct cmd_entry"` and `extra.initializer_kind = "aggregate"`

#### Scenario: TypeScript handler map
- **WHEN** a `.ts` file contains `export const handlers: Record<string, Handler> = { list, add };`
- **THEN** the `handlers` node has `extra.declared_type = "Record<string, Handler>"` and `extra.initializer_kind = "aggregate"`

#### Scenario: Go and Rust constants
- **WHEN** a `.go` file contains `var Default = Config{Port: 80}` and a `.rs` file contains `static NAME: &str = "x";`
- **THEN** the Go node has `initializer_kind = "aggregate"` and no `declared_type`, and the Rust node has `declared_type = "&str"` and `initializer_kind = "string"`

#### Scenario: Grouped Go declaration
- **WHEN** a `.go` file contains `var ( a = 1; b = "x" )`
- **THEN** its `Variable` node carries neither `declared_type` nor `initializer_kind`

#### Scenario: Arrow function constant
- **WHEN** a `.js` file contains `const run = () => 0;`
- **THEN** the `run` node has `extra.initializer_kind = "function"`

#### Scenario: Symbol family is queryable
- **WHEN** a C repository holds `cmd-a.c` and `cmd-b.c`, each defining a `const struct cmd_entry cmd_<x>_entry` aggregate
- **THEN** selecting nodes of `graph.json` with kind `Constant`, `declared_type = "struct cmd_entry"` and a label matching `cmd_*_entry` returns exactly one node per file

### Requirement: Tree-sitter grammar binding for shell scripts

The system SHALL provide a tree-sitter language binding for the `bash` grammar, compiled at ABI
9–11, so that `getGrammarPtr "bash"` returns a valid language pointer. The file extension
configuration SHALL list `.sh`, `.bash` and `.zsh` as code, and the default extractors SHALL route
them, and every extensionless file detected as shell by its shebang, to tree-sitter with grammar
`bash` and language id `shellscript`. Extensionless files detected as another language SHALL use the
default extractor of that language's primary extension (`.py`, `.js`, `.rb`, `.pl`).

#### Scenario: Shell file gets a module node
- **WHEN** the pipeline runs on a tree holding `install.sh` and no `extractors` section is configured
- **THEN** `graph.json` holds a module node whose `source_file` is `install.sh`

#### Scenario: Extensionless python script uses the python extractor
- **WHEN** `bin/tool` is detected as python by its shebang
- **THEN** it is extracted with the python grammar and its `def` functions become Function nodes

### Requirement: Shell functions and calls

Tree-sitter extraction of a shell script SHALL emit a Function node for each `function_definition`,
in both the `name() { … }` and `function name { … }` forms, contained in the file's module node. It
SHALL emit a `calls` edge from the enclosing function (or the module node, for top-level commands)
to a Function node when a command's name is exactly the name of a function defined in the same file
or in a file it sources (see `import-resolution`, "Shell source resolution"). Commands naming
anything else (builtins, external programs, variables) SHALL produce no edge.

#### Scenario: Functions and an internal call
- **WHEN** `nvm.sh` defines `nvm_echo() { … }` and `function nvm_install { nvm_echo "x"; }`
- **THEN** the extraction holds Function nodes `nvm_echo` and `nvm_install` and a `calls` edge from `nvm_install` to `nvm_echo`

#### Scenario: External command yields no edge
- **WHEN** a function body runs `curl -fsSL "$url"` and no function named `curl` is defined
- **THEN** no `calls` edge is emitted for that command

#### Scenario: Call into a sourced file
- **WHEN** `test/fast/a.sh` sources `../../nvm.sh` and runs `nvm_echo hi` at top level
- **THEN** a `calls` edge goes from the module node of `test/fast/a.sh` to the `nvm_echo` node of `nvm.sh`

### Requirement: Tree-sitter grammar binding for HCL

The system SHALL provide a tree-sitter language binding for the `hcl` grammar, compiled at ABI
9–11, so that `getGrammarPtr "hcl"` returns a valid language pointer. The file extension
configuration SHALL list `.tf`, `.tfvars` and `.hcl` as code, and the default extractors SHALL
route `.tf` and `.tfvars` to grammar `hcl` with language id `terraform`, and `.hcl` to grammar `hcl`
with language id `hcl`.

#### Scenario: Terraform file gets a module node
- **WHEN** the pipeline runs on a tree holding `main.tf` and no `extractors` section is configured
- **THEN** `graph.json` holds a module node whose `source_file` is `main.tf`, and no missing-grammar warning is logged

### Requirement: Terraform blocks become symbol nodes

Tree-sitter extraction of a `.tf` file SHALL emit one node per top-level block, contained in the
file's module node, labelled and kinded as follows:

| Block | Label | Kind |
|---|---|---|
| `resource "T" "N"` | `T.N` | `Resource` |
| `data "T" "N"` | `data.T.N` | `DataSource` |
| `variable "N"` | `var.N` | `Variable` |
| `output "N"` | `output.N` | `Output` |
| each attribute `N` of a `locals` block | `local.N` | `Local` |
| `module "N"` | `module.N` | `ModuleCall` |
| `provider "P"` | `provider.P`, or `provider.P.A` when it sets `alias = "A"` | `Provider` |
| `terraform`, any other block | block type and labels joined by `.` | `Block` |

Nested blocks (`lifecycle`, `ingress`, `dynamic`) SHALL NOT become nodes at function granularity.
A `.tfvars` file SHALL emit one `var.N` node of kind `VariableValue` per top-level attribute. A
`.hcl` file SHALL emit its top-level blocks with kind `Block`. A block whose header holds a parse
error SHALL NOT be labelled from the error text: when the error ends, on a new line, with a block
type followed by well-formed labels (the grammar's recovery merged the next block into the broken
one), that next block SHALL be emitted; otherwise no node SHALL be emitted for it. The module node
of a file with parse errors SHALL carry their count in `extra.hcl_parse_errors`.

#### Scenario: Root module resources
- **WHEN** `main.tf` contains `resource "aws_vpc" "this" { … }`, `locals { len = 3 }` and `module "sub" { source = "./modules/sub" }`
- **THEN** the extraction holds a `Resource` node `aws_vpc.this`, a `Local` node `local.len` and a `ModuleCall` node `module.sub`, each contained in the module node of `main.tf`

#### Scenario: A parse error does not swallow the next block
- **WHEN** `main.tf` contains `locals { 名前 = "x" }` followed by `resource "aws_vpc" "b" {}`
- **THEN** the extraction holds a `Resource` node `aws_vpc.b`, no node labelled from the `locals` block, and the module node carries `extra.hcl_parse_errors`

#### Scenario: Variables and outputs
- **WHEN** `variables.tf` declares `variable "cidr" {}` and `outputs.tf` declares `output "vpc_id" { value = aws_vpc.this.id }`
- **THEN** the extraction holds a `Variable` node `var.cidr` and an `Output` node `output.vpc_id`

### Requirement: References resolve within the module directory

An expression inside a Terraform block that references another block — a traversal starting with a
resource type and name (`aws_vpc.this…`), `data.T.N`, `var.N`, `local.N` or `module.N` — SHALL
produce one `references` edge from the enclosing block's node to the referenced block's node when
the referenced block is declared in any `.tf` file of the same directory. A reference with no
matching declaration in the directory, or to `each`, `count`, `path`, `self` or `terraform`, SHALL
produce no edge. Repeated references between the same two blocks SHALL produce one edge. A
`.tfvars` assignment SHALL reference the `var.N` declared in a `.tf` file of the same directory.
When an address is declared more than once in the directory, the edge SHALL go to the declaration
outside override files (`override.tf`, `*_override.tf`) when there is exactly one, and no edge
SHALL be emitted otherwise. The edges SHALL be recomputed from the whole corpus on every build,
replacing the `references` edges of Terraform nodes already present, so an incremental build
yields the edges of a full build.

#### Scenario: Cross-file reference in one module
- **WHEN** `outputs.tf` declares `output "vpc_id" { value = aws_vpc.this.id }` and `main.tf` in the same directory declares `resource "aws_vpc" "this"`
- **THEN** a `references` edge goes from `output.vpc_id` to `aws_vpc.this`

#### Scenario: Reference outside the directory is not resolved
- **WHEN** `examples/simple/main.tf` references `var.cidr` and only the root module declares `variable "cidr"`
- **THEN** no `references` edge is emitted for it

#### Scenario: Override file
- **WHEN** `main.tf` declares `resource "aws_vpc" "this"` and `main_override.tf` redeclares it, and `outputs.tf` references `aws_vpc.this.id`
- **THEN** the only `references` edge for it goes to the `aws_vpc.this` node of `main.tf`

#### Scenario: Incremental build after a sibling change
- **WHEN** `override.tf` declares `aws_vpc.b`, `outputs.tf` references it, and a watch-mode build re-extracts `main.tf` after it also declares `aws_vpc.b`
- **THEN** the only `references` edge for it goes to the node of `main.tf`, as in a full build

#### Scenario: Meta-arguments are ignored
- **WHEN** a block uses `count.index` and `each.key`
- **THEN** no edge is emitted for them
