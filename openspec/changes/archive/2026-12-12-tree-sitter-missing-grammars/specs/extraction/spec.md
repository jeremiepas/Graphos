## ADDED Requirements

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
