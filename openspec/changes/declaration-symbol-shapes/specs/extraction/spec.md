## ADDED Requirements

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
