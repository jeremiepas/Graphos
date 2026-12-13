## REMOVED Requirements

### Requirement: Top-level C and C++ declarations with initialisers are symbols
**Reason**: Its scope ("with initialisers") and its scenario "Prototype is not a symbol" excluded
prototypes, `extern` declarations and tentative definitions on purpose (declaration-symbol-shapes
D1); this change makes them symbols, so the requirement is replaced as a whole rather than
modified in place.
**Migration**: Superseded by "Top-level C and C++ declarations are symbols" below, which keeps
every rule and scenario of this requirement for declarations with an initialiser (same nodes, same
ids, same shapes) and adds the declarations without one. Cached extractions are re-extracted once
through the `cDeclarations` fingerprint entry.

## ADDED Requirements

### Requirement: Top-level C and C++ declarations are symbols

At function and fine granularity, tree-sitter extraction of a C or C++ file SHALL emit one node per
declarator of every declaration that stands at file scope or directly in a namespace, whether or not
it has an initialiser. The node SHALL be labelled with the declarator's identifier, found through the
declarator chain only (pointer, reference, parenthesised, array and function declarators) and never
in the initialiser, and contained in the file's module node (or its namespace node). Its kind and
marks SHALL be:

- a declarator whose chain reaches the name through a function declarator not enclosed in a
  parenthesised declarator (a function prototype: `int f(void);`, `char *xstrdup(const char *);`)
  SHALL produce a `Function` node with `extra.declaration = true`;
- any other declarator (an object) SHALL produce a node of kind `Constant` when the declaration's
  specifiers carry a `const` or `constexpr` qualifier or the pointer nearest the name is `*const`,
  and `Variable` otherwise (a function pointer `void (*cb)(int);` is an object);
- an object declarator of a declaration whose storage class is `extern` and that has no initialiser
  SHALL carry `extra.declaration = true`; an object declarator with an initialiser, or without
  initialiser and without `extern` (a C tentative definition, a C++ definition), is a definition and
  SHALL NOT carry the mark;
- a node of a declaration whose storage class is `static`, the node of a file-scope function
  definition whose storage class is `static`, and every such node inside an anonymous namespace
  SHALL carry `extra.linkage = "internal"`; no other node SHALL carry the `linkage` key;
- such a node (a declarator or a file-scope function definition) inside a namespace, or named by a
  qualified name (`void A::f() {}`, `int Query::mode_ = 0;`), SHALL carry `extra.scope`: the
  enclosing namespace names, then the qualifier, joined by `::` (`a::b`, `A`; `(anonymous)` for an
  anonymous namespace).

Within one file, one kind family (`Function`; `Variable` / `Constant`) and one scope, a declarator
without initialiser SHALL NOT produce a node when the same file emits a node of the same label from a
function definition or an initialised declarator with a compatible parameter list (a forward
declaration of a function the file defines; a tentative definition `static const T tbl[];` ahead of
`static const T tbl[] = { … };`), also when both stand on one line. Two parameter lists are
compatible when they are equal without parameter names and whitespace, or when either is empty
(`()`, `(void)`); objects have none. Of several declarators without initialiser of one label,
family, scope and parameter list, a tentative definition SHALL win over the declarations, and the
earliest SHALL be the one emitted (a repeated prototype; `extern int x;` followed by `int x;` emits
`int x;`); C++ overloads (`int f(int); int f(double);`) are each emitted. When two emitted nodes
share a base id, a node of a declarator with initialiser or a function definition SHALL keep the
plain id and the declarator without initialiser SHALL take the `#L<line>` suffix, followed by
`C<column>` when another node of that base id already took that line's suffix (two overload
prototypes on one line). Outside `.c` files, a prototype or function definition with a non-empty
parameter list SHALL carry it in `extra.parameters`, without parameter names and whitespace
(`const char *s` gives `constchar*`). So every node id
emitted before this requirement stays emitted, for the same declaration. A declaration with a parse error in its specifiers or
declarators, or whose declarator is named by a C/C++ keyword, SHALL NOT produce a node; nor SHALL a
declarator without initialiser of a declaration holding a token the parser inserted as missing, nor
a prototype whose name is qualified (`T A::f(…);`, which declares no namespace-scope function). Declarations inside function bodies and
member declarations inside class, struct or union bodies SHALL NOT produce nodes at function
granularity. At file granularity none of these nodes SHALL be emitted. Preprocessor macros
(`#define`) SHALL NOT produce nodes.

#### Scenario: tmux command table entry
- **WHEN** `cmd-attach-session.c` contains `const struct cmd_entry cmd_attach_session_entry = { .name = "attach-session", .exec = cmd_attach_session_exec };`
- **THEN** the extraction holds a `Constant` node labelled `cmd_attach_session_entry` contained in the module node of `cmd-attach-session.c`, without `extra.declaration`

#### Scenario: Reference and function-pointer declarators
- **WHEN** a `.cpp` file contains `int x = 3; int &ref = x;` and a `.c` file contains `void (*cb)(int) = 0; int (*other)(void) = 0;`
- **THEN** the nodes are labelled `x`, `ref`, `cb` and `other`, each with its own id, and none is a `Function` node

#### Scenario: Misread macro declaration
- **WHEN** a `.cc` file contains `FMT_END_NAMESPACE` followed by `static_assert(!std::is_copy_constructible<bigint>::value, "");`
- **THEN** no node `static_assert` is emitted

#### Scenario: Several declarators
- **WHEN** a `.c` file contains `static int a = 1, b;`
- **THEN** `Variable` nodes `a` and `b` are emitted, both with `extra.linkage = "internal"` and neither with `extra.declaration`

#### Scenario: Prototype and extern declaration in a header
- **WHEN** a `.h` file contains `int cmd_find_target(struct cmd_find_state *, int);` and `extern const struct cmd_entry cmd_attach_session_entry;`
- **THEN** the extraction holds a `Function` node `cmd_find_target` and a `Constant` node `cmd_attach_session_entry`, both with `extra.declaration = true` and contained in the header's module node

#### Scenario: Pointer-returning prototype
- **WHEN** a `.h` file contains `char *xstrdup(const char *);`
- **THEN** the extraction holds a `Function` node `xstrdup` with `extra.declaration = true`

#### Scenario: Tentative definition
- **WHEN** `tmux.c` contains `struct options *global_options;` at file scope
- **THEN** the extraction holds a `Variable` node `global_options` without `extra.declaration`, with `extra.declared_type = "struct options"` and no `extra.initializer_kind`

#### Scenario: Forward declaration of a same-file function
- **WHEN** a `.c` file contains `static void helper(void);` and later `static void helper(void) { }`
- **THEN** exactly one node `helper` is emitted, the definition, without `extra.declaration`

#### Scenario: Tentative definition ahead of its initialised definition
- **WHEN** `input.c` contains `static const struct input_transition input_state_ground_table[];` and later `static const struct input_transition input_state_ground_table[] = { … };`
- **THEN** exactly one node `input_state_ground_table` is emitted, the initialised one, with the id it had before declarations were symbols

#### Scenario: Declaration closed by a missing token
- **WHEN** a `.cc` file contains `std::string OsStackTraceGetter::CurrentStackTrace(int max_depth, int skip_count)` followed by `GTEST_LOCK_EXCLUDED_(mutex_) { … }`, which the parser reads as a declaration closed by a missing `;`
- **THEN** no node `CurrentStackTrace` is emitted

#### Scenario: Prototype misread because of an attribute macro
- **WHEN** a `.h` file contains `void printflike(1, 2) cfg_add_cause(const char *, ...);` and the parser reports an error in that declaration
- **THEN** no node is emitted for that declaration

#### Scenario: Local variable and member declarations excluded
- **WHEN** a function body declares `int n = 0;`, a struct body declares `int (*fn)(void);` and extraction runs at function granularity
- **THEN** no node `n` and no node `fn` is emitted

#### Scenario: Declaration and definition on one line
- **WHEN** a `.c` file contains `int g(int); int g(int a) { return a; }`, `extern int x; int x = 1;` and `int y = 2; extern int y;`, each on one line, and `void h(void) { g(x); }`
- **THEN** the nodes `g`, `x` and `y` are the definitions, without `extra.declaration`, and the graph contains a `calls` edge from `h` to `g`

#### Scenario: Namespaces, overloads and member definitions
- **WHEN** a `.cpp` file contains `int f(int); int f(double);`, `namespace a { int k(); }`, `namespace b { int k() { return 1; } }`, `int S::m() { return 0; }` and `int m();`
- **THEN** both prototypes `f` are nodes, `a::k` is a declaration node with `extra.scope = "a"` beside the definition `k` with `extra.scope = "b"`, which keeps the plain id, and the free prototype `m` is a node beside the definition `m` with `extra.scope = "S"`

#### Scenario: Macro-only header
- **WHEN** a `.h` file contains only `#define TAILQ_FIRST(head) ((head)->tqh_first)` inside an include guard
- **THEN** the file produces its module node and no other node

### Requirement: C and C++ declarations link to their definition

The built graph SHALL link every C/C++ node carrying `extra.declaration = true` and no
`extra.linkage = "internal"` to its definition when the corpus holds exactly one; a `static`
declaration names a definition of its own file, which that file does not emit beside it, and SHALL
NOT be linked. The candidates are the nodes of C or C++ files (`.c`, `.h`, `.cpp`, `.hpp`, `.cc`,
`.cxx`, `.hh`, `.hxx`, `.inl`, `.ipp`, `.tpp`) that have the same label and the same
`extra.scope` (both absent, or equal: a free prototype `f` is not implemented by `void A::f() {}`,
and `namespace ns { void f(); }` is implemented by `void ns::f() {}`), are not marked as
declarations, do not carry `extra.linkage = "internal"`, and are in the same kind family as the
declaration (`Function` for a `Function` declaration; `Variable` or `Constant` for a `Variable` or
`Constant` declaration). When there is exactly one candidate the graph SHALL contain an `implements`
edge from the candidate to the declaration. When there is none (a library API, a definition outside
the corpus) or more than one (overloads, two programs of one repository defining the same name), the
declaration SHALL have no such edge and SHALL be counted in the build log as unlinked or ambiguous.
Linking SHALL be name-based and SHALL NOT otherwise use parameter types: a candidate whose
`extra.parameters` differs from the declaration's, both present, SHALL NOT count (a C++ overload
`int f(char);` is not implemented by `int f(double d) { … }`). Two declarations of one name (the same
prototype in two headers) SHALL each be linked to the same definition.

#### Scenario: Header prototype and source definition
- **WHEN** `tmux.h` declares `struct window *window_find_by_id(u_int);` and `window.c` defines `struct window *window_find_by_id(u_int id) { … }`
- **THEN** the graph contains an `implements` edge from the `window_find_by_id` node of `window.c` to the `window_find_by_id` node of `tmux.h`

#### Scenario: extern variable and its tentative definition
- **WHEN** `tmux.h` contains `extern struct options *global_options;` and `tmux.c` contains `struct options *global_options;`
- **THEN** the graph contains an `implements` edge from the `global_options` node of `tmux.c` to the one of `tmux.h`

#### Scenario: Library API without definition
- **WHEN** a header declares `int pcre2_match(...)` and no corpus file defines `pcre2_match`
- **THEN** the declaration node exists and has no `implements` edge

#### Scenario: static definitions do not satisfy a declaration
- **WHEN** `util.h` declares `void log_line(const char *);`, `a.c` defines `static void log_line(const char *s) { }` and `b.c` defines `void log_line(const char *s) { }`
- **THEN** the declaration is linked to the definition in `b.c` only

#### Scenario: static declaration and member definitions are not linked
- **WHEN** `api.h` declares `static void sp(void);` and `void f(void);`, and `m.cpp` defines `struct A { void f(); }; void A::f() {}` and `void sp(void) {}`
- **THEN** neither declaration has an `implements` edge

#### Scenario: Definition in an .ipp file
- **WHEN** `api.hpp` includes `impl.ipp` and declares `int work(int);`, and `impl.ipp` defines `int work(int x) { … }`
- **THEN** the graph contains an `implements` edge from the `work` node of `impl.ipp` to the one of `api.hpp`

#### Scenario: Ambiguous definitions are not guessed
- **WHEN** a header declares `int main_loop(void);` and two source files each define a non-static `main_loop`
- **THEN** the declaration has no `implements` edge
