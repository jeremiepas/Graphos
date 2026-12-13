## ADDED Requirements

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
