## ADDED Requirements

### Requirement: C and C++ include resolution

Tree-sitter extraction of C and C++ files (`.c`, `.h`, `.cpp`, `.hpp`, `.cc`, `.cxx`, `.hh`,
`.hxx`, `.inl`, `.ipp`, `.tpp`) SHALL emit one `imports` edge per including file and target, from
the file's module node. Include roots are, in order, the repository root, its `src` directory and
every directory named `include`, discovered from the detected files without reading any build
system file. A path SHALL be looked up, the first existing file winning:

1. for a quoted include (`#include "path"`) only, in the including file's directory;
2. in the including file's nearest enclosing `include` directories (`<ancestor>/include`, walking
   up from the including directory);
3. in the repository root and its `src` directory;
4. in the other `include` directories: a single match wins; when two or more match, the include is
   ambiguous, SHALL be counted as ambiguous in the resolution statistics and SHALL target
   `external:<path>` rather than one of the matches.

- An include no step finds SHALL target the placeholder `external:<path>`, whose node id carries the
  language so it never merges with another language's module of the same name; a quoted one is
  also counted as unresolved.
- An include whose path is a macro (`#include MACRO`) SHALL produce no edge and no `Import` node.

Every `Import` node emitted for an include SHALL therefore be accompanied by an `imports` edge from
its enclosing file, satisfying the cross-file connectivity requirement for C and C++.

#### Scenario: Quoted include next to the source file
- **WHEN** `src/cmd.c` contains `#include "tmux.h"` and `src/tmux.h` exists
- **THEN** the module node of `src/cmd.c` has an `imports` edge to the module node of `src/tmux.h`

#### Scenario: Include through an include root
- **WHEN** `src/format.cc` contains `#include "fmt/core.h"` and the repository holds `include/fmt/core.h`
- **THEN** the edge targets the module node of `include/fmt/core.h`

#### Scenario: System header
- **WHEN** a `.c` file contains `#include <stdio.h>` and no repository file matches
- **THEN** it has an `imports` edge to a placeholder whose `source_file` is `external:stdio.h`

#### Scenario: Macro include
- **WHEN** a `.c` file contains `#include CONFIG_HEADER`
- **THEN** no `imports` edge is emitted for that directive

#### Scenario: No orphan include in C++
- **WHEN** a `.cpp` file containing `#include <vector>` is extracted
- **THEN** its `Import` node's enclosing module node has an `imports` edge to `external:vector`

#### Scenario: Two libraries with a header of the same name
- **WHEN** `liba/include/util.h` and `libb/include/util.h` exist, `libb/src/b.c` contains `#include "util.h"` and `main.c` at the repository root contains `#include "util.h"`
- **THEN** the edge of `libb/src/b.c` targets `libb/include/util.h`, and the include of `main.c` targets `external:util.h` and is counted as ambiguous

#### Scenario: Header and source of the same name
- **WHEN** `src/foo.c` and `src/foo.h` are both extracted
- **THEN** no node id of one file equals a node id of the other

### Requirement: Scala and Elixir imports have edges

Tree-sitter extraction of Scala files SHALL resolve every `import` (`import a.b.C`, the wildcard
`import a.b._`, each selector of `import a.b.{C, D => E}`) like a Java import, against `.scala`
then `.java` files under the JVM source roots (`src/main/scala`, `src/main/java` and their test
counterparts), and otherwise target `external:<specifier>`. Tree-sitter extraction of Elixir files
SHALL resolve the module named by every `alias`, `import`, `require` and `use` to the `defmodule`
node of that name in `<root>/lib/<path>.ex` or `<root>/test/support/<path>.ex`, where `<root>` is
the nearest directory holding `mix.exs` and `<path>` the underscored module path
(`Shop.CartItem` → `shop/cart_item`), and otherwise to `external:<module>`. Every `Import` node of
these languages SHALL thereby be accompanied by an `imports` edge.

#### Scenario: Scala import of a project class
- **WHEN** `src/main/scala/shop/Main.scala` contains `import shop.model.Item` and `src/main/scala/shop/model/Item.scala` exists
- **THEN** the module node of `Main.scala` has an `imports` edge to `Item.scala`

#### Scenario: Elixir alias of a project module
- **WHEN** `lib/shop/cart.ex` (under a `mix.exs` root) contains `alias Shop.CartItem` and `lib/shop/cart_item.ex` declares `defmodule Shop.CartItem`
- **THEN** the module node of `cart.ex` has an `imports` edge to the `Shop.CartItem` module node, and `use GenServer` gives an edge to `external:GenServer`

