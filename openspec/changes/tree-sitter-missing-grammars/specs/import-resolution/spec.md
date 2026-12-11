## ADDED Requirements

### Requirement: C and C++ include resolution

Tree-sitter extraction of C and C++ files (`.c`, `.h`, `.cpp`, `.hpp`, `.cc`, `.cxx`, `.hh`,
`.hxx`) SHALL emit one `imports` edge per `#include` directive, from the file's module node:

- A quoted include (`#include "path"`) SHALL resolve, in order, against the including file's
  directory, then against each include root of the repository; the first existing file wins and the
  edge targets that file's module node. Include roots are, in order, the repository root, its
  `src` directory and every directory named `include`, discovered from the detected files without
  reading any build system file.
- An angle include (`#include <name>`) SHALL resolve against the include roots only, and otherwise
  target the placeholder `external:<name>`.
- A quoted include that resolves nowhere SHALL target `external:<path>` and be counted as
  unresolved in the resolution statistics.
- An include whose path is a macro (`#include MACRO`) SHALL produce no edge.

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
