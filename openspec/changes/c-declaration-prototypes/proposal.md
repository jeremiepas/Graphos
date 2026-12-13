## Why

A C or C++ header that only declares — function prototypes, `extern` variables — produces no symbol
node today, so the graph holds no node a call into a library can end on. After
`tree-sitter-missing-grammars` (#351) and `declaration-symbol-shapes` (#353) the measured gap is
fmt 1 of 26 headers without symbols, ugrep 10 of 57, tmux 5 of 10, and #353's requirement excludes
prototypes, `extern` declarations and tentative definitions on purpose. The calls themselves are
lost too: a C `#include` binds no name, so a call from `cmd-find.c` to `window_find_by_id`, declared
in `tmux.h` and defined in `window.c`, resolves to nothing and is dropped. tmux alone declares about a
thousand functions in `tmux.h`; none of the cross-file calls into them is in the graph.

## What Changes

- **Prototypes and `extern` declarations become symbol nodes.** At function and fine granularity a
  file-scope (or namespace-scope) C/C++ declaration without an initialiser yields one node per
  declarator: a function declarator gives a `Function` node, an `extern` object declarator a
  `Variable` / `Constant` node, both marked `extra.declaration = true`. A prototype of a name the
  same file defines (a forward declaration) is not emitted, so ids never collide inside one file.
- **Tentative definitions become definitions.** A file-scope object declaration without initialiser
  and without `extern` (`struct options *global_options;` in `tmux.c`) is a definition in C and C++
  and yields a `Variable` / `Constant` node without the declaration mark. `static` file-scope
  definitions carry `extra.linkage = "internal"`.
- **Declarations link to their definition.** A build-stage pass over the merged corpus links each
  declaration node to the single external-linkage definition of the same name and kind family in a
  C/C++ file, with an `implements` edge from the definition to the declaration. No definition (a
  library API) or more than one (overloads, several binaries) leaves the declaration unlinked.
- **C/C++ calls resolve through `#include`.** An unqualified call whose callee is neither defined
  in the file nor otherwise bound becomes a pending call scoped to the file's includes. The build
  stage looks the name up in the transitive closure of the file's in-corpus `#include` targets and
  ends the `calls` edge on the linked definition when there is exactly one, on the declaration when
  it has none, and emits nothing when the name is ambiguous. A `calls` edge that ends on a linked
  declaration in the same file is moved to the definition the same way.
- **Function-like and object-like macros stay out** (non-goal; see design).
- Cache fingerprint bumps (`callEdges` 6, a new `cDeclarations` key); `docs/reference/graph-json.md`
  documents `extra.declaration`, `extra.linkage` and the `implements` link.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `extraction`: C/C++ prototypes, `extern` declarations and tentative definitions become symbol
  nodes (replaces #353's "Top-level C and C++ declarations with initialisers are symbols", which
  excluded them and whose "Prototype is not a symbol" scenario cannot be carried over, by "Top-level
  C and C++ declarations are symbols"); declaration ↔ definition linking.
- `call-graph`: C/C++ calls to a name declared in an included header resolve to its definition (or
  declaration) in the built graph.
- `identifier-resolution`: a name shared by a C/C++ definition and the declarations linked to it
  resolves to the definition, so `graphos callers <function>` keeps working on C code now that a
  header prototype is a second node of the same name.

`import-resolution` is read, not changed: the pass follows the `imports` edges its C/C++ include
requirement already produces.

## Impact

- Code: `Infrastructure/Extract/TreeSitter/Convert.hs` (`markCFileScope`: declarators without
  initialiser, the same-file forward-declaration filter, `static` linkage, include-scoped pending
  calls), `Domain/Types/Graph.hs` (`PendingCall` scope), `UseCase/CallResolution.hs` (declaration
  linking, include-closure resolution, retargeting through declarations), `UseCase/Extract/Core.hs`
  (fingerprint), tests in `GrammarsSpec` and the call-resolution spec, `docs/reference/graph-json.md`.
- Graph size: C/C++ corpora gain one node per declared external function or variable (tmux: roughly
  a thousand, mostly in `tmux.h`), one `contains` and at most one `implements` edge each, and their
  cross-file `calls` edges; other languages are unchanged. Measured on fmt, ugrep and tmux before
  merge.
- Headers that still produce no symbol after this change are forwarding headers (fmt
  `include/fmt/base.h` is one `#include "core.h"`) and macro-only headers (tmux `compat/queue.h`,
  `compat/tree.h`); they are expected and reported, not fixed here.
- Node ids: unchanged scheme. #351's full-file-name ids keep `foo.c` / `foo.h` apart; #362 (16-bit
  directory hash collisions in ids) becomes more likely to bite because headers now emit many nodes
  — noted, not fixed here.
- Ordering: the `extraction` delta modifies a requirement added by `declaration-symbol-shapes`, so
  this change archives after that one.
