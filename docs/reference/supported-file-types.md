# Supported File Types

Extraction is **tree-sitter-first by default** — no language server to install,
works offline, and covers every language below out of the box. LSP is an opt-in
override per extension (see [Tree-sitter vs. LSP](../explanation/architecture.md)
and the LSP notes in the [README](../../README.md)).

## Code (tree-sitter by default)

| Tier | Extensions | What you get |
|------|-----------|------------|
| Full symbols + resolved `imports` + `calls` | `.go` `.rs` | Class/function/method nodes, repo-resolved import edges to real files, name-matched call edges |
| Full symbols + `calls`, imports unresolved | `.ts` `.tsx` `.js` `.jsx` | Symbol nodes and call edges; import edges exist but target a specifier-derived placeholder, not a repo-verified file |
| Full symbols + resolved `imports`, no `calls` | `.rb` `.java` `.kt` `.kts` | Repo-resolved import edges (Kotlin resolves against `src/main/kotlin`, then Java interop); the call-matching mechanism only recognizes the `call_expression`/`new_expression` node names that Go/Rust/TS/JS grammars use — Ruby's/Java's/Kotlin's call nodes are named differently, so no call edges |
| Full symbols + placeholder `imports`, no `calls` | `.php` `.pl` `.pm` `.psgi` `.cs` | Class/method/field nodes plus import edges read off the unquoted specifier (`use Foo\Bar;`, `using System.Text;`) — the target is a specifier-derived placeholder, not a repo-verified file |
| Full symbols + resolved `imports` + same-file `calls` | `.py` `.pyw` | Class/function/method nodes; `import` and `from … import` (anywhere in the file, `if TYPE_CHECKING:` and function bodies included) resolve to the repository file of the module under the [Python source roots](#python-source-roots), one `external:<name>` node per standard-library or third-party top-level module; a call to a name imported from another file is not yet linked to its definition |
| Full symbols, Haskell's own import resolver, no `calls` | `.hs` `.lhs` | Module-qualified imports resolved via Haskell-specific logic, not the generic tree-sitter import path |
| Structure/data only | `.json` `.yaml` `.yml` `.sql` `.md` `.rst` `.adoc` | File- or document-level nodes, no symbols, no edges beyond containment. `.json`/`.yaml`/`.yml` collapse to one node per file; `.json` is in the default `file_extensions.code` list since #163 (before, pipeline runs did not detect it); a `.json` file above 10 MiB is not parsed and gets a stub node, with an INFO log line naming it |
| File-level only | `.xml` | One `File` node per file (`pom.xml`, Android layouts, manifests), no element structure. Counted as a detected file, never as a stubbed one, so it does not raise the stub-coverage warning. Drop `.xml` from `file_extensions.code` to stop detecting it. The node id carries a 64-bit hash of the directory (16 hex digits), so same-named XML files in different directories stay distinct nodes |
| C/C++ family + resolved `#include` | `.c` `.h` `.cpp` `.hpp` `.cc` `.cxx` `.hh` `.hxx` `.inl` `.ipp` `.tpp` | `.c` uses the `c` grammar, `.h` and the C++ extensions the `cpp` grammar (which also reads C headers): functions, structs, unions and enums with a body, typedefs, classes and namespaces. Every `#include` becomes an `imports` edge, see [C/C++ include roots](#cc-include-roots) |
| Symbols + resolved `imports` | `.scala` `.sbt` `.ex` `.exs` | Scala: classes, objects, traits, functions; Elixir: `defmodule` (a `Module` node named after the module), `def`/`defp`/`defmacro` functions. A Scala `import` resolves like a Java one (`.scala`, then `.java`, under `src/main/scala` and the other JVM roots); an Elixir `alias`/`import`/`require`/`use` resolves to the `defmodule` node in `lib/<underscored path>.ex` under the nearest `mix.exs`; anything else becomes `external:<name>`. The grammars are old ABI-11 revisions: Scala 3 indentation syntax and recent Elixir syntax may parse partially |
| Shell: functions + resolved `source` + `calls` | `.sh` `.bash` `.zsh`, and extensionless scripts with a shell shebang | Parsed with the `bash` grammar (zsh-only syntax yields `ERROR` subtrees; its functions still parse): a `Function` node per `f() { … }` and `function f { … }`. `source PATH` / `. PATH` becomes an `imports` edge, see [Shell sources](#shell-sources). A command named after a function of the same file, or of a file it sources, becomes a `calls` edge; `curl`, `grep` and other programs give none |
| Terraform / HCL: blocks + local `module` sources + in-module `references` | `.tf` `.tfvars` `.hcl` | Parsed with the `hcl` grammar. A `.tf` file gives one node per top-level block, named by its Terraform address (`aws_vpc.this`, `data.aws_region.current`, `var.cidr`, `output.vpc_id`, `local.len`, `module.vpc`, `provider.aws`); a local `module` source becomes `imports` edges to the `.tf` files of that directory, and a reference between blocks of one directory a `references` edge. `.tfvars` gives `VariableValue` nodes, `.hcl` (Terragrunt, Packer, Nomad) generic `Block` nodes. See [Terraform and HCL](#terraform-and-hcl) |
| COBOL: programs + resolved `COPY` + `calls` | `.cob` `.cbl` `.cpy` | Parsed with the vendored `tree-sitter-cobol` grammar (`cobol`, ABI 14, read by its own runtime), in its fixed- or free-format variant chosen per file (`source_format` pins it). A `Program` node per `PROGRAM-ID` (nested programs contained in their parent), named as the line reader reads it (the tree's names are used only when they agree), and `Section` / `Paragraph` nodes at `fine` from the parse tree, with the line reading kept on the lines the tree did not parse; a `Function` node per `FUNCTION-ID`. The module node counts the parse-error regions (`cobol_parse_errors`). `COPY` becomes an `imports` edge to the copybook of that name in the corpus, `CALL "Name"` a `calls` edge and `SET … TO ENTRY "Name"` a `references` edge to the program of that name, nearest scope first, or to a function of another language of the corpus (a C function called from COBOL). The sites and `END PROGRAM` are read line by line, so `REPLACING ==…==` pseudo-text or a GnuCOBOL clause the grammar cannot parse never hides a `COPY` or a call. See [COBOL](../tutorials/cobol.md). `mode: lsp` uses SuperBOL (`superbol-free lsp`) |
| Script blocks | `.vue` `.svelte` | Each `<script>` block is parsed with the TypeScript grammar (`lang="ts"`) or the TSX grammar (JavaScript), its line numbers counted in the component file. The component is the module node holding every script symbol; its imports resolve like TypeScript ones. `<template>` and `<style>` are not read; a component without a script block is one module node |
| Symbols + literal `imports` | `.nix` `.lua` `.zig` `.jl` `.swift` `.dart` `.m` `.mm` `.ps1` `.psm1` | Functions, types and top-level bindings of each language (see [Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and PowerShell](#nix-lua-zig-julia-swift-dart-objective-c-and-powershell)); an import written as a relative path resolves to that file, anything else to `external:<name>`; `.m` / `.mm` resolve `#import` / `#include` like C. No default code extension is left as a stub: an extension without a grammar is either a built-in extractor or a declared file-level extension (`.xml`) |

`calls` edges are syntactic, name-based matching against a fixed pair of AST node
names — not a semantic call graph, and currently only triggers for the four
languages above whose grammars happen to use those exact node names. A language
server's `callHierarchy` (opt-in LSP mode) is the only genuinely semantic
cross-file call graph Graphos can produce, for any language with a server.

## Adding a language without patching Graphos

Any extension can be bound in `graphos.yaml` instead of the compiled-in table:

```yaml
extractors:
  ".pl":
    mode: command
    command: ["my-perl-extractor", "{file}"]   # argv, no shell; {files} for batch
    batch: false
    timeout: 60
  ".php":
    mode: tree-sitter
    grammar_path: ~/.local/lib/tree-sitter-php.so   # ABI 9-11
    queries: ~/.config/graphos/queries/php/         # optional .scm dir

resolve:
  ".java": { kind: package, roots: ["src/main/java"] }
  ".py": { kind: package, roots: ["libs/core", "libs/extras"] }   # replaces root discovery
```

A command extractor prints graph.json-shaped `nodes` and `edges`; Graphos
validates every record, prefixes ids per file, records a per-file error on
failure, and stub-extracts that file without aborting the run. Runtime grammar
and command paths are fingerprinted, so a replaced `.so`, an edited query, or a
changed command invalidates the cache. Command extractors honour
ignore/sensitive filtering and the `allow_command_extractors` gate.

## Python source roots

A Python import resolves under a *source root*, a directory under which
top-level packages live. With no `resolve` entry for `.py`, the roots are
discovered from the corpus, once per build:

- every directory holding a `pyproject.toml`, a `setup.py` or a `setup.cfg`,
  and its `src` child (the `src` layout);
- the parent of the top of every chain of `__init__.py` directories, unless it
  is a namespace package inside such a project directory;
- for a file in a directory that is no package (a script), that directory,
  for that file only.

Every root is tried for every module, nearest first, so a namespace package
spread over several distributions (`libs/*/langgraph/…`) resolves without
configuration. `from a.b import c` points at the submodule `a/b/c.py` when it
exists and at the package `a/b/__init__.py` otherwise; re-exports are not
followed. Relative imports resolve from the package of the importing file. An
import whose top-level name no root holds becomes `external:<name>`; one whose
name a root holds but whose module no root has (`import mypkg.missing` with no
`mypkg/__init__.py`, a relative import above the top) is counted as unresolved
and creates nothing. The build prints the roots and the counts:

```text
[resolve] python source roots (discovered): libs/checkpoint, libs/langgraph, …
[resolve] python imports: 819 to repository files, 1259 to external modules, 0 unresolved
```

Each `imports` edge carries `sites` (how many import statements reach that
target) and `deferred` (true when every one of them is in a function body or
under `if TYPE_CHECKING:`). `resolve: { ".py": { kind: package, roots } }`
replaces discovery with the roots listed, relative to the input directory, in
that order. A change of roots or of their top-level packages re-extracts the
Python files on the next build.

A root offers the names of the Python files below it: a directory with no
Python file (`json/` holding data) offers nothing. The importing file's own
project offers its modules and packages; another project offers only its
packages, so `b/utils.py` never answers `import utils` from `a/`. A
standard-library name (`logging`, `json`, `html`, …) is always
`external:<name>`, unless the directory of the importing script holds it or
the importing file's own project has a package of that name (a Django app
called `calendar`).

Two limits, shared with Go, Rust and Ruby: the target file is found on disk,
so a module below an ignored directory can still be a target; and a cached
importer keeps its edges when a module deeper in a package appears or
disappears, until the importer itself changes. Watch mode resolves changed
files against the roots the last full build saved.

## Extensionless scripts (shebang)

A file with no extension is detected when its first line is a shebang naming a
known interpreter, directly (`#!/bin/bash`) or through `env`
(`#!/usr/bin/env bash`, `#!/usr/bin/env -S bash -e`; the values of `env -u`,
`-C`, `-P`, `--unset` and `--chdir` are skipped). The interpreter's base
name, trailing version digits removed, selects the extractor of an extension:

| Interpreter | Extracted as |
|---|---|
| `sh` `bash` `zsh` `dash` `ksh` | `.sh` (shell) |
| `python` `python2` `python3` (`python3.12`, …) | `.py` |
| `node` `nodejs` | `.js` |
| `ruby` | `.rb` |
| `perl` | `.pl` |

An `extractors` entry for that extension applies to the script too. Any other
extensionless file (`LICENSE`, `Makefile`, a `#!/usr/bin/env fish` script) is
not detected. A file with an extension is never read for a shebang: `run.py`
starting with `#!/bin/sh` is Python. Ignore rules and the
generated/vendored/minified classification apply as to any file. Only the
first 512 bytes of an extensionless file are read for this. The node ids of
such a script are keyed on its name followed by a dot (`bin/tool.`), so
`bin/tool` and a `bin/tool.py` next to it do not share ids.

## Shell sources

`source PATH` and `. PATH` (with or without the `\.` alias-bypass) give one
`imports` edge from the script's module node when the path is static: a
literal word or a quoted string without expansion. The path resolves, first
hit winning, against the script's directory, then the repository root; a hit
inside the repository targets that file's module node, anything else
`external:<path>` (counted as unresolved). Three script-directory idioms are
read as the script's own directory, and resolve there only:
`"$(dirname "$0")/lib.sh"`, `"${BASH_SOURCE%/*}/lib.sh"` and
`"$(dirname "${BASH_SOURCE[0]}")/lib.sh"`. A path with any other expansion,
command substitution or glob (`. "$NVM_DIR/nvm.sh"`) gives no edge. The build
prints the counts:

```text
[resolve] shell sources: 466 to repository files, 0 unresolved
```

A command naming a function the script does not define, in a script that
sources repository files, ends on that function when exactly one of the
sourced files defines it (the cross-file call pass); a function defined in the
script itself wins over a sourced one. Node ids of `.sh`/`.bash`/`.zsh` files
include the extension, so `install.sh` and an `install` wrapper in one
directory do not collide. A script's cache entry carries the corpus file list,
so adding or removing a file re-extracts the shell scripts. Watch mode does
not cache shell scripts and does not re-extract the scripts that source a file
when that file appears or disappears; the next full build does.

Known limits: the vendored grammar (ABI 11) still parses some constructs of
very large scripts as `ERROR`, and the functions inside are lost. On nvm's
`nvm.sh`, 14 of 149 functions are missing, among them `nvm` itself and
`nvm_version`; the first error is the case pattern `--only=*' '*)`. zsh-only
syntax parses to `ERROR` subtrees. A first-column backslash is blanked before
parsing only for the alias-bypass idiom (`\.`, `\command`), a grammar
workaround that leaves escapes inside strings alone.

## Terraform and HCL

`.tf`, `.tfvars` and `.hcl` files are parsed with a vendored `tree-sitter-hcl`
(language id `terraform` for `.tf` / `.tfvars`, `hcl` for `.hcl`). Each file
has a module node; at `function` (default) and `fine` granularity its
top-level blocks are nodes contained in it:

| Block | Label | Kind |
|---|---|---|
| `resource "T" "N"` | `T.N` | `Resource` |
| `data "T" "N"` | `data.T.N` | `DataSource` |
| `variable "N"` | `var.N` | `Variable` |
| `output "N"` | `output.N` | `Output` |
| each attribute `N` of a `locals` block | `local.N` | `Local` |
| `module "N"` | `module.N` | `ModuleCall` |
| `provider "P"` | `provider.P`, or `provider.P.A` with `alias = "A"` | `Provider` |
| `terraform`, `moved`, `check "x"`, any other block | block type and labels joined by `.` | `Block` |

Nested blocks (`lifecycle`, `ingress`, `dynamic`, `validation`) are not
nodes. A `.tfvars` file gives one `VariableValue` node `var.N` per top-level
attribute; an `.hcl` file gives its top-level blocks as `Block` nodes
(`include.root`, `terraform`) and nothing else: Terragrunt `include` /
`dependency` semantics are not interpreted. A `.tf.json` file is JSON, not
Terraform. Node ids of these files include the extension, so `main.tf`,
`main.tfvars` and `main.hcl` in one directory do not collide. `.terraform/`
directories (downloaded modules, provider plugins) are ignored at any depth.
The generated `.terraform.lock.hcl` is still detected, like `package-lock.json`:
its `provider "registry.terraform.io/…"` entries are `Block` nodes; list it in
`.graphosignore` to drop it.

**Module sources.** A `module` block whose `source` is a string starting with
`./` or `../` resolves against the declaring file's directory. When that
directory, inside the repository, holds `.tf` files, the declaring file's
module node gets one `imports` edge to each of them, with weight `1/n` and
`extra.module_files = n` (as Go packages do); several `module` blocks reaching
the same directory share those edges (`extra.sites`). A local source naming no
such directory, and every registry, Git, HTTP or S3 source, targets an
`external:<source>` node, the source kept verbatim (`?ref=` and `//subdir`
included); the node of an unresolved local source is keyed on the directory it
names, so `../shared` written in two directories gives two nodes. An interpolated source gives no edge. Only `.tf` files resolve
module sources. The build prints the counts:

```text
[resolve] terraform module sources: 43 to repository directories, 4 external, 0 unresolved
```

**References.** A traversal in a block's expressions (`aws_vpc.this.id`,
`aws_subnet.a[*].id`, `var.cidr`, `local.len`, `module.vpc.vpc_id`,
`data.aws_region.current.name`, also inside `"${…}"`) gives one `references`
edge from the block's node to the block it names, when a `.tf` file of the
same directory declares it; repeated references give one edge. A `.tfvars`
assignment references the `variable` it sets. `each`, `count`, `path`, `self`
and `terraform` give no edge, nor does a reference to a block of another
directory (a module's outputs are reached through its `module.N` node). When an
override file (`override.tf`, `*_override.tf`) redeclares a block, the edge
goes to the original declaration; an address declared twice outside override
files gives no edge. The candidate addresses are kept on the node as
`extra.tf_references`; they are syntactic, so a `for` or `dynamic` iterator
(`ingress.value`) or a provider alias (`aws.west`) can appear there and
resolves to nothing. The edges are recomputed on every build, watch mode
included, from the addresses of every file, so a declaration added to or
removed from a sibling file moves them. The build prints their count:

```text
Terraform references: 2412 edge(s) within module directories
```

Expressions are not evaluated: `count` / `for_each` expansion, workspaces and
state are out of scope, and remote modules are never downloaded. A `.tf`
file's cache entry carries the corpus file list, so adding or removing a file
re-extracts the `.tf` files; watch mode does not cache them and does not
re-extract a module caller when a `.tf` file appears in or disappears from the
module directory; the next full build does.

**Parse errors.** The vendored grammar accepts identifiers in Latin-1 / Latin
Extended-A only (see `vendor/README.md`); any other letter (`名前 = "x"` in a
`locals` block) is a parse error, and the grammar's error recovery glues the
broken block onto the block that follows it. When the error is followed, on a
new line, by a block type and well-formed labels, that following block is kept
(its node, its references, its line); the broken block itself is lost, here
the whole `locals` block. A block whose header holds any other error yields no
node, never a label made of error text. Each file with errors carries
`extra.hcl_parse_errors` (the number of `ERROR` nodes) on its module node, and
the build warns:

```text
[extract] hcl: 1 file(s) with parse errors (2 ERROR node(s), extra.hcl_parse_errors on their module node); blocks inside them may be missing
```

On terraform-aws-modules/terraform-aws-vpc and on the 1,738 `.tf` files of the
grammar's own example corpus no file has a parse error.

## Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and PowerShell

Each language has a compiled-in grammar (vendored at ABI 11, see
`vendor/README.md`). What becomes a node at the default `function`
granularity:

| Language | Extensions | Nodes | Imports |
|----------|-----------|-------|---------|
| Nix | `.nix` | `Variable` per binding of the top-level attribute set or `let` block (through the file's function header, `let … in`, `with`), `Function` when the value is a function, labelled with the attribute path (`inputs.nixpkgs.url`); nested attribute sets are values | `import ./x.nix` and `callPackage ./x.nix` resolve to the file, `import <nixpkgs>` to `external:nixpkgs` |
| Lua | `.lua` | `Function` per `function f`, `local function f`, `function M.f` / `M:f`, `M.f = function() end` and `{ f = function() end }` | `require "m"` / `require("m")` → `external:m` (no `package.path` lookup) |
| Zig | `.zig` | `Function` per `fn` and `test "name"` block; `Struct` / `Enum` / `Union` / `Type` (opaque, error set) for a container declaration, holding its functions; `Constant` / `Variable` for other `const` / `var` declarations | `@import("x.zig")` resolves to the file, `@import("std")` → `external:std` |
| Julia | `.jl` | `Module` per `module`; `Function` per `function f(…)` and `f(…) = …` (named by the callee: `Base.show`), `Macro`, `Struct`, `Type` (abstract / primitive), `Constant` | each module of `using` / `import` → `external:<module>`; `include("x.jl")` resolves to the file |
| Swift | `.swift` | `Class` (`class`, `actor`), `Struct`, `Enum`, `Impl` (`extension T`), `Interface` (`protocol`), `Type` (`typealias`), `Function` (`func`), `Constructor` (`init`), `Property` | `import M` → `external:M` |
| Dart | `.dart` | `Class`, `Mixin`, `Enum`, `Impl` (`extension`), `Type` (`typedef`), `Function` per function, method, getter and setter (its body included), `Constructor` (`A`, `A.named`, `factory A.f`), top-level `Constant` / `Variable` | `import` / `export` / `part` of a relative URI resolve to the file, `package:` / `dart:` URIs → `external:<uri>` |
| Objective-C | `.m` `.mm` | everything a C file gives, plus `Class` (`@interface`; a category is `Class(Category)`), `Impl` (`@implementation`), `Interface` (`@protocol`), `Method` named by its full selector (`greet:with:`), `Property` (`@property`) | `#import` / `#include` like [C/C++ include roots](#cc-include-roots); `@import M;` → `external:M` |
| PowerShell | `.ps1` `.psm1` | `Function` (`function`, `filter`), `Class` holding `Method` and `Property` nodes, `Enum` | `Import-Module` / `using module` of a path and dot-sourcing (`. "$PSScriptRoot\lib.ps1"`) resolve to the file, a module name → `external:<name>` |

Limits: the Julia, Swift and Objective-C grammars read identifiers in Latin
(and, for Julia, Greek) letters only, so an identifier in another script
parses as an `ERROR` subtree and the definition around it may be lost; Swift
emoji identifiers likewise. `.mm` (Objective-C++) is read with the
Objective-C grammar: its C++ constructs parse as `ERROR` subtrees without
hiding the rest of the file. Node ids are keyed on the file stem except for
`.m` / `.mm`, which keep the extension like C, so `Greeter.h` and
`Greeter.m` never share an id.

Imports of an absolute path (`import /etc/nixos/x.nix`, `. C:\Scripts\x.ps1`)
are never repository files: they point to `external:<path>`. A Nix
`import ./dir` reads `./dir/default.nix` when the build holds that file;
otherwise the path is taken as written (`import ../../etc/passwd` never
becomes `…/passwd/default.nix`). The `Import` node keeps the written path,
without redundant `.` segments (`import ././lib.nix` is labelled
`./lib.nix`). A relative import naming no file of the scanned tree leaves no
node (it is counted as unresolved, like a TypeScript one); a path above the
scan root, an ignored file or an asset keeps its own target node. Lua function expressions are not
nodes: `M.f = function() end` is the `Function` `M.f`, and a callback such as
`pcall(function() end)` gives no node.

### `.m`: Objective-C, MATLAB, Octave or Mercury

`.m` is also the extension of MATLAB, Octave and Mercury source. A `.m` file
in which no line starts with `@interface`, `@implementation`, `@protocol`,
`#import` or `#include` (a mention inside a comment does not count), and
whose first significant line (after a UTF-8 byte-order mark) starts with
`function`, `classdef`, a `%` comment, an Octave `#` / `##` / `#!` comment
or `:- module`, is not read as Objective-C: it gets its module node only,
with no symbol. A MATLAB script that starts with a statement
rather than a comment is still read as Objective-C, and its assignments can
show up as `Variable` nodes. In a MATLAB or Mercury repository, route `.m`
elsewhere in `graphos.yaml`, for example to a runtime grammar or a command
extractor:

```yaml
extractors:
  ".m":
    mode: command
    command: ["my-matlab-extractor", "{file}"]
```

## C/C++ include roots

An include is looked up, first hit winning: (1) for a quoted include
(`#include "x.h"`) only, in the directory of the including file; (2) in the
including file's nearest enclosing `include/` directories, walking up its
ancestors, so a library's own headers win; (3) in the repository root and its
`src/` directory; (4) in the other `include/` directories of the corpus —
when two or more of them hold the path, the include is counted as ambiguous
and points to `external:<path>` instead of a guessed file. The directories
are discovered from the detected files — no `compile_commands.json`, CMake or
Makefile is read. The edge targets the module node of the file found. An
include that resolves nowhere targets `external:<path>` (`external:stdio.h`,
`external:vector`, a node id of its own, never merged with a Python module of
the same name); a quoted one is also counted as unresolved. `#include CONFIG_HEADER` (a macro)
gives no edge. One edge per including file and target, with `sites` in its
metadata; the build prints the counts:

```text
[resolve] c/c++ includes: 412 to repository files, 96 to external headers, 3 unresolved, 0 ambiguous
```

Adding or removing a C/C++ file re-extracts the C/C++ files on the next
build, since their includes may now resolve elsewhere; watch mode drops the
headers deleted since the last full build. Node ids of C/C++ files include
the extension, so `foo.c` and `foo.h` in one directory never share an id.

## Non-code

| Type | Extensions | What actually happens |
|------|-----------|------------|
| Docs | `.md` `.txt` `.rst` `.adoc` `.org` | Structural parsing — headers, `#tags`, `[[wikilinks]]`. Code↔doc links are deterministic (co-location, symbol mentions, path references) — **no LLM is involved**. |
| Office | `.docx` `.pptx` `.xlsx` `.doc` `.ppt` | Converted to markdown in memory and extracted with the document parser: the file node's `doc_body` holds the converted text, `.docx` heading styles become `Header` nodes, each `.pptx` slide becomes a `Slide N` header and each `.xlsx` sheet a `Sheet N` header with its cells as a table. Every node keeps the office file's path. A file that fails to convert (not a valid archive, or an archive entry above 50 MiB uncompressed) or converts to nothing stays one stub node with a warning. `.xlsx` text cells are read from the shared-string table and inline strings; slides and sheets keep their numeric order. `.doc`/`.ppt` produce only a placeholder text — convert them to `.docx`/`.pptx`. |
| Papers | `.pdf` | Text extraction via `pdftotext` (poppler) plus regex-based structure heuristics (titles, numbered sections). Three granularity modes: `small` (titles only), `medium` (+ sections, default), `large` (+ paragraphs). No citation parsing. |
| Images | `.png` `.jpg` `.jpeg` `.webp` `.gif` | Real LLM vision analysis — **disabled by default**; set `vision.enabled: true` and point it at an OpenAI-compatible vision endpoint. |

There is no audio/video transcription today, despite what older copies of the
README claimed — don't configure for it.

## Related

- [Architecture](../explanation/architecture.md) — extractor adapters and the
  tree-sitter/LSP split.
- [Workflow 16 — agent scaffolding](../workflows/16-agent-scaffolding.md) —
  generating a starter configuration.
