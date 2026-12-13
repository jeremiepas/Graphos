# import-resolution Specification

## Purpose
Give every source module one canonical node and resolve import targets to it, so files are connected across the corpus and stub edges carry the right relation.

## Requirements

### Requirement: Canonical module node identity

Haskell stub extraction (PRD §3.2 extract stage) MUST assign module nodes and import-target nodes a canonical node ID derived from the module name, such that an `import X` edge in any file resolves to the same node as the module node produced for the file that declares `module X`. The `Main` module SHALL be exempt and keep a directory-scoped ID to avoid collisions between distinct executables.

#### Scenario: Import edge reaches the imported module node

- **WHEN** file A declares `module Graphos.Domain.Config` and file B in a different directory contains `import Graphos.Domain.Config`
- **THEN** the built graph contains exactly one node for `Graphos.Domain.Config`, and B's module node has an `imports` edge whose target is that node

#### Scenario: Main modules do not merge

- **WHEN** two files in different directories both declare `module Main`
- **THEN** the built graph contains two distinct `Main` nodes

### Requirement: Cross-file connectivity

The built graph for a multi-module codebase MUST contain `imports` edges whose source and target nodes originate from different source files (PRD §3.3 build stage), **for every extraction path that produces `Import` nodes — the Haskell stub extractor and all tree-sitter grammars alike**. The graph SHALL NOT consist solely of per-file islands. An extraction path that emits a node of kind `Import` without also emitting a corresponding `imports` edge is non-conforming.

#### Scenario: Repository-scale connectivity (Haskell)

- **WHEN** the full pipeline runs on the Graphos repository itself
- **THEN** `graph.json` contains at least one `imports` edge whose source and target have different `source_file` values, and the number of connected components is strictly less than the number of source files

#### Scenario: Repository-scale connectivity (TypeScript)

- **WHEN** the full pipeline runs on a TypeScript repository of at least 1,000 source files
  (e.g. `typescipt-repository`, 1,291 files under `./src`)
- **THEN** `graph.json` contains `imports` edges whose source and target have different
  `source_file` values, and the number of connected components is strictly less than the
  number of source files

#### Scenario: No orphan import nodes

- **WHEN** the built graph contains a node whose `kind` is `Import`
- **THEN** the graph also contains an `imports` edge originating from that node's enclosing
  file/module node

### Requirement: Relation semantics for stub edges

Stub extraction MUST emit `imports` edges only for targets parsed from import declarations, and `contains` edges for module-to-declaration relationships. Declarations SHALL NOT appear as targets of `imports` edges.

#### Scenario: Declarations are contained, not imported

- **WHEN** a Haskell file with one import and one top-level function is stub-extracted
- **THEN** the extraction has exactly one `imports` edge (module → imported module) and one `contains` edge (module → function), verifiable by `cabal test`

### Requirement: Import specifier extraction for tree-sitter grammars

Tree-sitter extraction SHALL parse the module specifier from every import-like declaration
(`import_declaration`, `import_statement`, `import_from_statement`, `use_declaration`) from the
declaration's string-literal child and retain it verbatim, independently of any label truncation
applied for display. The specifier SHALL be available to edge construction as structured data,
not recovered by searching the node text for `from ` (PRD §3.2). A node that is not an import-like
declaration SHALL never yield a specifier, whatever its text contains.

#### Scenario: Single-line TypeScript import

- **WHEN** a `.ts` file contains `import { ok } from '../../types/result.js';`
- **THEN** extraction yields an import declaration whose specifier is exactly
  `../../types/result.js`

#### Scenario: Multi-line import longer than the truncation budget

- **WHEN** a `.ts` file contains a multi-line `import { a, b, c, … } from '../x.js';` whose
  flattened text exceeds the extraction truncation budget
- **THEN** the extracted specifier is still exactly `../x.js`, even though the signature is
  truncated

#### Scenario: Package and builtin specifiers

- **WHEN** a file contains `import path from 'node:path';`, `import { parse } from 'yaml';` and
  `import x from '@scope/pkg/sub';`
- **THEN** the extracted specifiers are `node:path`, `yaml` and `@scope/pkg/sub` respectively

#### Scenario: Template literal containing "from " yields nothing

- **WHEN** a `.ts` file contains a template literal whose text includes
  `## Examples by kind (derived deterministically). … from ` inside a function body
- **THEN** no import edge and no external node is created for it, verifiable by `cabal test`
  on the converter

### Requirement: Canonical import target identity for path-based module systems

A relative specifier SHALL resolve to a canonical target identity shared with the node emitted
for the target file. For grammars whose module system is path-based (TypeScript, JavaScript,
Python relative imports), the specifier is resolved against the importing file's directory.
Resolution SHALL try, in order: the specifier with its `.js`/`.mjs`/`.cjs` extension rewritten to
the source extension, the specifier as-is, and `<specifier>/index.<ext>`. Because module node ids
are derived from the path alone (`extraction-quality`, "Node identity is derived from path, kind
and identifier"), the target id computed from the resolved path SHALL equal the id of the module
node emitted when that file is extracted, with no placeholder node left behind. Package and
builtin specifiers SHALL resolve to a canonical external module node identity. The target node
SHALL be materialized in the extraction, because `buildGraph` drops edges with unknown endpoints
(PRD §3.3 build stage).

#### Scenario: Relative import resolves to the imported file's node

- **WHEN** `./src/lib/project/config-loader.ts` contains
  `import type { ProjectConfig } from '../../domain/init/project-config.js';` and
  `./src/domain/init/project-config.ts` is also extracted
- **THEN** the graph contains an `imports` edge from the `config-loader.ts` module node to the
  `project-config.ts` module node

#### Scenario: Directory import resolves through index

- **WHEN** a file contains `import { x } from '../templates/index.js';` and
  `./src/templates/index.ts` exists in the extraction
- **THEN** the edge target is the node for `./src/templates/index.ts`

#### Scenario: Package import resolves to a single external node

- **WHEN** twelve different files import `zod`
- **THEN** the graph contains exactly one external module node for `zod` and twelve `imports`
  edges pointing to it

#### Scenario: Unresolvable specifier is counted, not fabricated

- **WHEN** a specifier cannot be resolved to any extracted file or package
- **THEN** no edge is emitted, and the extraction report records the unresolved specifier count

#### Scenario: Shortest path crosses files through imports

- **WHEN** the full pipeline runs on `example/ts-lsp-test` and `graphos path index.ts db.ts` is
  run
- **THEN** a path of `imports` hops is returned whose first node is the `index.ts` module node
  and whose last node is the `db.ts` module node, verifiable by `cabal test` as an integration
  scenario

#### Scenario: Placeholder targets do not survive the build

- **WHEN** the built graph for `example/ts-lsp-test` is inspected
- **THEN** no node has kind `External` with a `source_file` that is also the `source_file` of a
  `Module` node

### Requirement: Re-export declarations produce import edges

A re-export declaration SHALL produce an `imports` edge using the same resolution rules as an
import declaration. This covers `export { x } from './y.js'`, `export * from './y.js'` and
`export type { T } from './y.js'`. The edge SHALL carry a marker in `edgeExtra` distinguishing it
from a plain import, so consumers can filter barrel files.

#### Scenario: Barrel file connects to its members

- **WHEN** `./src/lib/project/index.ts` contains `export { loadProjectConfig } from
  './config-loader.js';` and two further re-exports from `./errors.js` and `./types.js`
- **THEN** the graph contains three `imports` edges from `index.ts` to those three files, each
  marked as a re-export in `edgeExtra`

#### Scenario: Plain imports are not marked as re-exports

- **WHEN** a file contains both `import { a } from './x.js'` and `export { b } from './y.js'`
- **THEN** only the edge to `./y.js` carries the re-export marker

### Requirement: Go, Rust and Ruby imports edges

Tree-sitter extraction of Go, Rust and Ruby files SHALL emit one `imports` edge per imported unit. The edge SHALL start at the file's module node and point at a placeholder node of kind `External`. The placeholder's `source_file` SHALL be the imported repository file when the import resolves inside the repository, and `external:<name>` otherwise. Specifiers that are not literal SHALL NOT produce a target, and neither SHALL specifiers that contain whitespace or interpolation.

#### Scenario: Go internal package import
- **WHEN** a Go file in module `example.com/shop` imports `m "example.com/shop/internal/model"`, and that package directory holds two non-test `.go` files
- **THEN** the file has one `imports` edge to each of the two files, each with weight 0.5, `extra.package_files = 2` and `extra.alias = "m"`, and no edge to a `_test.go` file

#### Scenario: Go stdlib import
- **WHEN** a Go file imports `"fmt"`
- **THEN** it has an `imports` edge to a placeholder whose `source_file` is `external:fmt`

#### Scenario: Rust paths across modules and crates
- **WHEN** a Rust file uses `super::Kind`, `crate::util::helper`, `crate::util::{self, fmt::*}` and `other_crate::model::Item`, where `other_crate` is a workspace path dependency
- **THEN** each path has an `imports` edge to the file of the deepest module it names: the parent module's file, `util.rs`, `util/fmt.rs`, and the other crate's `model` file

#### Scenario: Rust local item
- **WHEN** a Rust file uses `Color::*` and `Color` is an enum declared in the same file
- **THEN** no `imports` edge is emitted for that path

#### Scenario: Ruby requires
- **WHEN** a Ruby file calls `require_relative "../helpers/money"`, `require "shop/pricing"` (present as `lib/shop/pricing.rb`) and `require "json"`
- **THEN** it has `imports` edges to `app/helpers/money.rb`, `lib/shop/pricing.rb` and `external:json`, and a `require` with an interpolated string produces no edge

### Requirement: One Rust Import node per use occurrence

Every Rust `use_declaration` SHALL produce its own `Import` node. This applies when two declarations have the same text, and when the declaration sits inside a function body at `function` granularity.

#### Scenario: Repeated use
- **WHEN** `use crate::util::helper;` appears at module level and again inside `mod tests`
- **THEN** the extraction holds two `Import` nodes, one for each start line

#### Scenario: Use in a function body
- **WHEN** a function body contains `use crate::util::fmt::render;`
- **THEN** the extraction holds an `Import` node for it, and the function `contains` it

### Requirement: Java import resolution to source roots

The system SHALL resolve a Java import declaration `import a.b.C;` to the module node for `<source-root>/a/b/C.java` when that file is in the corpus. Candidate source roots SHALL be, at minimum, `src/main/java`, `src/test/java`, and any directory whose own relative path is an ancestor consistent with the package declaration of the imported file (or whose subtree contains the package path). Resolution SHALL occur in tree-sitter mode through the repository-context import resolver (Imports.hs), not through the quoted-specifier path used by TypeScript.

#### Scenario: Spring Petclinic-style Java import resolves
- **WHEN** the corpus contains `src/main/java/org/example/Foo.java` and another file contains `import org.example.Foo;`
- **THEN** the graph contains an `imports` edge from the importing file's module node to the `Foo` module node, with target `source_file` `src/main/java/org/example/Foo.java`

#### Scenario: Test source root is consulted
- **WHEN** an imported type exists only under `src/test/java`
- **THEN** resolution targets the corresponding test-root file rather than emitting an external node

#### Scenario: Missing target is not fabricated
- **WHEN** the resolved path does not exist in the corpus
- **THEN** no internal edge is emitted and the specifier is counted as unresolved (or emitted as an external node, consistent with Go/Rust/Ruby behavior)

### Requirement: Kotlin import resolution to JVM source roots

Kotlin is parsed by the Java grammar, so its `import a.b.C` declarations reach the same repository-context resolver. The system SHALL resolve a Kotlin import to `<source-root>/a/b/C.kt` when that file is in the corpus, and to `<source-root>/a/b/C.java` otherwise (Kotlin/Java interop). Candidate source roots SHALL include `src/main/kotlin`, `src/test/kotlin`, `src/main/java`, `src/test/java` and the package-path ancestors of the importing file.

#### Scenario: Kotlin import resolves to a Kotlin source file

- **WHEN** the corpus contains `src/main/kotlin/org/example/model/Cart.kt` and another Kotlin file contains `import org.example.model.Cart`
- **THEN** the graph contains an `imports` edge whose target `source_file` is `src/main/kotlin/org/example/model/Cart.kt`

#### Scenario: Kotlin import falls back to a Java source file

- **WHEN** an imported type exists only as `src/main/java/org/example/legacy/Ledger.java`
- **THEN** resolution targets that `.java` file rather than emitting an external node

### Requirement: New grammars participate in import edge policy

For each newly added grammar, the implementation SHALL ensure that any node of kind `Import` emitted during extraction is accompanied by an `imports` edge governed by either the quoted-specifier conversion path or a language-specific resolver in Imports.hs. An extraction path that emits `Import` nodes without corresponding `imports` edges is non-conforming, per the existing cross-file connectivity requirement.

#### Scenario: No orphan import nodes for new grammars
- **WHEN** a PHP, Kotlin, Perl, or C# file with imports is extracted
- **THEN** every emitted `Import` node's enclosing file has at least one `imports` edge, or no `Import` nodes are emitted at all
"

### Requirement: An import edge is not shadowed by another relation on the same pair

The graph keeps one edge per `(source, target)` pair. When several extracted edges share a pair,
the system SHALL keep the most structural relation, in this order: `contains`, `imports`,
`extends`, `implements`, `calls`, `references`, `tests`, `maps`, `documents`, the spec relations
(`refines`, `satisfies`, `constrains`, `conflicts_with`, `supersedes`), then `depends_on` and
`inferred`; between edges of the same relation, the larger edge id. A module's `imports` edge is
therefore never replaced by a `calls` edge bound through the same import, so a chain of relative
imports stays a path of `imports` hops (`lean/ReviewGraph.lean`, `chain_lifts`).

#### Scenario: top-level call through an import
- **WHEN** `index.ts` imports `dbGetById` from `./db` and calls it at top level, so the module node of `index.ts` has both an `imports` and a `calls` edge to the module node of `db.ts`
- **THEN** the graph keeps the `imports` edge, and `graphos path index.ts db.ts` returns a path of `imports` hops

### Requirement: Declarative resolve configuration

Graphos SHALL support top-level resolve: mapping extensions to built-in resolver
kinds (package, psr4, module-path, path-prefix) with roots or source-of-truth
file, replacing hardcoded per-language handling.

#### Scenario: Java package resolution from config

- **WHEN** build uses resolve: { ".java": { kind: package, roots: ["src/main/java"] } }
  and imports com.example.Foo
- **THEN** imports edge targets src/main/java/com/example/Foo.java when present

### Requirement: Unknown resolver kind fails fast

Graphos SHALL fail config loading on unknown kind, naming extension and kind.

#### Scenario: Unknown kind rejected

- **WHEN** config contains resolve: { ".x": { kind: frobnicate } }
- **THEN** config loading fails naming .x and frobnicate

### Requirement: Resolution precedence

A config resolve: entry SHALL override a built-in resolver for the same extension with a warning
naming the extension and the overridden resolver.

#### Scenario: Config overrides built-in resolver

- **WHEN** user provides resolve entry for extension with built-in resolution
- **THEN** config resolver used and warning logged

### Requirement: Corpus-aware import target resolution

After extraction and before graph build, the system SHALL resolve every
`imports` target that per-file resolution left as an extension-less path, a
directory, or an `external:` specifier, against the set of extracted file paths
of the corpus. Per-file resolution is `resolveImport`, plus the canonical
target identity of `usable-graph-for-code-review`, which rewrites `.js` to the
source extension and resolves `/index`. These rules run after it, as built-in
resolvers of the `resolve:` framework of `avi-1766-custom-extractors`, so a
`resolve:` entry for the same extension overrides them. Java imports are out of
scope here: `avi-1765` resolves them through source roots. The system SHALL
apply, in order:

1. **Extension-less and directory targets.** `p` resolves to `p` itself, then
   to `p.<ext>` for the extensions of the TS/JS family
   (`.ts .tsx .js .jsx .mjs .cjs .mts .cts .vue .svelte`), then to
   `p/index.<ext>`; the first existing file wins, as in TypeScript's own
   lookup. A code extension already on `p` that names no corpus file is
   dropped first, so `./x.js` reaches `x.js` in a JavaScript project.
2. **Root aliases.** `@/x`, `~/x` and `#/x` resolve by stripping the alias
   root, then by a unique path-suffix match of `x`; `$lib/x` matches the
   suffix `lib/x`. An explicit code extension in `x` is ignored for matching.
3. **tsconfig / jsconfig `paths`.** When a `tsconfig.json` or `jsconfig.json`
   with `compilerOptions.paths` is in the corpus, a specifier matching one of
   its patterns resolves through the mapped location, relative to its
   `baseUrl`, using the nearest config enclosing the importing file
   (`extends` is not followed). Otherwise a specifier containing `/` resolves
   by a unique path-suffix match.

Only imports from files of the TS/JS family are considered. A suffix match
(rules 2–3) SHALL resolve only when exactly one corpus file matches. A target
with no match, or several suffix matches, SHALL stay unchanged, except a
relative one. Rule 1 SHALL ignore a bundler query suffix (`./w?worker`,
`./a.svg?raw`), SHALL also try `p.d.ts` and `p/index.d.ts`, and SHALL resolve
a path naming a corpus file that has no module node (`.json`, `.yaml`, `.md`)
to that file's document or file node. A relative import (`./x`, `../x`, from
a `.ts`, `.js`, `.svelte`, `.vue` or other TS/JS-family file, including a
component's `<script>` block) whose path then names no corpus file, in a
directory that holds files of the corpus, is unresolved: its `imports` edge,
the `calls` edges and pending call records bound to it are removed, no
`Module` node SHALL stand for the missing file, and the full and watch build
logs SHALL count such imports. A relative path leaving the scanned tree, or in
a directory holding no file of the corpus (an ignored or generated
directory), SHALL keep its placeholder. In watch mode, when a file is
created, every TS/JS-family file with a relative import naming it SHALL be
extracted again, so the import resolves as in a full build. Scoped
package specifiers (`@scope/name`) that match no `paths` pattern, `node:`
builtins and bare package names SHALL stay `external:`. Every edge into a
resolved placeholder is rewritten (`calls` edges bound to an import too), and
a resolved edge SHALL keep its `EdgeId`. An `External` node, or a placeholder
`Module` node of an unresolved path, left with no edge SHALL be dropped.
Resolution SHALL read only paths and configuration files of the corpus, and
SHALL execute nothing. (PRD §3.2, §3.3)

#### Scenario: extension-less relative import
- **WHEN** `src/app/a.ts` imports `./b` and `src/app/b.ts` exists
- **THEN** the `imports` edge targets the module node of `src/app/b.ts`, not an `External` node

#### Scenario: Next.js root alias
- **WHEN** `app/page.tsx` imports `@/lib/utils` and the corpus has exactly one `lib/utils.ts`
- **THEN** the edge targets `lib/utils.ts`; and a scoped package `@remix-run/react` stays `external:@remix-run/react`

#### Scenario: SvelteKit `$lib` with an extension
- **WHEN** `src/routes/+page.js` imports `$lib/api.js` and `src/lib/api.js` exists
- **THEN** the edge targets `src/lib/api.js`

#### Scenario: Angular tsconfig paths
- **WHEN** `tsconfig.json` maps `app/*` to `src/main/webapp/app/*` and a file imports `app/config/error.constants`
- **THEN** the edge targets `src/main/webapp/app/config/error.constants.ts`

#### Scenario: ambiguous suffix stays external
- **WHEN** a specifier `utils` would match both `src/a/utils.ts` and `src/b/utils.ts`
- **THEN** the target is left unchanged

#### Scenario: measured corpus baseline
- **WHEN** the pipeline builds `taxonomy` (Next.js, `@/` aliases) and `jhipster-sample-app` (tsconfig `app/*`) from `dataset-discovery`
- **THEN** taxonomy has at least 100 files joined by file-to-file `imports` edges (0 before this change) and jhipster gains at least 200 internal `imports` edges

#### Scenario: missing relative import from a TypeScript file
- **WHEN** `src/main.ts` imports `./z` and `./y`, `src/y.ts` exists and no corpus file matches `src/z`
- **THEN** `src/main.ts` has one `imports` edge, to the module node of `src/y.ts`; no `Module` node has the source file `src/z`; and the build log counts one unresolved relative import

#### Scenario: missing relative import from a Svelte component
- **WHEN** `src/App.svelte` has `<script lang="ts">` importing `x` from `./x` and `y` from `./y`, `src/y.ts` exists and no corpus file matches `src/x`
- **THEN** the component has one `imports` edge, to the module node of `src/y.ts`, and no `Module` node has the source file `src/x`, exactly as for the same imports in a `.ts` file

#### Scenario: call through a missing relative import
- **WHEN** `src/a.ts` imports `m` from `./missing`, calls `m(b)`, and no corpus file matches `src/missing`
- **THEN** the extraction has no edge and no pending call record whose target is a node absent from it

#### Scenario: declaration file, query suffix and data file
- **WHEN** `src/a.ts` imports `./types` (with `src/types.d.ts`), `./w?worker` (with `src/w.ts`) and `./data.json` (with `src/data.json`)
- **THEN** the three imports end on the module nodes of `types.d.ts` and `w.ts` and on the document node of `data.json`, and none is counted as unresolved

#### Scenario: path outside the scanned tree or in a directory without corpus files
- **WHEN** `src/app/a.ts` imports `../../../shared/x` and `./generated/api`, and no corpus file lies in those directories
- **THEN** both imports keep their edge to a placeholder, and none is counted as unresolved

#### Scenario: watch mode heals an import once its file appears
- **WHEN** `src/a.ts` imports `m` from `./missing` and calls it, the graph was built while `src/missing.ts` did not exist, and the watcher then sees `src/missing.ts` created
- **THEN** `src/a.ts` is extracted again with it, and the graph has the `imports` edge from `a.ts` to `missing.ts` and the `calls` edge from `run` to `m`, as a full build gives

### Requirement: Declared module nodes win over import-target placeholders

An importer emits a placeholder node for its import target under the id of the
target file's module node, with no line span. When per-file extractions are
merged, a node with a line span SHALL win over a line-less node of the same id,
whatever the merge order. Otherwise the left operand wins, so for consistent
extractions (equal nodes on shared ids) the merge is the plain union.

#### Scenario: placeholder merged first
- **WHEN** `src/cli/commands/x.ts` imports `../banner.js` and its extraction is merged before that of `src/cli/banner.ts`
- **THEN** the merged node `…_banner_Module:banner.ts` is the declared module node of `banner.ts` (line span present), not the placeholder

### Requirement: Python import sites

Tree-sitter extraction (PRD §3.2 extract stage) SHALL read every `import_statement` and
`import_from_statement` of a Python file into an import site, wherever the statement stands in the
file: at module level, in a function or class body, in a `try` block and under
`if TYPE_CHECKING:`. A site SHALL carry the dotted module name (empty for `from . import x`), the
number of leading dots, the imported names without their aliases, whether the import is a star
import, and its 1-based line. A string that merely contains the word `import` SHALL yield no site.

#### Scenario: Plain and aliased imports

- **WHEN** a file contains `import os`, `import a.b.c as abc` and `from a.b import c as d, e`
- **THEN** three sites are read: module `os` with no name, module `a.b.c` with no name, and module
  `a.b` with the names `c` and `e`

#### Scenario: Relative imports keep their level

- **WHEN** a file contains `from . import x`, `from .. import y` and `from ..pkg.mod import z`
- **THEN** the sites have levels 1, 2 and 2, modules empty, empty and `pkg.mod`, and names `x`, `y`
  and `z`

#### Scenario: Imports inside a function and under TYPE_CHECKING

- **WHEN** a file imports `a.b` at module level, `c.d` inside a function body and `e.f` under
  `if TYPE_CHECKING:`
- **THEN** three sites are read, one for each

#### Scenario: A docstring that mentions an import

- **WHEN** a docstring contains the text `from langgraph.graph import StateGraph`
- **THEN** no site is read for it

### Requirement: Python source roots

The resolver SHALL resolve Python modules against an ordered list of source roots, each a directory
under which top-level packages live. When `resolve` holds an entry for `.py` of kind `package`, its
`roots` SHALL be the list, in the order written, and nothing SHALL be discovered. Otherwise the
list SHALL be discovered from the files of the corpus, in this order: every directory that holds a
`pyproject.toml`, a `setup.py` or a `setup.cfg`, and its `src` child directory when that exists;
then, for every Python file, the parent of the topmost directory of its unbroken chain of
directories that hold an `__init__.py`, unless that parent is a namespace package of a root of the
first kind (a directory reached from that root through directories named like Python identifiers
only). For one importing file, discovered roots SHALL be tried nearest first: a root that is an
ancestor of the file before the others, deeper ancestors first, the rest in ascending path order.
When the directory of the importing file is no package (it holds no `__init__.py` and no root
reaches it as a namespace package), that directory SHALL be tried first, for that file only, as
the first entry of `sys.path` of a script. The first root that holds the module SHALL win.

#### Scenario: A project file marks a root

- **WHEN** `libs/checkpoint/pyproject.toml` exists and `libs/checkpoint/langgraph/checkpoint/base/__init__.py`
  is extracted
- **THEN** `libs/checkpoint` is a source root

#### Scenario: A src layout

- **WHEN** `pyproject.toml` and `src/app/__init__.py` exist at the root of the corpus
- **THEN** both the corpus root and `src` are source roots, and `import app` resolves to
  `src/app/__init__.py`

#### Scenario: A package chain with no project file

- **WHEN** `tools/pkg/__init__.py` and `tools/pkg/sub/mod.py` exist, `tools/pkg/sub/__init__.py`
  exists, and no project file exists
- **THEN** `tools` is a source root

#### Scenario: A namespace package inside a project root adds no root

- **WHEN** `libs/langgraph/pyproject.toml` and `libs/langgraph/langgraph/pregel/__init__.py` exist,
  `libs/langgraph/langgraph` holds no `__init__.py`, and `libs/langgraph/langgraph/types.py` exists
- **THEN** `libs/langgraph/langgraph` is not a source root, and `import types` in
  `libs/langgraph/langgraph/pregel/_algo.py` resolves to `external:types`

#### Scenario: A directory of scripts

- **WHEN** `one.py` and `two.py` are the only files of a directory with no project file and no
  `__init__.py`, and `two.py` contains `from one import b`
- **THEN** the graph holds an `imports` edge from `two.py` to `one.py`

#### Scenario: Configured roots replace discovery

- **WHEN** the configuration holds `resolve: { ".py": { kind: package, roots: ["libs/core"] } }`
- **THEN** `libs/core` is the only source root, whatever project files the corpus holds

### Requirement: Python absolute import resolution

An absolute import (no leading dot) SHALL resolve, under the first source root that holds it, to
the file `a/b/c.py` or, when that is a directory with an `__init__.py`, to `a/b/c/__init__.py`.
`import a.b.c` SHALL resolve to the file of `a.b.c`, or to the file of the longest prefix of the
dotted name that a root holds when `a.b.c` itself is not a file of the repository. For
`from a.b import c`, each imported name SHALL resolve to the file of the submodule `a.b.c` when one
exists, and to the file of `a.b` otherwise. A star import SHALL resolve to the file of the module.
The target of the `imports` edge SHALL be the module node of the resolved file, the same node the
extraction of that file emits (`extraction-quality`, node identity derived from path), so that no
placeholder survives the build.

#### Scenario: A module file

- **WHEN** `libs/langgraph` is a source root, `libs/langgraph/langgraph/pregel/_algo.py` contains
  `from langgraph.channels.base import BaseChannel` and `libs/langgraph/langgraph/channels/base.py`
  is extracted
- **THEN** the graph holds an `imports` edge from the module node of `_algo.py` to the module node
  of `channels/base.py`

#### Scenario: A package resolves to its __init__

- **WHEN** a file contains `import langgraph.pregel` and `libs/langgraph/langgraph/pregel/__init__.py`
  is extracted
- **THEN** the edge target is the module node of `langgraph/pregel/__init__.py`

#### Scenario: A name that is a submodule

- **WHEN** a file contains `from langgraph.channels import base, topic`, and `base.py` and
  `topic.py` exist in `langgraph/channels/`
- **THEN** the file has one `imports` edge to `channels/base.py` and one to `channels/topic.py`, and
  none to `channels/__init__.py`

#### Scenario: A name that is defined in the package

- **WHEN** a file contains `from langgraph.channels import LastValue` and no file
  `langgraph/channels/LastValue.py` exists
- **THEN** the file has one `imports` edge to `langgraph/channels/__init__.py`

#### Scenario: Several sites, one edge

- **WHEN** a file imports from `langgraph.types` at module level and again inside two functions
- **THEN** the graph holds exactly one `imports` edge from that file to `langgraph/types.py`, and its
  metadata says three sites

### Requirement: Python relative import resolution

A relative import SHALL resolve against the package of the importing file: one leading dot is the
directory of the file, each further dot one directory up. The dotted module, when present, is
resolved below that directory, and the imported names are resolved as for an absolute import. A
relative import that climbs above every source root SHALL NOT resolve: it is counted as unresolved
and no edge and no node is created for it.

#### Scenario: A sibling module

- **WHEN** `pkg/a.py` contains `from . import b` and `pkg/b.py` is extracted
- **THEN** the graph holds an `imports` edge from `pkg/a.py` to `pkg/b.py`

#### Scenario: A module of the parent package

- **WHEN** `pkg/sub/a.py` contains `from ..util import helper` and `pkg/util.py` is extracted
- **THEN** the graph holds an `imports` edge from `pkg/sub/a.py` to `pkg/util.py`

#### Scenario: A name of the package itself

- **WHEN** `pkg/a.py` contains `from . import VERSION` and no `pkg/VERSION.py` exists
- **THEN** the edge target is `pkg/__init__.py`

#### Scenario: Above the top

- **WHEN** `pkg/a.py`, whose source root is the parent of `pkg`, contains `from ... import x`
- **THEN** no edge and no node is created, and the build counts one unresolved import

### Requirement: Python namespace packages across roots

A top-level package MAY be spread over several source roots with no `__init__.py` at its top. The
resolver SHALL try every source root for every module, so that a module resolves to the root that
holds its file, whichever root holds the importing file.

#### Scenario: One package name, two distributions

- **WHEN** `libs/langgraph` and `libs/checkpoint` are source roots,
  `libs/langgraph/langgraph/pregel/_algo.py` contains
  `from langgraph.checkpoint.base import Checkpoint`, and the only file for that module is
  `libs/checkpoint/langgraph/checkpoint/base/__init__.py`
- **THEN** the graph holds an `imports` edge from `_algo.py` to that `__init__.py`

### Requirement: Python external modules

An absolute import whose first name no source root holds SHALL resolve to one external module node
per first name (`external:<name>`), shared by every importing file, as for the other languages. An
absolute import whose first name a root holds but whose dotted name no root holds, not even by a
prefix, SHALL be counted as unresolved and SHALL create nothing.

A root holds a first name when a Python file of the corpus lies below it under that name: a module
file `<name>.py` or a package directory `<name>/`; a directory with no Python file holds nothing. A
root of the importing file's own project (an ancestor of the file, a configured root, or the
directory of a script) offers its module files and its packages; any other root offers its
packages only. A first name of the Python standard library SHALL resolve to `external:<name>`
unless the directory of the importing script holds it or a root of the importing file's own project
holds a package of that name; a root of another project never shadows it.

#### Scenario: An own-project package named like the standard library

- **WHEN** `proj/manage.py`, `proj/calendar/__init__.py`, `proj/calendar/models.py` and
  `proj/events/__init__.py` exist, and `proj/events/views.py` contains `from calendar.models import Event`
- **THEN** the edge goes to `proj/calendar/models.py`, not to `external:calendar`

#### Scenario: A sibling project's module

- **WHEN** `a/pyproject.toml` and `b/pyproject.toml` exist, `a/app/x.py` contains `import logging`
  and `import utils`, and `b/logging.py` and `b/utils.py` exist
- **THEN** the targets are `external:logging` and `external:utils`, and no edge goes to `b/`

#### Scenario: A data directory named like a module

- **WHEN** a root holds the directories `json/` and `html/` with no Python file, and a file of the
  corpus contains `import json` and `import html`
- **THEN** the targets are `external:json` and `external:html`, and nothing is counted as unresolved

#### Scenario: A standard library module and a package

- **WHEN** twelve files contain `import os.path` and five contain `from pydantic.fields import Field`
- **THEN** the graph holds exactly one node `external:os` and one node `external:pydantic`, with
  twelve and five incoming `imports` edges

#### Scenario: External modules add no file pair

- **WHEN** the graph of the previous scenario is folded to the file-level module dependency graph of
  `bunch-clustering`
- **THEN** the imports of `os` and `pydantic` add no pair of files

### Requirement: Python participates in cross-file connectivity

The Python tree-sitter path SHALL conform to the requirement "Cross-file connectivity": every
`Import` node it emits SHALL have an `imports` edge from the module node of its file, to a module
node of the repository or to an external module node, unless the import was counted as unresolved,
in which case no `Import` node SHALL be left without one. The build SHALL report, with the existing
resolution statistics, how many Python imports resolved to a repository file, how many to an
external module and how many were unresolved.

#### Scenario: Repository-scale connectivity (Python)

- **WHEN** the full pipeline runs on a Python repository of at least 100 source files spread over
  several distributions that share a namespace package (for example the `libs` directory of
  LangGraph at commit `3e3dbd4`, tests left out: 260 files)
- **THEN** `graph.json` holds `imports` edges whose source and target have different `source_file`
  values, the number of connected components is strictly less than the number of source files, and
  the file-level module dependency graph has at least one pair of files

#### Scenario: The counts add up

- **WHEN** a build reads 40 Python import sites, of which 25 resolve to repository files, 12 to
  external modules and 3 are unresolved
- **THEN** the build output names those three numbers for Python

### Requirement: Cached Python extractions are refreshed

An extraction of a Python file cached by a build that had no Python import resolution SHALL NOT be
reused: the cache fingerprint of the Python extraction path SHALL differ from the one of such a
build, so the file is extracted again and its `imports` edges exist after an incremental update.

#### Scenario: Incremental update over an old cache

- **WHEN** a corpus was built by a version without Python import resolution and is built again with
  `--update` by a version that has it, with no file changed
- **THEN** the second graph holds the Python `imports` edges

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

### Requirement: Shell source resolution

A shell `source PATH` or `. PATH` command whose path is a literal word or a quoted string without
expansion SHALL produce one `imports` edge from the script's module node. The path SHALL resolve,
in order, against the sourcing script's directory and the repository root; when it names an existing
repository file, the edge targets that file's module node. A literal path that resolves to no
repository file SHALL target `external:<path>` and be counted as unresolved. A path containing a
parameter expansion, command substitution or glob SHALL produce no edge, except the prefixes
`"$(dirname "$0")/"`, `"${BASH_SOURCE%/*}/"` and `"$(dirname "${BASH_SOURCE[0]}")/"`, which SHALL be
read as the script's own directory.

#### Scenario: Relative source from a test
- **WHEN** `test/fast/Unit tests/nvm_echo` contains `\. ../../../nvm.sh` and `nvm.sh` is at the repository root
- **THEN** the test script's module node has an `imports` edge to the module node of `nvm.sh`

#### Scenario: Script-directory idiom
- **WHEN** `scripts/release.sh` contains `source "$(dirname "$0")/lib.sh"` and `scripts/lib.sh` exists
- **THEN** the edge targets the module node of `scripts/lib.sh`

#### Scenario: Dynamic path
- **WHEN** a script contains `. "$NVM_DIR/nvm.sh"`
- **THEN** no `imports` edge is emitted for that command

### Requirement: Terraform local module sources

A Terraform `module` block whose `source` attribute is a string literal starting with `./` or
`../` SHALL resolve that path against the directory of the declaring file. When the resolved
directory holds `.tf` files, the declaring file's module node SHALL get one `imports` edge to the
module node of each of them, each with weight `1 / n` where `n` is the number of `.tf` files in that
directory and `extra.module_files = n`, as for Go packages. A local source naming a directory with
no `.tf` file, or a directory outside the repository, SHALL target `external:<source>` and be
counted as unresolved; its placeholder SHALL be keyed on the resolved directory, so the same
relative source written in two directories yields two placeholders. A registry, Git, HTTP
or S3 source SHALL target `external:<source>` with any `?ref=` query and `//subdir` suffix kept
verbatim.

#### Scenario: Example module calls the root module
- **WHEN** `examples/simple/main.tf` contains `module "vpc" { source = "../../" }` and the repository root holds `main.tf`, `variables.tf`, `outputs.tf`, `versions.tf` and `vpc-flow-logs.tf`
- **THEN** `examples/simple/main.tf` has five `imports` edges, one to each root `.tf` file, each with weight 0.2 and `extra.module_files = 5`

#### Scenario: Registry source
- **WHEN** a file contains `module "vpc" { source = "terraform-aws-modules/vpc/aws" }`
- **THEN** it has one `imports` edge to a placeholder whose `source_file` is `external:terraform-aws-modules/vpc/aws`

### Requirement: COBOL COPY statements resolve to copybooks of the corpus

A `COPY` statement of a COBOL file SHALL produce an `imports` edge from the module node of the file
that holds it to the module node of the copybook it names. The copybook name is the word or the
quoted literal after `COPY`; a `REPLACING` phrase and an `OF` / `IN` library name SHALL be ignored
for resolution. A `COPY` statement SHALL be read wherever it stands: in any division, inside a
nested program, and inside a copybook.

The candidates for a name SHALL be the corpus files with a COBOL extension (`.cpy`, `.cbl`,
`.cob`, compared without case) whose file name without extension equals the name without case; a
quoted literal that already carries an extension SHALL match the full file name. Resolution SHALL
then be:

1. one candidate: that file;
2. several candidates: the one that shares the longest leading directory path with the including file, when exactly one does;
3. several candidates tied under rule 2: no edge, and the statement is counted as ambiguous;
4. no candidate: no edge, and the statement is counted as unresolved.

Repeated `COPY` statements of one copybook in one file SHALL produce one edge. A file SHALL NOT get
an `imports` edge to itself. The extraction report SHALL state the number of resolved, ambiguous
and unresolved `COPY` statements. Adding, removing or renaming a COBOL file of the corpus SHALL
invalidate the cached extraction of every COBOL file, so an unchanged file does not keep an edge
to a copybook that moved.

In watch mode, a change to a COBOL file (edited, added or deleted) SHALL re-extract every COBOL file
of the corpus: the files the last full build saw that still exist, plus the changed ones. The
source format of each SHALL be chosen as a full build chooses it (rules 1–5 of "COBOL source
format", the majority taken over that whole corpus), and the corpus the next change resolves
against SHALL include the files added by this one. A changed file SHALL be taken under the path
spelling the full build gave it (an absolute path reported by the file watcher for a build run
with a relative input is the same file), so no COBOL file is extracted twice. The `imports`, `calls` and `references` edges of
the COBOL files SHALL then be the ones a full build over the same tree gives.

#### Scenario: Copybook in a library directory
- **WHEN** `src/server.cob` holds `COPY DD-CLIENTS.` and the corpus holds `src/_copybooks/dd/DD-CLIENTS.cpy` and no other file named `DD-CLIENTS`
- **THEN** an `imports` edge goes from the module node of `src/server.cob` to the module node of `src/_copybooks/dd/DD-CLIENTS.cpy`

#### Scenario: REPLACING does not change the target
- **WHEN** a procedure division holds `COPY ASSERT REPLACING COND BY ==ERRNO = 0==, MSG BY =="failed"==.` and the corpus holds `src/_copybooks/assert/ASSERT.cpy`
- **THEN** one `imports` edge goes to the module node of `ASSERT.cpy`

#### Scenario: Name is matched without case
- **WHEN** a file holds `copy dd-clients.` and the corpus holds `DD-CLIENTS.CPY`
- **THEN** the `imports` edge goes to `DD-CLIENTS.CPY`

#### Scenario: Nearest copybook wins
- **WHEN** `tests/region.test.cob` holds `COPY TEST-UNIT.` and the corpus holds `tests/_copybooks/TEST-UNIT.cpy` and `vendor/other/TEST-UNIT.cpy`
- **THEN** the `imports` edge goes to `tests/_copybooks/TEST-UNIT.cpy`

#### Scenario: Tied candidates are not guessed
- **WHEN** `main.cob` at the corpus root holds `COPY COMMON.` and the corpus holds `a/COMMON.cpy` and `b/COMMON.cpy`
- **THEN** no `imports` edge is emitted for the statement and the report counts 1 ambiguous `COPY`

#### Scenario: Copybook outside the corpus
- **WHEN** a file holds `COPY SQLCA.` and no corpus file is named `SQLCA`
- **THEN** no `imports` edge is emitted and the report counts 1 unresolved `COPY`

#### Scenario: Repeated COPY is one edge
- **WHEN** a test file holds `COPY TEST-ASSERT REPLACING …` forty times
- **THEN** exactly one `imports` edge goes from that file to `TEST-ASSERT.cpy`

#### Scenario: Watch mode re-resolves every COBOL file
- **WHEN** a full build of a free-format corpus has `src/a.cob` holding `COPY NEWBOOK.` and `CALL "Helper"` with one `Helper` program in `lib/b.cob`, and watch mode then sees `lib2/c.cob` (a second `Helper`), `copy/NEWBOOK.CPY` and `copy/neutral.cpy` (columns 1–6 blank, `COPY NEWBOOK.` from column 7) added while `src/a.cob` is unchanged
- **THEN** the watch graph holds the `imports` edges from `src/a.cob` and from `copy/neutral.cpy` to `NEWBOOK.CPY`, no `calls` edge from `A` (the call is now ambiguous), and the same COBOL edges as a full build of the new tree

#### Scenario: A new copybook re-resolves unchanged files
- **WHEN** a cached build counted `COPY NEW-ITEM.` of `a.cob` as unresolved, `NEW-ITEM.cpy` is then added, and `a.cob` is unchanged
- **THEN** the next build has an `imports` edge from `a.cob` to `NEW-ITEM.cpy`

### Requirement: Scope of unresolved relative imports

A relative import from a TS/JS-family file whose path names no corpus file SHALL be removed (with its `calls` edges and pending call records) only when its path lies in the scanned tree, is not ignored by the scan (hard-coded directories, `.gitignore`, `.graphosignore`, `--ignore`) and does not name an asset. An import of an asset (`.css`, `.scss`, `.svg`, `.png`, fonts, media, `.json`, `.yaml`, `.md`, `.txt`, `.wasm`, …) SHALL keep its target node wherever the asset lies and whether or not it is in the corpus. A relative path climbing above the start of the importing file's path SHALL keep its `..` components, so it never names a file of the scanned tree it does not name. When the build reads several source trees (`sources:`), the scanned tree is approximated by the directories holding corpus files.

#### Scenario: Ignored file next to scanned code
- **WHEN** `src/a.ts` imports `./generated` and `./b`, `src/b.ts` is in the corpus and `src/generated.ts` is ignored by the scan
- **THEN** `src/a.ts` keeps both `imports` edges, and no import is counted as unresolved

#### Scenario: Path leaving the scanned tree
- **WHEN** the scan root is `app` and `app/src/a.ts` imports `../../shared/x`
- **THEN** the import keeps its edge to a target node for `shared/x`, and is not counted as unresolved

#### Scenario: Missing asset in any directory
- **WHEN** `src/a.ts` imports `./app.css` and `../assets/logo.svg`, neither of which is in the corpus
- **THEN** both imports keep their edge, with or without a known scan root

#### Scenario: Missing module of the scanned tree
- **WHEN** the scan root is known and `src/a.ts` imports `./typo` and `./nowhere/deep`, neither of which exists
- **THEN** both imports are removed and counted as unresolved

#### Scenario: No clamping above the start of a path
- **WHEN** `src/a.ts` imports `../../shared/x`
- **THEN** the resolved path is `../shared/x`, not `shared/x`

### Requirement: CommonJS, dynamic imports and re-exports produce import edges

In a JavaScript or TypeScript file (Svelte and Vue script blocks included), `require("…")` and `import("…")` with a single string-literal argument, wherever they stand (top level, function bodies, arrow functions, object literals), SHALL produce an `imports` edge from the file's module node, at every granularity that emits imports, and an `Import` node labelled with the specifier, contained in the module node: one per specifier, and none when an `import` statement of the file already names it. `export { … } from "…"` and `export * from "…"` SHALL produce an `Export` node labelled with the specifier and a re-export `imports` edge from the module node. All SHALL resolve through the same corpus pass as `import` statements. A `require("…")` call in a file of another language SHALL NOT be read as an import.

#### Scenario: The three forms
- **WHEN** `src/m.ts` holds `export { c } from './ea'`, `export * from './sa'`, `const r = require('./ra')` and `const d = import('./da')`, and the four files exist
- **THEN** there are `Export` nodes `./ea` and `./sa` and `Import` nodes `./ra` and `./da`, and the four `imports` edges leave the module of `m.ts`

#### Scenario: Calls inside function bodies
- **WHEN** `src/app.tsx` holds `lazy(() => import('./Page'))`, `[{ component: () => import('./View') }]`, `async function boot() { await import('./Boot') }` and `function run() { return require('./b').b() }`, and the four files exist
- **THEN** the module of `app.tsx` has `imports` edges to `Page.tsx`, `View.ts`, `Boot.ts` and `b.ts` at function granularity

#### Scenario: One node per specifier
- **WHEN** `src/m.ts` holds `import './a'` and two `require('./a')`
- **THEN** it has a single `Import` node `./a` and a single `imports` edge to `a.ts`

#### Scenario: Other languages
- **WHEN** a Scala file calls `require("./x")`
- **THEN** no `Import` node is emitted for it

### Requirement: Watch mode re-extracts the importers of created files only

In watch mode, a changed file SHALL count as created only when the retained graph has no node of it and its fresh extraction gives it a module, document or file node. The TS/JS-family files whose relative `import`, `require`, dynamic `import` or `export … from` names a created file SHALL be extracted again in the same tick, so the import resolves as in a full build. A file no extractor emits a node for SHALL never cause importers to be extracted again.

#### Scenario: Saving an asset
- **WHEN** `src/app.css`, which no extractor reads, is saved again while `src/a.ts` imports it
- **THEN** `src/app.css` is not counted as created and `src/a.ts` is not extracted again

#### Scenario: Creating a required module
- **WHEN** `src/a.ts` holds `require('./missing')`, the graph was built without `src/missing.ts`, and the watcher then sees `src/missing.ts` created
- **THEN** `src/a.ts` is among the files extracted again in that tick

### Requirement: Nix directory imports resolve against the corpus

A Nix `import <path>` / `callPackage <path>` SHALL produce an `Import` node labelled with the
written path, without redundant `.` segments (`import ././lib.nix` → `./lib.nix`, `import ./.` →
`.`); a path without a leading `./`, `../`, `/` or `~` (`lib/x.nix`) SHALL be taken as relative.
The corpus import pass SHALL resolve the import to the corpus file at that path, else to
`<path>/default.nix` when the corpus holds that file; an extension-less path that is neither SHALL
NOT be rewritten to `<path>/default.nix`.

#### Scenario: Directory import
- **WHEN** `hosts/a.nix` holds `import ./hardware` and `import ./.`, and the corpus holds `hosts/hardware/default.nix` and `hosts/default.nix`
- **THEN** the `imports` edges of `hosts/a.nix` target the module nodes of `hosts/hardware/default.nix` and `hosts/default.nix`

#### Scenario: Extension-less file path
- **WHEN** `hosts/a.nix` holds `import ../etc/passwd` and the corpus holds no `etc/passwd/default.nix`
- **THEN** no `imports` edge of `hosts/a.nix` targets `etc/passwd/default.nix`

### Requirement: Path imports of the new grammars follow the unresolved-import rule

A relative path import from a Nix, Zig, Dart, PowerShell, Julia or Lua file that names no file of
the corpus (for Nix, neither the path nor `<path>/default.nix`) SHALL be unresolved under the
TS/JS rule: when its path lies in the scanned tree, is not ignored by the scan and names no asset,
its `imports` edge and its placeholder module node SHALL be removed and the import counted as
unresolved. A path that climbs above the scan root SHALL keep its `..` and a placeholder of its own,
distinct from any file of the tree, whether the build's input path is relative or absolute.

#### Scenario: Missing in-tree target
- **WHEN** `src/a.zig` holds `@import("missing.zig")` and the corpus has no `src/missing.zig`
- **THEN** the extraction holds no node whose source file is `src/missing.zig` and no `imports` edge to it

#### Scenario: Above-root target
- **WHEN** `src/a.dart` holds `import '../../up.dart';` in a build of `.`
- **THEN** its `imports` edge targets a placeholder whose source file is `../up.dart`

#### Scenario: Existing target
- **WHEN** `src/a.ps1` dot-sources `./b.ps1` and the corpus holds `src/b.ps1`
- **THEN** its `imports` edge targets the module node of `src/b.ps1`
