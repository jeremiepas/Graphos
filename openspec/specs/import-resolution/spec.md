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
with no match, or several suffix matches, SHALL stay unchanged. Scoped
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

### Requirement: Declared module nodes win over import-target placeholders

An importer emits a placeholder node for its import target under the id of the
target file's module node, with no line span. When per-file extractions are
merged, a node with a line span SHALL win over a line-less node of the same id,
whatever the merge order. Otherwise the left operand wins, so for consistent
extractions (equal nodes on shared ids) the merge is the plain union.

#### Scenario: placeholder merged first
- **WHEN** `src/cli/commands/x.ts` imports `../banner.js` and its extraction is merged before that of `src/cli/banner.ts`
- **THEN** the merged node `…_banner_Module:banner.ts` is the declared module node of `banner.ts` (line span present), not the placeholder
