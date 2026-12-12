## Context

`Graphos.Infrastructure.Extract.TreeSitter.Imports` gives Go, Rust, Ruby, Java and Kotlin their
`imports` edges in two steps: `collectImportSites` (pure) reads the import sites off the AST, and
`resolveImportSites` (IO) maps each site to files of the repository, because telling an internal
import from an external one needs the repository (the nearest `go.mod`, the Cargo manifests, the
JVM source roots). `Wiring` calls `withImportEdges grammar filePath nodes` for every file extracted
by tree-sitter.

Python is not one of the five. Its `import_statement` and `import_from_statement` nodes are already
recognised by `TreeSitter.Convert` and become `Import` nodes; `importLangForGrammar "python"` is
`Nothing`, so no edge follows. The declarative `resolve:` framework
(`Graphos.Infrastructure.Extract.Resolve`) rewrites `external:` targets that an extraction already
produced; with no Python edge there is nothing for it to rewrite, which is why a `resolve` entry for
`.py` has no effect today.

`reference/py_imports.py` in this change is the stopgap that was used: a command extractor
(`mode: command`) over Python's own `ast` module, 100 lines. It is the behaviour to match, not code
to ship: Graphos must not need a Python interpreter.

## Goals / Non-Goals

**Goals:**

- A Python corpus gets file-to-file `imports` edges from the default tree-sitter path, with no
  configuration for the common layouts (one project, a `src` layout, a monorepo of distributions
  that share a namespace package).
- Edges only to files that exist; one external node per top-level name; unresolved imports counted.
- The same shape of edge and placeholder as the five languages already handled, so Bunch, `path`
  and the corpus-level passes need no change.

**Non-Goals:**

- Following re-exports: `from pkg import Name` where `pkg/__init__.py` re-exports `Name` from
  `pkg/impl.py` resolves to `pkg/__init__.py`, not to `impl.py`.
- Dynamic imports (`importlib.import_module`, `__import__`), `sys.path` edits, `.pth` files,
  installed distributions outside the corpus, stub files (`.pyi`).
- Python `calls` edges. They belong to the change `function-call-graph`. Measured with graphos
  0.3.1.0 on a two-file fixture (`a` calls `b` in `one.py`; `d` in `two.py` calls the imported `b`):
  at `function` granularity there is no `calls` edge at all; at `fine` granularity `a → b` exists and
  `d → b` does not. The Python row of `supported-file-types.md` ("no `calls`") is out of date for
  `fine`.
- The LSP path for Python: it is opt-in, needs a language server on the machine, and took 5 min
  12 s on 137 files where tree-sitter takes seconds. Imports are resolved on the default path.

## Decisions

### D1. A sixth `ImportLang`, in the existing module

`LangPython` joins `ImportLang`; `importLangForGrammar "python"` returns it; `collectImportSites`
gets the Python cases and `resolveImportSites` a `resolvePython`. `ImportSite` gains what Python
needs: the relative level and the imported names (`siteSpec` keeps the dotted module).

*Rejected: a corpus-level pass like `ImportResolution.resolveCorpusImports`.* That pass exists
because TypeScript resolution could not see the corpus from one file. Python resolution needs the
file system (does `a/b/c.py` exist) exactly as the JVM resolver does, and the per-file step already
runs in IO. A second mechanism for the same job would have to be kept in step with the first.

*Rejected: shipping the command extractor.* It needs a Python interpreter on the machine and is one
process per file (47 s for 260 files, against 4 s for the tree-sitter path).

### D2. Roots: configured, else discovered in a fixed order

The order of the spec (project files and their `src`, then `__init__.py` chains; nearest ancestor
first for the importing file) is chosen so that the monorepo case works without configuration: in
LangGraph the package `langgraph` has no top-level `__init__.py` and lives under six of the eight roots, each
marked by a `pyproject.toml`. Discovery runs once per build and is passed to the per-file step, as
the JVM roots are.

A wrong extra root can only produce an edge when the dotted name happens to exist under it. The
`__init__.py` chain rule is last in the order for that reason.

Two refinements came out of the LangGraph run. A chain root that a project root reaches through
identifier-named directories (`libs/langgraph/langgraph` under `libs/langgraph`) is a namespace
package, not a root: as a root it made `import types` resolve to `langgraph/types.py`. And a file
whose directory is no package is a script: its directory is tried first for that file only, as
`sys.path[0]` is when the script runs, so a directory of loose scripts with no project file
resolves its sibling imports.

*Rejected: reading `[tool.setuptools.packages.find]`, `[tool.hatch]`, `[tool.poetry]` and the like.*
Each build backend has its own keys; the directory layout answers the same question for the layouts
in the goals, and `resolve: { ".py": { kind: package, roots } }` covers the rest.

### D3. `from a.b import c`: the submodule wins over the package

When `a/b/c.py` (or `a/b/c/__init__.py`) exists the edge goes to it; otherwise to the file of `a.b`.
This is what the Python import system does, and it keeps `__init__.py` files from becoming the hub
of every package.

### D4. One edge per importing file and target file

Sites that resolve to the same target collapse to one edge whose metadata holds the number of sites
(`sites`) and whether every site is under `TYPE_CHECKING` or inside a function (`deferred: true`).
The file-level module dependency graph of Bunch counts a file pair once in any case; the metadata
lets a later consumer weight or filter without a new extraction.

*Rejected: leaving out imports under `TYPE_CHECKING` and in function bodies.* They are how Python
code breaks import cycles; the dependency is real for anyone who reads or moves the code.

### D5. External identity is the first name

`import os.path` and `from os import sep` both point at `external:os`. A node per dotted external
module would multiply nodes that no file of the corpus backs, for no consumer.

### D6. Unresolved means nothing is created

A relative import above the top, or `import mypkg.missing` where `mypkg` is in the corpus and no
prefix resolves, is counted and creates neither node nor edge, as "Unresolvable specifier is
counted, not fabricated" already asks for the path-based languages. The `Import` node of such a
statement is not emitted, so the "no orphan import nodes" rule holds.

### D7. The cache fingerprint carries the resolver

The extraction cache key is `sha256(content <> fingerprint)`. The fingerprint of the Python path
gains a resolver marker, so a cache written before this change is not reused. The marker also names the
source roots, because the same bytes resolve differently under other roots; the key of every other
file is unchanged. The per-file counts of D6 ride on the module node (`python_imports`), so a file
served from the cache still counts in the build statistics.

## Risks / Trade-offs

- **Targets are checked on disk, not against the corpus.** Which top-level names a root offers is
  read from the corpus' Python files, but the target file of a dotted name is found with a
  file-existence test. A module below an ignored directory (`third_party/` in `.graphosignore`) can
  therefore still be the target of an edge; the build keeps the placeholder node for it. Go, Rust
  and Ruby resolve the same way.
- **Cached importers go stale when their targets move.** The cache key of a Python file names the
  roots and their top-level names, so a new or removed root or top-level package re-extracts every
  Python file; a module added or removed deeper in a package does not, and the cached edges of its
  importers stay as they were until those importers change. Go, Rust and Ruby have the same
  property.
- **Watch mode** resolves changed files against the context the last full build saved
  (`cache/python-import-context.json`), so it gives the same edges as a full build; with no saved
  context it discovers the roots of the changed files within the corpus.
- **A cached extraction can outlive the file it points to.** The edges of `a.py` are cached under
  the content of `a.py`; when `b.py` is deleted, the cached edge to it remains until `a.py` changes.
  The five existing languages have the same property, and the build drops edges whose target is not
  in the graph. → No new mechanism here; noted so nobody is surprised.
- **`__init__.py` hubs.** Packages that re-export everything from `__init__.py` make that file the
  target of most imports (in langchain-core, `messages/__init__.py` receives 40 of the 193 imports
  LangGraph makes). Clusters then form around the package file. → Following re-exports is a
  non-goal here and a candidate for a later change.
- **File system calls.** One existence test per candidate path and root. → Existence answers are
  cached per build.
- **A root that is too generous.** See D2. → The statistics name the roots that were discovered, so
  a wrong one is visible in the build output.

## Migration Plan

No data migration. Graphs of Python corpora change at the next build (new edges, the cache is
refreshed by D7). Rollback is reverting the change; a `resolve` entry for `.py` then goes back to
having no effect.

## Open Questions

- **Should LSP mode also emit `imports` edges?** With 0.3.2 and pyright the LSP path gives symbols
  and `calls` edges and no `imports` edge. A project that switches `.py` to `mode: lsp` to get
  semantic calls therefore loses the file dependencies this change adds on the tree-sitter path.
  Running the import step of this change after an LSP extraction too would close that gap; it needs
  the AST, which the LSP path does not parse today. Left open, to decide with the owner of
  `lsp-extraction`.
  Measured with 0.3.2 on the 128 engine files, pyright given the library roots in a
  `pyrightconfig.json` and asked about every symbol: 2,116 `calls` edges, 1,197 across files, joining
  267 directed file pairs, in 6 min 6 s. Bunch on those calls gives 37 clusters; `clustereval compare`
  with the partition made from the 509 import pairs gives a stability of 54 in both directions. Calls
  and imports are two signals that agree on about half of the files, which is the argument for having
  both in one graph. Without the `pyrightconfig.json` no call between two libraries resolves (0 file
  pairs across libraries, against 59 with it): a Python monorepo needs that file, and the documentation
  of LSP mode should say so.
- **Calls across files.** `function-call-graph` makes a call to an imported name end on the
  definition in the imported file, when that file is in the corpus. For Python that needs the import
  to resolve to a file, which is this change, and the import's bound names to reach the call
  resolution, which has not been checked. Task 5.4 checks it once both changes are in.
- **`.pyi` stubs beside a `.py`.** Ignored here. Whether a stub-only package should be a target is
  left open until someone has such a corpus.
