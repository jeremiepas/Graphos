## Why

Graphos gives no dependency between Python files. The tree-sitter path reads every Python import
statement into an `Import` node and stops there: no `imports` edge is emitted, so a Python graph is
one island per file. That already breaks a requirement of `import-resolution` ("an extraction path
that emits a node of kind `Import` without also emitting a corresponding `imports` edge is
non-conforming"), and it makes every consumer of file dependencies useless on Python: Bunch,
`path`, `neighbors`, impact analysis.

Measured on 2026-12-01 with graphos 0.3.1.0 (build of 2026-11-28) on the Python libraries of
LangGraph (github.com/langchain-ai/langgraph, commit `3e3dbd4`, directory `libs/`, tests left out):

| Build | `Import` nodes | `imports` edges | Bunch result |
|---|---|---|---|
| default (tree-sitter), function granularity | 2,011 | 0 | 160 clusters over 261 files, MQ = 1.0000, modularity = 0.0000 |
| with a command extractor that resolves imports (`reference/py_imports.py`) | n/a | 795 | 84 clusters over 259 files, MQ = 24.8518, modularity = 0.2465 |

The two escapes the documentation offers did not help:

- `resolve: { ".py": { kind: package, roots: [...] } }` changed nothing (still 0 `imports` edges):
  the declarative resolver rewrites existing `external:` targets, and Python produces none.
- `extractors: { ".py": { mode: lsp } }` with pyright 1.1.411 gives no `imports` edge either. With
  0.3.1.0 the server process ended after three files. With the 0.3.2 release (which has
  `lsp-project-session`) the same run completes on the 137 files of the engine libraries and gives
  649 `calls` edges, 471 of them across files, and still 0 `imports` edges; it takes 5 min 12 s,
  against about 4 s for the tree-sitter path. So the LSP path is the way to semantic call edges for
  Python, and it is not a way to file dependencies.

A 100-line command extractor was enough to cut two Python code bases into work packages with Bunch
(128 files of LangGraph, 188 files of langchain-core). The same resolution belongs in Graphos, where
Go, Rust, Ruby, Java and Kotlin already have theirs.

## What Changes

- **Python import sites.** The tree-sitter path reads every `import` and `from … import …` statement
  of a Python file, wherever it stands (module level, function body, `try`, `if TYPE_CHECKING`), into
  an import site: the dotted module, the number of leading dots, the imported names.
- **Source roots.** The directories under which top-level packages live are taken from
  `resolve: { ".py": { kind: package, roots } }` when it is set, and discovered otherwise from the
  project files (`pyproject.toml`, `setup.py`, `setup.cfg`, their `src/` child) and from the chains
  of `__init__.py` directories.
- **Resolution to repository files.** Absolute imports, relative imports, `from package import
  submodule`, packages (`__init__.py`) and namespace packages spread over several roots resolve to
  the module node of the file they denote. One `imports` edge per importing file and target file.
- **External imports.** A module no root holds becomes one external node per top-level name
  (`external:numpy`), as for the other languages. Nothing is fabricated.
- **Counts.** Resolved, external and unresolved imports are counted per build, with the existing
  resolution statistics.
- **Cache.** An extraction cached before this change holds no Python `imports` edge: the cache
  fingerprint changes so it is extracted again.
- **Documentation.** `docs/reference/supported-file-types.md` moves `.py` and `.pyw` from "no
  resolved imports" to "resolved `imports`".
- **Not changed:** the LSP path. The early end of pyright seen with 0.3.1.0 is gone in 0.3.2.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `import-resolution`: new requirements for Python (import sites, source roots, absolute and
  relative resolution, namespace packages, external modules, the configured roots), and Python added
  to the repository-scale connectivity scenarios.

## Impact

- Code: `src/Graphos/Infrastructure/Extract/TreeSitter/Imports.hs` (a sixth `ImportLang`), the
  wiring that calls `resolveImportSites`, `src/Graphos/Infrastructure/Extract/Resolve.hs` (the
  configured roots reach the Python resolver), the cache fingerprint.
- Graphs of Python corpora gain `imports` edges and lose their orphan `Import` nodes' isolation:
  community structure, `path` and `neighbors` answers change on those corpora. No other language is
  affected.
- No new dependency: the Python grammar is already compiled in.
- Tests: fixtures under `tests/` with small Python trees; no network, no Python interpreter.
