## 1. Fixtures and red tests

- [x] 1.1 Add a fixture tree under `tests/fixtures/python-imports/` with three roots that share a namespace package (`dist-a/ns/core/…`, `dist-b/ns/extra/…`, each with a `pyproject.toml`), a `src` layout project and a package chain with no project file; verify the tree holds every case named in the spec scenarios with `find`.
- [x] 1.2 Write `tests/Graphos/Infrastructure/Extract/TreeSitter/PythonImportsSpec.hs` with one case per scenario of "Python import sites" (checks first: the suite builds and these cases fail); verify with `cabal test`.
- [x] 1.3 Add the cases of "Python source roots", "Python absolute import resolution", "Python relative import resolution", "Python namespace packages across roots" and "Python external modules" against the fixture tree (checks first); verify they fail for the right reason.

## 2. Import sites

- [x] 2.1 Add `LangPython` to `ImportLang` and `importLangForGrammar "python"`, and the relative level and imported names to `ImportSite`; verify `cabal build --flag dev` passes with every existing constructor use updated.
- [x] 2.2 Implement the Python cases of `collectImportSites` for `import_statement` and `import_from_statement`, anywhere in the tree, with aliases dropped and star imports marked; verify the cases of 1.2 pass.
- [x] 2.3 Mark a site as deferred when it stands in a function body or under `if TYPE_CHECKING:`; verify with a case that reads the mark for each position.

## 3. Roots and resolution

- [x] 3.1 Implement root discovery (project files and their `src` child, then `__init__.py` chains) once per build, with the per-file ordering of the spec; verify the "Python source roots" cases pass.
- [x] 3.2 Make a `resolve` entry for `.py` of kind `package` replace discovery; verify the "Configured roots replace discovery" case passes.
- [x] 3.3 Implement `resolvePython`: absolute imports (module file, package `__init__.py`, longest prefix), `from … import name` with the submodule first, relative imports by level, every root tried; verify the absolute, relative and namespace cases pass.
- [x] 3.4 Emit one `imports` edge per importing file and target file with `sites` and `deferred` in its metadata, one external node per first name, nothing for an unresolved import; verify "Several sites, one edge", "A standard library module and a package" and "Above the top".
- [x] 3.5 Drop the `Import` node of an unresolved statement and attach every other `Import` node to an edge; verify the existing "No orphan import nodes" test now includes a Python file and passes.

## 4. Statistics, cache, wiring

- [x] 4.1 Add the Python counts (repository file, external, unresolved) and the discovered roots to the resolution statistics printed by the build; verify "The counts add up" with a captured build output.
- [x] 4.2 Add a resolver marker to the cache fingerprint of the Python extraction path; verify "Incremental update over an old cache" with a cache entry written under the old fingerprint.
- [x] 4.3 Pass the discovered roots from the pipeline to the per-file step in `Wiring`; verify a build of the fixture tree holds the expected edges end to end.

## 5. Repository-scale check and documentation

- [x] 5.1 Build the `libs` directory of LangGraph at commit `3e3dbd4` (tests ignored) with the default configuration and compare with `reference/py_imports.py`: the set of file pairs must be the same, or each difference explained in the pull request; verify with the comparison output attached.
- [x] 5.2 Run Bunch on that build; verify the report shows a module dependency graph with pairs (MQ is no longer the trivial 1.0000 of a graph with no edge).
- [x] 5.3 Update `docs/reference/supported-file-types.md` (the `.py` row and the `resolve` example) and the README language table; verify the documented behaviour against the fixture build.
- [x] 5.4 When `function-call-graph` is merged too: on a fixture where `d` in `two.py` calls `b` imported from `one.py`, check whether the graph holds `calls` from `d` to the definition of `b`; if not, write what is missing (the bound names of a Python import are not given to the call resolution) in an issue; verify with the fixture build output.
  Checked on 2026-12-12 with `function-call-graph` merged: the fixture gives `calls a -> b` and `imports two.py -> one.py` at `function` and `fine` granularity, and no `calls d -> b`. What is missing: `Convert.collectCallsCtx` takes its import bindings from `extractSpecifier` only, so the names a Python import binds never reach the call resolution. The issue text is in the pull request. Filed as #361 on 2026-12-12.
- [x] 5.5 Add the change to `CHANGELOG.md`; verify `openspec validate python-import-resolution --strict` and `cabal test` pass.

## Notes from the implementation

- 1.2 and 1.3 were written with the code; their red run is the suite with `importLangForGrammar "python"` set back to `Nothing` (the behaviour of `main`): 13 of the 22 Python cases fail, every resolution case, and the pure site cases pass.
- 3.1: two rules were added to the discovery of the spec (both in the spec delta now). A chain root inside a project root reached through identifier-named directories is a namespace package and not a root: in LangGraph, `libs/langgraph/langgraph` as a root answered `import types` with `langgraph/types.py`. A file whose directory is no package is a script, and its own directory comes first for that file only: without it a directory of loose scripts with no project file resolved `from one import b` to `external:one`.
- 4.1: the per-file counts travel on the module node (`python_imports` in its metadata) so a cache hit still counts; the build sums them.
- 4.2: the cache key of a Python file names the resolver version and the source roots, so a change of roots re-extracts the Python files and only them. Watch mode (`extractChangedFiles`) sees only the changed files, so it uses the configured roots or the roots of each file alone, under a key of its own.

