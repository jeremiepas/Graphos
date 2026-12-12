Python import resolution fixture (python-import-resolution, tasks 1.1 and 1.3).

- `dist-a/` and `dist-b/` are two distributions (each has a `pyproject.toml`) that share the namespace
  package `ns`, which has no `__init__.py` at its top.
- `srcproj/` is a `src` layout: `pyproject.toml` at its top, the package under `src/app`.
- `tools/` holds a package chain (`pkg`, `pkg/sub`) and no project file.

The files are parsed by the tests, never run.
