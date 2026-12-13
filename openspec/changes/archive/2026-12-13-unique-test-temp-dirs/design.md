## Context

See proposal.md - Why. The affected code sits entirely in the test suite; the Domain/UseCase/Infrastructure layers of the library are unchanged. Tests exercise Infrastructure adapters (trace writer, ignore loader, detection walk, label cache, HTML exporter, embeddings sidecar) that need a real directory on disk.

## Goals / Non-Goals

**Goals:**
- No test writes to a temp path whose name is fixed across runs.
- Each temp directory is removed when its test ends, even on failure.

**Non-Goals:**
- Changing how production code chooses its own output or trace directories.
- Touching `/tmp/...` literals that tests never create (paths passed to show a missing file, config values compared as strings).

## Decisions

| Decision | Choice | Alternatives considered |
|---|---|---|
| Unique directory source | `withSystemTempDirectory` from `temporary` (already a test dependency, already used by ~60 specs) | Append the PID to the fixed name (still racy across reruns and leaves debris on failure); `createTempDirectory` by hand plus `finally` (duplicates what `temporary` does) |
| Tests that need a path that does not exist yet (`SDKSpec`: the trace env decides whether to create its directory) | Unique parent directory from `withSystemTempDirectory`, test path is a child of it | Delete the directory first (the previous approach — the race itself) |
| Shared fixture across several `it` items (`DetectSpec` shebang block) | The fixture action returns the generated root together with the detection result, each `it` reads both | A `beforeAll` hook with a shared directory (hspec cleanup ordering is harder to follow and keeps a shared path) |
| Helper shape | Keep the existing helper names (`withTestDir`, `withTestTree`) but have them take a name template and pass the directory to the body | Inline `withSystemTempDirectory` everywhere (more churn for no gain) |

## Risks / Trade-offs

- [The canonical temp directory differs from `/tmp`] → `withSystemTempDirectory` resolves `$TMPDIR` canonically; assertions compare paths built from the same root, so they stay consistent.
- [A reviewer reintroduces a fixed path later] → The CHANGELOG entry and helper comments name the rule; a future grep for `getTemporaryDirectory` or `"/tmp/graphos` in `tests/` finds offenders.

## Verification

- `devenv shell -- cabal build all`
- `devenv shell -- cabal test graphos-test` (full suite), plus the six affected specs filtered with `--match`.
