## 1. Unique temp directories

- [x] 1.1 `SDKSpec`: run every trace-directory test inside a per-run temp directory; verify the "Debug trace buffer (bounded)" test passes with `cabal test graphos-test --test-options='--match "Debug trace"'`
- [x] 1.2 `IgnoreSpec` and `DetectSpec`: `withTestDir` / `withTestTree` take a name template and hand a unique directory to the body; verify both specs pass with `--match`
- [x] 1.3 `LabelCacheSpec`, `HTMLSpec`, `PipelineSpec`: replace the fixed output paths with per-run temp directories; verify the three specs pass with `--match`
- [x] 1.4 Verify `grep -rn 'getTemporaryDirectory\|"/tmp/graphos' tests/` lists no path a test writes to (only `WatcherSpec`, which already uses `withTempDirectory`)

## 2. Verification

- [x] 2.1 `cabal build all` succeeds and `cabal test graphos-test` passes in the devenv shell
- [x] 2.2 CHANGELOG.md Unreleased entry names GH #382
