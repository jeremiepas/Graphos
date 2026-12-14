## Why

Several hspec suites write to fixed paths under the system temp directory (`$TMPDIR/graphos-sdk-test-bound`, `/tmp/graphos-test-ignore-spec-*`, `/tmp/graphos-test-detect-spec-*`, `$TMPDIR/graphos-labelcache`, `/tmp/graphos-test.html`, ...). When two `cabal test graphos-test` runs share a machine — several worktrees tested at once — they read and delete each other's files. GH #382 is the visible case: the bounded trace-buffer test counts the JSONL lines of both runs and fails, then passes when rerun alone.

## What Changes

- Every test that writes under the system temp directory gets a directory unique to its run (`withSystemTempDirectory`), removed when the test ends.
- Affected suites: `SDKSpec` (debug trace dirs), `IgnoreSpec` (`.graphosignore` fixtures), `DetectSpec` (detection trees, shebang fixtures, multi-source trees), `LabelCacheSpec` (label cache output dir), `HTMLSpec` (exported HTML documents), `PipelineSpec` (embeddings sidecar of the memory test).
- Fixed `/tmp/...` strings that are never created (non-existent inputs, config values) are left as they are.
- No production code changes; no behaviour of the `graphos` executable changes.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

None. This is test-harness hygiene only, so the change sets `skip_specs: true`.

## Impact

- Test code only: `tests/Graphos/Infrastructure/Observability/SDKSpec.hs`, `tests/Graphos/Infrastructure/FileSystem/IgnoreSpec.hs`, `tests/Graphos/UseCase/DetectSpec.hs`, `tests/Graphos/UseCase/LabelCacheSpec.hs`, `tests/Graphos/Infrastructure/Export/HTMLSpec.hs`, `tests/Graphos/UseCase/PipelineSpec.hs`.
- Uses the `temporary` package, already a test dependency.
- Concurrent full-suite runs across worktrees no longer interfere through the temp directory.
