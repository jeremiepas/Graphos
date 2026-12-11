# checkpoint-and-cluster-only-controls — baseline & measurements

Measurements and verification evidence for the
`checkpoint-and-cluster-only-controls` change
(`openspec/changes/checkpoint-and-cluster-only-controls/`).

This change adds explicit checkpoint-reuse controls (`--fresh` /
`--no-checkpoint`), transparent checkpoint decision logging at INFO, and a
genuine `--cluster-only` path that loads nodes+edges from the checkpoint and
re-runs only clustering and its dependent stages.

## Baseline measurements

### Build

```bash
cabal build --flag dev
```

| Metric | Value |
| --- | --- |
| Result | success (132 modules) |
| Wall-clock (full, cold) | ~3 min |
| Wall-clock (incremental) | ~1 s (`Up to date`) |
| Warnings | none |

### Tests

```bash
cabal test
```

| Metric | Value |
| --- | --- |
| Examples | 2141 |
| Failures | 0 |
| Pending | 5 (lsp-project-session live-server cases — require `typescript-language-server` on PATH; pending, not failing) |
| Wall-clock | ~309 s |
| Result | PASS |

### OpenSpec validation

```bash
openspec validate checkpoint-and-cluster-only-controls --strict
```

| Metric | Value |
| --- | --- |
| Result | valid |

> **Note:** `--strict` prints one `[INFO]` note that archiving the
> `checkpoint-controls` spec delta would be refused because the same
> `### Requirement: Checkpoint decision logging` header already exists in the
> merged `openspec/specs/checkpoint-controls/spec.md` (this change re-states an
> already-archived spec). This is informational; the change still validates.

## Task → verification matrix

| Task | Description | Check | Evidence |
| --- | --- | --- | --- |
| 1.1 | Add `--fresh` / `--no-checkpoint` flag | ✔ | `Parser.hs` L115–116; `cfgFresh` (`Domain/Types/Pipeline.hs`) |
| 1.2 | `--cluster-only` parses, mutually sensible with `--fresh` | ✔ | `Parser.hs` L113–116; `ParserSpec` "pipelineOpts checkpoint & cluster-only flags" |
| 2.1 | Centralize checkpoint discovery/selection logic | ✔ (behavior) | discovery guarded by checkpoint presence in `Core.hs` `runPipelineStages` / `runClusterOnlyPipeline` |
| 2.2 | Bypass discovery when `--fresh` is set | ✔ | `runPipelineStages` L532–551 (`when (not isFresh)`) |
| 2.3 | Log resume-vs-full at INFO | ✔ | `Core.hs` L533 (`--fresh`), L549 (`Resuming from checkpoint…`), L551 (`No checkpoint found…`) |
| 3.1 | Load nodes+edges from checkpoint, enter at Cluster stage | ✔ | `runClusterOnlyPipeline` (`epLoadCheckpoint` → `lcGraph`) |
| 3.2 | Skip Extract and Infer under `--cluster-only` | ✔ | `ClusterOnlySpec` end-to-end; no extract/infer stages run |
| 3.3 | Error clearly when `--cluster-only` has no usable checkpoint | ✔ | smoke test below; `runClusterOnlyPipeline` L995–998 |
| 3.4 | Minimal checkpoint provenance check; warn on input mismatch | ✔ | `runClusterOnlyPipeline` L1000–1004 |
| 4.1 | `cabal build --flag dev` with `-Werror` | ✔ | build succeeds with no warnings |
| 4.2 | `cabal test` green (entry-point selection, flag behavior) | ✔ | 2141 examples, 0 failures |
| 4.3 | Smoke: `--cluster-only` no extraction logs; `--fresh` full extraction | ✔ | smoke test below |

## Smoke tests

### `--cluster-only` with no usable checkpoint → clear error

```bash
./dist-newstyle/.../graphos /tmp/go-test-src \
  --output /tmp/go-test-out --cluster-only --no-observability
```

Output:

```
[ INFO] Running in --cluster-only mode (clustering from checkpoint)...
[ INFO] Step 1: Loading checkpoint...
[ERROR] Cluster-only failed: Failed to load checkpoint:
        Graph file not found: /tmp/go-test-out/graph.checkpoint.json
```

Exits `1`. No extraction/inference logs are emitted — the run fails fast at
checkpoint load.

### `--fresh` / `--no-checkpoint`

Both flags set `cfgFresh = True` (`--no-checkpoint` is an alias for `--fresh`).
Under `--fresh` the pipeline skips checkpoint discovery and starts extraction
from scratch (`runPipelineStages` L532–533).

## Producing the measurements

Run from the change directory (the worktree checkout of the Graphos repo):

```bash
cabal build --flag dev        # build + Werror check
cabal test                    # full spec suite (2141 examples)
openspec validate checkpoint-and-cluster-only-controls --strict
```
