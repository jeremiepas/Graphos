## 1. CLI

- [x] 1.1 Add `--fresh` / `--no-checkpoint` flag
- [x] 1.2 Ensure `--cluster-only` parses and is mutually sensible with `--fresh`

## 2. Checkpoint decision

- [x] 2.1 Centralize checkpoint discovery/selection logic
- [x] 2.2 Bypass discovery when `--fresh` is set
- [x] 2.3 Log `Resuming from checkpoint <path> (age ...)` vs `Full extraction` at INFO — `UseCase/Pipeline/Core.hs`: `Resuming from checkpoint <out>/graph.checkpoint.json: step …` names the checkpoint, and `Full extraction (--fresh …)` / `Full extraction (no checkpoint found)` cover both other cases (the `--fresh` case logged nothing before); `ClusterOnlySpec` "checkpoint decision logging" pins the two full-extraction lines. The checkpoint's age is not logged: the checkpoint records no write time.

## 3. Genuine cluster-only

- [x] 3.1 Load nodes+edges from checkpoint and enter pipeline at Cluster stage
- [x] 3.2 Skip Extract and Infer stages under `--cluster-only`
- [x] 3.3 Error clearly when `--cluster-only` has no usable checkpoint
- [x] 3.4 Minimal checkpoint provenance check; warn on input mismatch

## 4. Verification

- [x] 4.1 `cabal build --flag dev` with `-Werror`
- [x] 4.2 `cabal test` green (entry-point selection, flag behavior)
- [x] 4.3 Smoke: `--cluster-only` runs with no extraction logs; `--fresh` performs full extraction
