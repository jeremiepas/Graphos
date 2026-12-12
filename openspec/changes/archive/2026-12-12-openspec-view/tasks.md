# Tasks: openspec-view

Evidence paths are relative to the repository root. `OSV` is
`src/Graphos/UseCase/OpenSpecView/`; the tests are in
`tests/Graphos/UseCase/OpenSpecViewSpec.hs` (`--match OpenSpecView`, 49 examples).
The base reader package `openspec-view` lives in the graphos-studio repository
(extracted by #280, split-graphos-studio); it was first merged here by #187/#189.

## Phase 1: Foundation (dependency: none)

- [x] **T1: Create openspec-view module structure** — Add `openspec-view` module to the Graphos project with submodules for each capability. Define module interfaces.
  - Check: `cabal build` succeeds with new module
  - Evidence: package `openspec-view` (`OpenSpecView.{ChangeList,ArtifactView,SpecDiff,StateDashboard}`, #187, extracted by #280, pulled through `cabal.project` `source-repository-package`); this change adds one in-repo module per capability, `OSV{Changes,Artifacts,SpecDiff,Dashboard}.hs` plus `OSV/Common.hs`, exposed in `graphos.cabal` (library `exposed-modules`), the library now depending on `openspec-view`. `cabal build all` passes with `-Werror`.
- [x] **T2: Implement change list data model** — Define types for `ChangeInfo` (name, status, completedTasks, totalTasks, lastModified) and file parser for `openspec/changes/` directory.
  - Check: Unit tests parse existing changes correctly
  - Evidence: `ChangeInfo` and `parseTasksMd` in `OpenSpecView.ChangeList` (package, #187/#280); `ChangeStatus` / `ChangeRow` (`OSV/Changes.hs:44`, `:70`). Test "lists the real workspace, including this change (integration)".

## Phase 2: Core capabilities (dependency: T1, T2)

- [x] **T3: Implement change listing** — Implement `openspec-change-list` capability: scan `openspec/changes/`, compute status from task completion, sort by lastModified.
  - Check: Output matches `openspec list --json` for all existing changes
  - Evidence: `listChanges` (`OSV/Changes.hs:105`), `lastModifiedOf` (`:143`, recomputed: the package prints 32 ms as `.320`), `changeRowsJSON` (`:196`). `graphos view changes --json` has the same `changes` array as `openspec list --json` (openspec 1.13.0) on this repository, all 29 active changes, compared key-sorted.
- [x] **T4: Implement artifact viewer** — Implement `openspec-artifact-view` capability: read and display proposal.md, specs/, design.md, tasks.md for a given change.
  - Check: Displays all artifacts for `honor-graphosignore` change correctly
  - Evidence: `buildArtifactView` (`OSV/Artifacts.hs:113`) with done/pending/not-applicable statuses, `resolveChangeDir` (archive lookup). `honor-graphosignore` is no longer in the repository; checked on this change instead (test "shows every artifact of this change as done (integration)") and on `json-graph-web-view` (five pending specs and a pending tasks.md, by hand).
- [x] **T5: Implement spec diff** — Implement `openspec-spec-diff` capability: compare delta specs against main specs, categorize as added/modified/removed.
  - Check: Diff output correctly identifies changes in a change with modified specs
  - Evidence: `diffSpec` (`OSV/SpecDiff.hs:248`, OpenSpec 1.13.0 semantics: exact names with near-miss issues, RENAMED/REMOVED/MODIFIED/ADDED order, bullet REMOVED, dropped-scenario check, ids, LCS line diff, validation list), `diffChangeSpecs` (`:430`). On `differential-context-selection` it reports the same dropped scenario as `openspec validate --strict`. `graphos view diff --change anonymous-and-module-level-callers` reports R1/R3/R4 modified in `call-graph` with line diffs. The package's `diffDocs` reported every unmentioned main requirement as removed; the delta-aware diff does not.
- [x] **T6: Implement state dashboard** — Implement `openspec-state-dashboard` capability: aggregate statistics, per-change progress, risk highlighting.
  - Check: Dashboard shows correct counts for all existing changes
  - Evidence: `buildDashboard` / `changeRisks` / `renderDashboard` (`OSV/Dashboard.hs:82`, `:101`, `:141`). Test "reads the real workspace (integration)" checks the row count and task total against the change list.

## Phase 3: Integration (dependency: T3, T4, T5, T6)

- [x] **T7: Add CLI subcommands** — Wire up `openspec view changes`, `openspec view artifacts`, `openspec view diff`, `openspec view dashboard` subcommands.
  - Check: All four subcommands execute without error
  - Evidence: shipped as `graphos view changes|artifacts|diff|dashboard` (the `openspec` CLI is a third-party tool; see design.md): parser `src/Graphos/CLI/Parser.hs:586`, dispatch `app/Main.hs:1186`. All four run on this repository.
- [x] **T8: Add depth level support** — Implement summary/full/sections depth levels for artifact viewer.
  - Check: Each depth level produces correctly scoped output
  - Evidence: `ArtifactDepth` (`OSV/Artifacts.hs:59`), `renderArtifactView` (`:206`), `--depth` (`Parser.hs:616`); tests "renders summary/full/sections depth ...".
- [x] **T9: Add status filter support** — Implement status filter for change list.
  - Check: Filtered output matches expected subset
  - Evidence: `filterByStatus` / `selectStatuses` (`OSV/Changes.hs:129`), repeatable `--status` validated against the four names (`Parser.hs:607`); test "filters by status, an empty filter keeping everything".
- [x] **T10: Write integration tests** — End-to-end tests for all four capabilities against real OpenSpec data.
  - Check: All integration tests pass with `cabal test`
  - Evidence: `tests/Graphos/UseCase/OpenSpecViewSpec.hs`: fixture workspaces in temporary directories plus four "(integration)" examples over `openspec/`; `cabal test graphos-test` green.

## Phase 4: Documentation (dependency: T7)

- [x] **T11: Document CLI usage** — Add help text for all four subcommands with examples.
  - Check: `openspec view --help` shows all subcommands
  - Evidence: `progDesc` and an `Examples:` footer per subcommand (`Parser.hs:586`); `graphos view --help` lists the four; test "lists all four subcommands in view --help and gives examples per subcommand".
- [x] **T12: Document OpenSpec conventions** — Document the artifact linking and state tracking conventions introduced by this change.
  - Check: Conventions are clear and actionable for new changes
  - Evidence: `docs/reference/cli.md` section `view` and "OpenSpec conventions read by `view`" (tasks, capability linking, artifact status, delta specs, risks).
- [x] **T13: Add changelog entry** — Document the new feature in CHANGELOG.md.
  - Check: CHANGELOG.md includes openspec-view entry under Unreleased
  - Evidence: `CHANGELOG.md`, Unreleased / Added, "`graphos view` covers the whole OpenSpec workspace state".
