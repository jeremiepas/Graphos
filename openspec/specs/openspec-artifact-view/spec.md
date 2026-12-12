# openspec-artifact-view Specification

## Purpose
Show the artifacts of an OpenSpec change (proposal, design, specs, tasks) with their completion status at a chosen depth, so a reader can see what a change contains and what is left without opening each file.

## Requirements

### Requirement: Artifact view SHALL display all artifacts for a change

The artifact view SHALL list and display the following artifacts when they exist:
- `proposal.md` — the change proposal
- `specs/<capability>/spec.md` — one spec per capability listed in the proposal
- `design.md` — the design document (if present)
- `tasks.md` — the task list (if present)

#### Scenario: Full artifact display
WHEN a user requests artifacts for a change
THEN all existing artifacts SHALL be listed with their content or a summary

### Requirement: Artifact view SHALL show artifact status

Each artifact SHALL display its completion status:
- `done` — artifact exists and is complete
- `pending` — artifact is expected but not yet created
- `not-applicable` — artifact does not apply to this change

An artifact is `done` when its file exists and is not blank. `proposal.md` and `tasks.md` are always expected (`pending` when missing or blank). `design.md` is optional (`not-applicable` when absent). A spec is expected for every capability the proposal names under a `Capabilities` heading (the first backticked name of a list item or table row); a spec directory the proposal does not name is still shown. A change with neither named capabilities nor spec directories SHALL show `specs/` as `not-applicable`.

#### Scenario: Status display
WHEN artifacts are displayed
THEN each artifact SHALL show its status (done/pending/not-applicable)

#### Scenario: Named capability without a spec
WHEN the proposal names capability `cap-c` and `specs/cap-c/spec.md` does not exist
THEN `specs/cap-c/spec.md` SHALL be listed as `pending`

### Requirement: Artifact view SHALL support depth levels

The artifact view SHALL support three depth levels:
- `summary` — artifact title and status only
- `full` — complete artifact content
- `sections` — artifact content grouped by top-level sections (the level-2 `##` headings; headings inside fenced code blocks do not count)

#### Scenario: Depth level support
WHEN a depth level is specified
THEN the output SHALL match the requested depth level
