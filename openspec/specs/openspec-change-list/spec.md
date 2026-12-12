# openspec-change-list Specification

## Purpose
List the OpenSpec changes of a repository with their task progress and status, most recent first and filterable by status, in a form that matches `openspec list --json`.

## Requirements

### Requirement: Change listing SHALL include all required fields

The change list SHALL display the following fields for each change:
- `name` — the change identifier (directory name under `openspec/changes/`)
- `status` — one of: `in-progress`, `complete`, `archived`, `no-tasks`
- `completedTasks` — number of completed tasks
- `totalTasks` — total number of tasks defined
- `lastModified` — ISO 8601 timestamp of last modification

Task counts SHALL come from the `- [ ]` / `- [x]` checkboxes of `tasks.md`; a change with no checkbox is `no-tasks`, a change with every checkbox checked is `complete`, any other is `in-progress`. A change under `openspec/changes/archive/` is `archived`; archived changes SHALL be listed only on request (`--archived`, which adds them to any status filter, or a status filter naming `archived`). `lastModified` SHALL be the latest modification time of any file of the change, in UTC with milliseconds, as `openspec list --json` prints it. The listing SHALL be available as JSON in the shape of `openspec list --json` (`{"changes":[{name, completedTasks, totalTasks, lastModified, status}]}`).

#### Scenario: All changes listed with required fields
WHEN a user requests the change list
THEN the output SHALL include name, status, completedTasks, totalTasks, and lastModified for every change

#### Scenario: JSON matches openspec list
WHEN `graphos view changes --json` runs on a workspace
THEN its `changes` array SHALL equal the `changes` array of `openspec list --json` for the same workspace

### Requirement: Change listing SHALL be sorted by recency

The change list SHALL be sorted by `lastModified` in descending order (most recent first), ties broken by name in ascending order; a change without `lastModified` (no file) comes last.

#### Scenario: Sorted output
WHEN a change list is generated
THEN changes SHALL appear ordered by lastModified descending

### Requirement: Change listing SHALL filter by status when requested

The change list SHALL support filtering by status when a status filter is provided. The filter SHALL accept only the four status names and MAY be repeated; an unknown status SHALL be rejected with the list of valid ones.

#### Scenario: Filtered output
WHEN a status filter is provided
THEN only changes matching the filter SHALL appear in the output
