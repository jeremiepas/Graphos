# openspec-state-dashboard Specification

## Purpose
Summarise the OpenSpec state of a repository in one view: aggregate statistics, the progress of each change, and the blockers and risks that need attention.

## Requirements

### Requirement: Dashboard SHALL show aggregate statistics

The dashboard SHALL display:
- Total number of changes (by status: in-progress, complete, archived, no-tasks)
- Total number of specs across all changes
- Total number of tasks across all changes (completed vs total)
- Number of changes with all artifacts complete vs pending

#### Scenario: Aggregate statistics
WHEN the dashboard is requested
THEN the output SHALL include counts for all categories listed above

### Requirement: Dashboard SHALL show per-change progress

For each change, the dashboard SHALL display:
- Change name and status
- Task progress (completed/total)
- Artifact completeness (which artifacts exist)
- Last modified timestamp

#### Scenario: Per-change progress
WHEN the dashboard is displayed
THEN each change SHALL show name, status, task progress, artifact status, and last modified

### Requirement: Dashboard SHALL highlight blockers and risks

The dashboard SHALL highlight:
- Changes with tasks but no artifacts created
- Changes with artifacts but no tasks defined
- Changes that have not been modified recently (stale changes)
- Changes with missing required artifacts per schema

A change is stale when its `lastModified` is at least N days old (`--stale-days N`, default 30, a positive integer). "No artifacts" means no `done` proposal, design or spec; "missing required artifacts" means at least one `pending` artifact as defined by `openspec-artifact-view`. An in-progress change with under 10% of its tasks done SHALL also be flagged as behind.

#### Scenario: Risk highlighting
WHEN the dashboard is generated
THEN the output SHALL include a risk section listing any identified issues

#### Scenario: Stale change
WHEN a change was last modified 40 days ago and the threshold is 30 days
THEN the risk section SHALL list it as stale
