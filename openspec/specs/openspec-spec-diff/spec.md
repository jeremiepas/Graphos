# openspec-spec-diff Specification

## Purpose
Show what an OpenSpec change does to the main specs by applying its delta (ADDED, MODIFIED, REMOVED, RENAMED requirements) with the same rules as `openspec archive`, and diffing the result against the current spec.

## Requirements

### Requirement: Spec diff SHALL identify added, modified, and removed requirements

The spec diff SHALL compare each delta spec against the corresponding main spec (`openspec/specs/<capability>/spec.md`; a capability without main spec is new) and categorize changes as:
- `added` — requirements present in delta spec but not in main spec
- `modified` — requirements present in both but with different content
- `removed` — requirements present in main spec but not in delta spec

A delta spec SHALL be read as OpenSpec 1.13.0 applies it: requirements under `## ADDED Requirements`, `## MODIFIED Requirements` and `## REMOVED Requirements` (header blocks, or bullets `- \`### Requirement: X\`` with `-`, `*` or `+`) are added, modified and removed; `## RENAMED Requirements` renames apply first; the order is RENAMED, REMOVED, MODIFIED, ADDED; a rename and a modification of the same requirement are one modified entry; a main requirement the delta does not mention is unchanged. Requirement names SHALL match the trimmed name exactly. The main spec's requirements are the blocks of its first `## Requirements` section; a main spec without one has none. A delta without any of these sections SHALL be compared as a full replacement of the main spec.

#### Scenario: Change categorization
WHEN a spec diff is generated
THEN each change SHALL be categorized as added, modified, or removed

#### Scenario: Bullet removal
WHEN `## REMOVED Requirements` lists `* \`### Requirement: Second\``
THEN requirement `Second` SHALL be reported as removed

#### Scenario: Unmentioned requirements are unchanged
WHEN a delta spec only has an `## ADDED Requirements` section
THEN no main requirement SHALL be reported as removed

### Requirement: Spec diff SHALL show requirement-level granularity

Each diff entry SHALL include:
- The requirement identifier (e.g., R1, R2): the requirement's position in the main spec, or for a new requirement the position it takes once appended
- The change type (added/modified/removed)
- The relevant content (full requirement text for added, diff for modified, removed text for removed)

#### Scenario: Granular diff output
WHEN a spec diff is displayed
THEN each entry SHALL include requirement ID, change type, and relevant content

### Requirement: Spec diff SHALL validate delta spec fidelity

The spec diff SHALL verify that:
- All requirements in the delta spec have a corresponding main spec entry (for modifications)
- No requirements are silently dropped without explicit removal
- The delta spec structure matches the main spec structure

Reported mismatches SHALL include: an ADDED requirement whose name exists in the main spec with different content; a MODIFIED requirement or RENAMED source without main counterpart; a name that differs from a main requirement only in case or interior whitespace (near-miss); a MODIFIED block that lacks a scenario of the current requirement (counted with multiplicity); a requirement in two conflicting sections or listed twice; MODIFIED or RENAMED without main spec; an ADDED or MODIFIED requirement without `#### Scenario` block; a requirement outside an operation section; and, for a delta compared as a full replacement, every main requirement it drops. An ADDED or MODIFIED block identical to the main one (the whole block compared after trimming its ends only, as OpenSpec's `normalizeBlockRaw` does; spacing and blank lines inside count), and a REMOVED name absent from the main spec without near-miss, SHALL be reported as warnings (already synced), not mismatches.

#### Scenario: Fidelity validation
WHEN a spec diff is generated
THEN the output SHALL include a validation section reporting structural mismatches

#### Scenario: Near-miss name
WHEN a delta MODIFIES `second` and the main spec has `Second`
THEN the validation section SHALL report the near-miss and no modification SHALL be listed

#### Scenario: Dropped scenario
WHEN a MODIFIED block omits a scenario the main requirement has
THEN the validation section SHALL name the dropped scenario

#### Scenario: Strict mode
WHEN `graphos view diff --strict` reports at least one mismatch
THEN the command SHALL exit with status 1
