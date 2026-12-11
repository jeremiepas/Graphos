# Spec: openspec-spec-diff

## ADDED Requirements

### Requirement: Spec diff SHALL identify added, modified, and removed requirements

The spec diff SHALL compare each delta spec against the corresponding main spec (`openspec/specs/<capability>/spec.md`; a capability without main spec is new) and categorize changes as:
- `added` — requirements present in delta spec but not in main spec
- `modified` — requirements present in both but with different content
- `removed` — requirements present in main spec but not in delta spec

A delta spec SHALL be read as OpenSpec applies it: requirements under `## ADDED Requirements`, `## MODIFIED Requirements` and `## REMOVED Requirements` are added, modified and removed; `## RENAMED Requirements` renames are applied before modifications and reported as modified; a main requirement the delta does not mention is unchanged. A delta without any of these sections SHALL be compared as a full replacement of the main spec.

#### Scenario: Change categorization
WHEN a spec diff is generated
THEN each change SHALL be categorized as added, modified, or removed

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

Reported mismatches SHALL include: an ADDED requirement that already exists in the main spec; a MODIFIED, REMOVED or RENAMED requirement without main counterpart; a MODIFIED requirement identical to the main one; an ADDED or MODIFIED requirement without `#### Scenario` block; a requirement outside an operation section; a duplicated requirement; and, for a delta compared as a full replacement, every main requirement it drops.

#### Scenario: Fidelity validation
WHEN a spec diff is generated
THEN the output SHALL include a validation section reporting structural mismatches

#### Scenario: Strict mode
WHEN `graphos view diff --strict` reports at least one mismatch
THEN the command SHALL exit with status 1
