## ADDED Requirements

### Requirement: Differential context strategy
Context selection SHALL provide a differential mode that takes a set of already-known node ids and edges. It SHALL run the normal strategy for the query and budget, then remove every known node and every known edge from the result, keep the community and bridge information only for the remaining nodes, mark the result with the `DifferentialContext` strategy, and report the removed nodes grouped by community. With an empty known set, the differential result SHALL contain exactly the nodes and edges of the normal result.

#### Scenario: Empty known set
- **WHEN** differential selection runs with an empty known set
- **THEN** its nodes and edges SHALL equal those of the normal selection for the same query and budget

#### Scenario: Known nodes removed
- **WHEN** differential selection runs with a known set containing three of the normal result's nodes
- **THEN** the result SHALL contain the normal result's nodes minus those three, and SHALL report the three removed nodes grouped by their communities

#### Scenario: Strategy marker
- **WHEN** differential selection runs
- **THEN** the result's strategy SHALL be `DifferentialContext`, serialised as `differential_context`
