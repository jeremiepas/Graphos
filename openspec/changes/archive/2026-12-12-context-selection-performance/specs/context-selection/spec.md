## ADDED Requirements

### Requirement: Context selection latency
Context selection SHALL complete, excluding graph loading and output formatting, with a median under 50 ms on a 10,000-node graph and under 200 ms on a 100,000-node graph, for each query complexity class, as measured by the `select-context-timing` benchmark on the reference machine recorded with its results. The per-call cost SHALL NOT include a whole-graph articulation-point computation or a full edge-map scan per scored node.

#### Scenario: 10k-node graph
- **WHEN** the `select-context-timing` benchmark runs its queries against the synthetic 10,000-node graph
- **THEN** the median selection time for every complexity class SHALL be under 50 ms

#### Scenario: 100k-node graph
- **WHEN** the `select-context-timing` benchmark runs its queries against the synthetic 100,000-node graph
- **THEN** the median selection time for every complexity class SHALL be under 200 ms

### Requirement: Optimised selection preserves results
For any graph, community map, analysis, query and budget, the optimised context selection SHALL return the same nodes in the same order, the same edges, the same communities and the same bridge nodes as the reference selection it replaces.

#### Scenario: Equivalence on random graphs
- **WHEN** the reference and optimised selections run on randomly generated graphs and queries
- **THEN** their results SHALL be equal in every field

#### Scenario: Equivalence on the regression fixtures
- **WHEN** the existing context-selection regression fixtures run against the optimised selection
- **THEN** every fixture SHALL produce the same output as before the change
