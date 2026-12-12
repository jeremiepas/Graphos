## ADDED Requirements

### Requirement: Discussed-node boost in history-aware selection
When context selection runs with history included, it SHALL multiply the relevance score of each code node by `min(cap, 1 + weight * S)`, where `S` is the sum, over the conversations referencing that node, of each conversation's recency boost at the selection's reference time. `weight` and `cap` SHALL be read from the `history_boost` section of `graphos.yaml`, defaulting to `0.25` and `2.0`. A node referenced by no conversation SHALL use a factor of `1.0`. When history is excluded, no discussed-node boost SHALL be applied. The boost SHALL NOT change any node's degree.

#### Scenario: Recently discussed node ranks higher
- **WHEN** `select_context` runs with `include_history=true` on two code nodes that match the query equally, one referenced by a conversation captured 1 day before the reference time and one never referenced
- **THEN** the referenced node SHALL rank above the other

#### Scenario: Boost capped
- **WHEN** a code node is referenced by twenty conversations captured within the last hour, with default configuration
- **THEN** its relevance factor SHALL be exactly `2.0`

#### Scenario: No boost without history
- **WHEN** `select_context` runs with `include_history=false`
- **THEN** the selected nodes and their order SHALL be identical to a selection over the same graph with no conversations at all
