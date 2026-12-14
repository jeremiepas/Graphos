## ADDED Requirements

### Requirement: Payload node communities match the aggregates

Every node record of the viewer payload SHALL carry the community the clustering assigned it. When the graph handed to the export or the server carries no community id on a node, the payload SHALL take it from the community map. A node SHALL say `-1` only when no community contains it.

#### Scenario: Export of an unannotated graph

- **WHEN** the payload is built for nodes `a` and `b` without community ids, and a community map placing them in community 4
- **THEN** both node records carry `community_id` 4, matching the aggregate of community 4
