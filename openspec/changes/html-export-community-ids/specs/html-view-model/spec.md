## ADDED Requirements

### Requirement: Node community ids come from the run's partition

The `community_id` of each node record in the `graph.html` payload SHALL be the community the
run's clustering assigned to that node, the same id `graph.json` of the same run carries for it.
A node outside every community SHALL be emitted as `-1`. The pipeline SHALL hand the exporters
the graph whose nodes carry that assignment, the same graph it streams to `graph.json`.

#### Scenario: graph.html carries the same community ids as graph.json

- **WHEN** a clustered build (full build or `--cluster-only`) writes `graph.json` and `graph.html`
- **THEN** for every node, the `community_id` in the `graph.html` payload equals that node's
  community id in `graph.json`, and no clustered node is emitted as `-1`
