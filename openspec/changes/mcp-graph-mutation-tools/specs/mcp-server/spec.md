## ADDED Requirements

### Requirement: Community assignment for nodes created at runtime
When `cypher_mutate` creates a node, the server SHALL assign it to exactly one community before the response is sent: the community that holds the largest summed edge weight among the node's neighbours (both directions), ties broken by the lower community id; when the node has no neighbour in any code community, a new community whose id is greater than every existing id. Community 0 SHALL NOT be assigned to a code node. A node alone in a community created this way SHALL be re-assigned by the same rule when a later mutation gives it its first neighbour. Deleting a node SHALL remove it from its community, and an emptied community SHALL be removed. The `cypher_mutate` response SHALL list each created node with its assigned community id under `assigned_communities`.

#### Scenario: Node joins its neighbour's community
- **WHEN** client calls `cypher_mutate` with `query="MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"` and `f1` is in community 4
- **THEN** `get_community` for `f_new` SHALL return community 4, and the response SHALL contain `assigned_communities = {"f_new": 4}`

#### Scenario: Isolated node gets its own community
- **WHEN** client calls `cypher_mutate` with `query="CREATE (n:Concept {id: 'c_new'})"` on a graph whose highest community id is 12
- **THEN** `c_new` SHALL be assigned community 13, not community 0

#### Scenario: Singleton joins a community when connected
- **WHEN** `c_new` from the previous scenario later gains an edge to a node of community 4 through `cypher_mutate`
- **THEN** `get_community` for `c_new` SHALL return community 4 and community 13 SHALL no longer exist

### Requirement: Periodic re-clustering after structural mutations
The server SHALL count structural mutations (any `cypher_mutate` call that creates or deletes nodes or relationships). When the count reaches the configured `recluster_after` (default 50; 0 disables), the server SHALL re-cluster the code graph with the project's clustering configuration without blocking request handling, SHALL publish the new partition only if no structural mutation happened while it ran, and SHALL then reset the count. The conversation members of community 0 SHALL be preserved unchanged across a re-cluster, and the new partition SHALL place no code node in community 0. The `cypher_mutate` response that reaches the threshold SHALL report `recluster_scheduled = true`.

#### Scenario: Threshold triggers a re-cluster
- **WHEN** `recluster_after` is 3 and client sends three structural `cypher_mutate` calls
- **THEN** the third response SHALL report `recluster_scheduled = true`, and once the re-cluster completes every code node SHALL belong to exactly one community of the new partition

#### Scenario: Reads continue during a re-cluster
- **WHEN** a re-cluster is running and client calls `get_node`
- **THEN** the call SHALL be answered from the current state without waiting for the re-cluster

#### Scenario: Stale re-cluster discarded
- **WHEN** a structural mutation is applied while a re-cluster is running
- **THEN** the running re-cluster's result SHALL NOT be published, and a new re-cluster SHALL be scheduled

### Requirement: Persistence carries live communities
When `cypher_mutate` persists with `persist=true`, the written `graph.json` SHALL contain the server's live community assignment, including runtime-assigned and re-clustered communities, and SHALL NOT contain community 0 conversation nodes.

#### Scenario: Persisted runtime node keeps its community
- **WHEN** client creates `f_new` next to community 4 and then calls `cypher_mutate` with `persist=true`
- **THEN** reloading `graph.json` SHALL show `f_new` as a member of community 4
