## ADDED Requirements

### Requirement: Community assignment for nodes created at runtime
When `cypher_mutate` creates a node, the server SHALL assign it to exactly one community before the response is sent: the community that holds the largest summed edge weight among the node's neighbours (both directions), ties broken by the lower community id; when the node has no neighbour in any code community, a new community whose id is greater than every existing id. Only code nodes count as neighbours, so a conversation node is never a candidate; community 0 SHALL be assigned to a code node only when it holds the largest weight through neighbours that are code nodes in it (a code community numbered 0 by the pipeline), and a new community SHALL never be community 0. A node alone in a community created this way SHALL be re-assigned by the same rule when a later mutation gives it its first neighbour. Deleting a node SHALL remove it from its community, and an emptied community SHALL be removed. The `cypher_mutate` response SHALL list each created node with its assigned community id under `assigned_communities`. A node's `community` property (Cypher `n.community`, the `community_id` of `get_node`) SHALL equal its live community, and a `cypher_mutate` statement that writes it (`SET` or `REMOVE n.community`, or a `community` property on a created node) SHALL be rejected without applying anything.

#### Scenario: Node joins its neighbour's community
- **WHEN** client calls `cypher_mutate` with `query="MATCH (a {id: 'f1'}) CREATE (n:Function {id: 'f_new'})-[:Calls]->(a)"` and `f1` is in community 4
- **THEN** `get_community` for `f_new` SHALL return community 4, and the response SHALL contain `assigned_communities = {"f_new": 4}`

#### Scenario: Node joins its neighbour's code community 0
- **WHEN** client calls the same statement and `f1` is a code node in community 0
- **THEN** the response SHALL contain `assigned_communities = {"f_new": 0}`

#### Scenario: Community property follows the live community
- **WHEN** client creates `f_new` next to community 4 and then calls `cypher_query` with `query="MATCH (n) WHERE n.id = 'f_new' RETURN n.community"`
- **THEN** the row SHALL be `[4]`, and `get_node` for `f_new` SHALL report `community_id = 4`

#### Scenario: Writing the community property is rejected
- **WHEN** client calls `cypher_mutate` with `query="MATCH (n) WHERE n.id = 'f1' SET n.community = 12"`
- **THEN** the call SHALL fail with an error naming the community property, and the communities SHALL be unchanged

#### Scenario: Isolated node gets its own community
- **WHEN** client calls `cypher_mutate` with `query="CREATE (n:Concept {id: 'c_new'})"` on a graph whose highest community id is 12
- **THEN** `c_new` SHALL be assigned community 13, not community 0

#### Scenario: Singleton joins a community when connected
- **WHEN** `c_new` from the previous scenario later gains an edge to a node of community 4 through `cypher_mutate`
- **THEN** `get_community` for `c_new` SHALL return community 4 and community 13 SHALL no longer exist

### Requirement: Periodic re-clustering after structural mutations
The server SHALL count structural mutations (any `cypher_mutate` call that creates or deletes nodes or relationships). When the count reaches the configured `recluster_after` (default 50; 0 disables; a negative value SHALL be rejected at configuration load), the server SHALL re-cluster the code graph with the project's clustering configuration without blocking request handling. It SHALL publish the new partition over the current graph: nodes deleted while it ran SHALL be left out, and nodes created while it ran SHALL be placed by the runtime assignment rule, so that a stream of mutations cannot prevent a re-cluster from being published. The count SHALL then restart at the number of structural mutations the re-clustered snapshot did not include, and a further re-cluster SHALL run while it is at the threshold. A re-cluster whose clusterer fails SHALL publish nothing, and the next structural mutation SHALL start a new one. The conversation members of community 0 SHALL be preserved unchanged across a re-cluster, and the new partition SHALL place no code node in community 0. The `cypher_mutate` response that reaches the threshold SHALL report `recluster_scheduled = true`.

#### Scenario: Threshold triggers a re-cluster
- **WHEN** `recluster_after` is 3 and client sends three structural `cypher_mutate` calls
- **THEN** the third response SHALL report `recluster_scheduled = true`, and once the re-cluster completes every code node SHALL belong to exactly one community of the new partition

#### Scenario: Reads continue during a re-cluster
- **WHEN** a re-cluster is running and client calls `get_node`
- **THEN** the call SHALL be answered from the current state without waiting for the re-cluster

#### Scenario: Re-cluster overtaken by a mutation
- **WHEN** `recluster_after` is 1 and a structural mutation creating `helper2` next to `f1` is applied while a re-cluster is running
- **THEN** the running re-cluster's partition SHALL be published with `helper2` in the community of `f1`, and a new re-cluster SHALL run over the graph that includes `helper2`

#### Scenario: Mutations faster than clustering
- **WHEN** structural mutations keep arriving faster than one clustering completes
- **THEN** re-clustered partitions SHALL still be published while the mutations continue

#### Scenario: Conversation recorded during a re-cluster
- **WHEN** client calls `add_conversation` while a re-cluster is running
- **THEN** after the re-cluster the conversation SHALL be in community 0 and `select_context include_history=true` SHALL select it

### Requirement: Persistence carries live communities
When `cypher_mutate` persists with `persist=true`, the written `graph.json` SHALL contain the server's live community assignment, including runtime-assigned and re-clustered communities, and SHALL NOT contain community 0 conversation nodes.

#### Scenario: Persisted runtime node keeps its community
- **WHEN** client creates `f_new` next to community 4 and then calls `cypher_mutate` with `persist=true`
- **THEN** reloading `graph.json` SHALL show `f_new` as a member of community 4
