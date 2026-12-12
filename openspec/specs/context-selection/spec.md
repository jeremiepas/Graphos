# context-selection Specification

## Purpose
TBD - created by archiving change graphos-product. Update Purpose after archive.

## Requirements

### Requirement: Domain.Context — QueryComplexity classifier and budget allocation
Module `Graphos.Domain.Context` SHALL define `data QueryComplexity = Focused | Module | CrossModule | Architectural | Exploratory`. Classification logic: single-function mention → Focused; module/namespace mention → Module; mentions across modules → CrossModule; system/architecture keywords → Architectural; broad/exploratory terms → Exploratory. Token budget per complexity: `Focused` → `ContextBudget { cbGraph = 500, cbSource = 2000, cbHeadroom = 0.75 }`; `Module` → `1500, 4000, 0.55`; `CrossModule` → `2500, 3000, 0.55`; `Architectural` → `3000, 1000, 0.70`; `Exploratory` → `2000, 2000, 0.65`. Override via `--budget N`. (PRD §7.1, §7.2)

#### Scenario: Classify single-function query as Focused
- **WHEN** query contains a specific function name like "mkEmail"
- **THEN** `QueryComplexity = Focused` and `cbGraph = 500`

#### Scenario: Classify architecture query
- **WHEN** query contains terms like "system overview" or "architecture"
- **THEN** `QueryComplexity = Architectural` and `cbGraph = 3000`

### Requirement: UseCase.SelectContext — five-strategy context selection
Module `Graphos.UseCase.SelectContext` SHALL export `selectContext :: LabeledGraph -> CommunityMap -> CohesionMap -> Text -> Maybe Int -> Bool -> SelectedContext`. Strategy mapping: Focused → `CommunityAware` (match node → include community members + bridges); Module → `CommunityAware` + bridge nodes; CrossModule → `PathBased` (shortest path + neighbors along path); Architectural → `GodNodeBridges` (top god nodes + all bridge nodes + community structure); Exploratory → `RelevanceWeightedBFS` (BFS weighted by keyword match score). (PRD §7.1)

#### Scenario: Focused query returns community-aware context
- **WHEN** `selectContext` processes a Focused query for node "parseConfig"
- **THEN** result SHALL include all nodes in "parseConfig"'s community plus bridge nodes, within 500 graph tokens

#### Scenario: CrossModule query returns path
- **WHEN** `selectContext` processes a CrossModule query between "Auth" and "Database" modules
- **THEN** result SHALL include the shortest path between relevant nodes plus their immediate neighbors, within 2500 graph tokens

### Requirement: UseCase.FormatContext — compact markdown output
Module `Graphos.UseCase.FormatContext` SHALL export `formatContextForLLM :: SelectedContext -> Text`. Output SHALL be compact markdown with: `## Nodes` section (each node: id, kind, signature, line_start-line_end, community_id, degree, is_bridge), `## Edges` section (each edge: from → to, relation, weight), `## Communities` section (each community: label, member count, cohesion, bridges). Target token cost per PRD §7.3: node metadata ~50 tokens, edge ~20 tokens, community ~100 tokens. (PRD §7.3)

#### Scenario: Node output includes all metadata fields
- **WHEN** a node with all metadata is formatted
- **THEN** the output SHALL include: `id`, `kind`, `signature`, `lines` (start-end), `community`, `degree`, `bridge` fields

#### Scenario: Community output includes bridges
- **WHEN** a community with bridge nodes is formatted
- **THEN** the output SHALL list bridge nodes connecting to other communities

### Requirement: UseCase.Conversation — community 0 non-polluting chat memory
Module `Graphos.UseCase.Conversation` SHALL export: `addConversation :: LabeledGraph -> CommunityMap -> ConversationNode -> (LabeledGraph, CommunityMap)` (adds conversation node to community 0 with one-way edges: conv → code). Community 0 SHALL be a synthetic community created after Leiden runs. Edges SHALL be one-way: `conversation → code` only. Code node degrees SHALL NOT change. `selectContext` SHALL exclude community 0 by default; include when `include_history = True`. Conversations SHALL be persisted to `graphos-out/memory/conv_*.md` in YAML frontmatter + markdown body format. (PRD §8.3)

#### Scenario: Add conversation preserves code degrees
- **WHEN** `addConversation` is called with a conversation referencing node X
- **THEN** node X's degree in `LabeledGraph.gNodes` SHALL remain unchanged; the edge SHALL only exist in community 0

#### Scenario: Exclude community 0 by default
- **WHEN** `selectContext` is called with `include_history = False`
- **THEN** the result SHALL NOT contain any community 0 conversation nodes or edges

#### Scenario: Include community 0 when requested
- **WHEN** `selectContext` is called with `include_history = True`
- **THEN** the result SHALL include relevant community 0 conversation nodes

### Requirement: Infrastructure.FileSystem.Conversation — persist and reload conversation files
Module `Graphos.Infrastructure.FileSystem.Conversation` SHALL export: `saveConversation :: ConversationNode -> FilePath -> IO ()`, `loadConversations :: FilePath -> IO [ConversationNode]`. File format: YAML frontmatter (`id:`, `question:`, `summary:`, `source_nodes:`, `timestamp:`) + markdown body. Files SHALL be named `conv_<id>.md` in `graphos-out/memory/`. (PRD §8.3)

#### Scenario: Save and reload conversation
- **WHEN** a conversation is saved via `saveConversation` and then `loadConversations` is called
- **THEN** the reloaded `ConversationNode` SHALL match the original in all fields

### Requirement: Recency weighting of dated nodes
Context selection SHALL multiply the relevance score of every node that carries a capture timestamp by a recency boost `max(minBoost, maxBoost * exp(-ln(2) * ageHours / (halfLifeDays * 24)))`, where `ageHours` is the time between the timestamp and the selection's reference time, floored at 0. Nodes without a timestamp, or with one that cannot be parsed, SHALL use a factor of exactly `1.0`. Timestamps SHALL be accepted in ISO 8601 UTC form (`2026-04-17T18:00:00Z`) and in the compact form `2026-04-17T180000Z`. `halfLifeDays`, `maxBoost` and `minBoost` SHALL be read from the `temporal` section of `graphos.yaml`, defaulting to `7`, `2.0` and `0.1`. The reference time SHALL be an explicit input of the selection, so the same inputs always give the same result.

#### Scenario: Decay values at the defaults
- **WHEN** the boost is computed with the default configuration for ages of 0 hours, 24 hours, 7 days, 30 days and 60 days
- **THEN** the results SHALL be 2.0, approximately 1.81, 1.0, approximately 0.103 and 0.1 respectively (tolerance 0.005)

#### Scenario: Boost never increases with age
- **WHEN** the boost is computed for any two ages `a1 < a2` with any valid configuration
- **THEN** the boost at `a1` SHALL be greater than or equal to the boost at `a2`

#### Scenario: Recent conversation ranks above an old one
- **WHEN** `select_context` runs with `include_history=true` on a graph holding two conversations that match the query equally, captured 1 day and 60 days before the reference time
- **THEN** the 1-day-old conversation SHALL rank above the 60-day-old one

#### Scenario: Code-only selection unchanged
- **WHEN** `select_context` runs with `include_history=false` on a graph whose code nodes carry no timestamps
- **THEN** the selected nodes and their order SHALL be identical to the selection computed without recency weighting

#### Scenario: Future timestamp
- **WHEN** a node's timestamp is later than the reference time
- **THEN** its boost SHALL equal `maxBoost`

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
