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
