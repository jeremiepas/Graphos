# query-groups

Obsidian-style groups: a named query plus a color, kept live while exploring. Groups are
evaluated server-side over the full graph (not just resident slices), so membership and
counts are correct even for parts of a 4.4 GB graph the browser has never loaded.

Ownership: the groups panel, coloring, hide/isolate rendering and browser persistence are
client-side and live in the `graphos-studio` viewer (#282). This repository supplies group
evaluation (`GET /api/groups/evaluate`), precedence resolution (`POST /api/groups/resolve`),
the portable group-set document (version 1) and its file-backed store beside `graph.json`
(`GET`/`PUT /api/groups`, `GET /api/groups/export`).

## ADDED Requirements

### Requirement: Group definition and management

The viewer SHALL let the user create, edit, reorder and delete named groups, each defined by
a query string (the `/api/query` engine's language — same text a user would type in search)
and a color. Group membership is the scored query's candidate set over the whole graph: every
node matching at least one query term (terms longer than two characters), optionally
restricted to a source-path glob (`scope`), ranked by score. The groups panel SHALL show each group's name, color, query and total member
count. Group evaluation SHALL be read-only — defining groups never mutates the graph.

- **Plan**: Mirrors Obsidian's graph-view groups (query → color) on the existing scored
  query engine, so any expressible search is a group.
- **Do**: Groups panel in the sidebar; evaluation via a group endpoint (below).
- **Check**: Scenarios below.
- **Act**: If users chiefly write facet-like queries (kind/filetype), add quick-templates in
  the panel rather than a second query language.

#### Scenario: Creating a group colors matches

- **WHEN** a user creates group "auth" with query `auth token` and the color orange
- **THEN** every resident node matching the query renders orange, and the panel shows the
  group's total match count over the whole graph

#### Scenario: Editing re-evaluates

- **WHEN** the user edits the "auth" query to `auth token refresh`
- **THEN** membership, colors and the count update without reloading the document

### Requirement: Server-side group evaluation

The server SHALL expose an endpoint that evaluates a group query and returns the matching
node ids (paged, bounded per `graph-slice-api` conventions) plus the total match count and
per-community match counts. The server SHALL also resolve an ordered group set with
first-match-wins precedence over the whole graph, returning per group its raw match count,
its effective (post-precedence) count and effective per-community counts, and the winning
group of each node id the client submits (bounded per `graph-slice-api` conventions, unknown
ids listed). Resolution SHALL be bounded before any work is done: the body SHALL be declared
`application/json` (415 otherwise) and SHALL NOT exceed 1 MiB (413, without buffering the
rest); `node_ids` SHALL be cut to the page cap before decoding (reported as truncated); at
most 16 groups SHALL be accepted (400 otherwise); and groups SHALL be evaluated in order only
while the matches evaluated so far stay under a match budget, later groups being reported
as not evaluated with an explicit budget truncation flag. The viewer SHALL color resident members from this membership,
SHALL show per-community group presence on the overview dots (so unloaded matches are
discoverable), and SHALL treat membership as stale on graph-hash change.

- **Plan**: Client-side evaluation over resident slices would silently miss every unloaded
  match — wrong on any graph that needs remote mode. Reuses
  `queryGraphWithIndexScored`.
- **Do**: One evaluation endpoint; the viewer joins membership against resident nodes and
  aggregates.
- **Check**: Scenarios below.
- **Act**: If evaluating many groups on every graph change is costly, cache evaluations by
  (graph hash, query) server-side and report the hit rate.

#### Scenario: Counts cover unloaded regions

- **WHEN** group "auth" matches 3,000 nodes of which only 200 are resident in the browser
- **THEN** the panel shows 3,000, and overview dots of communities containing matches
  indicate the group's presence even for communities never drilled into

#### Scenario: Precedence resolved over the whole graph

- **WHEN** a client resolves groups "auth" then "tests", where 41 nodes match "tests" and
  all 41 also match "auth"
- **THEN** "tests" reports 41 matches and 0 effective members, and swapping the order makes
  it report 41 effective members while "auth" loses those 41

#### Scenario: Resolve work is bounded

- **WHEN** a client resolves broad groups whose matches exceed the match budget, or posts an
  oversized body
- **THEN** evaluation stops at the budget with `truncated.match_budget` and the remaining
  groups marked `evaluated: false`, respectively the server answers 413 without reading the
  rest of the body

#### Scenario: Bounded membership pages

- **WHEN** a group matches more nodes than the server response cap
- **THEN** membership arrives paged with totals and explicit truncation, per
  `graph-slice-api` conventions

### Requirement: Group precedence and visibility semantics

When a node matches several groups, the first matching group in panel order SHALL determine
its color (Obsidian semantics); reordering groups SHALL re-color accordingly. Each group
SHALL support hide (members rendered dimmed/excluded) and isolate (only members of isolated
groups rendered, composing with active facets conjunctively). Group coloring SHALL take
precedence over community coloring while at least one group is enabled.

- **Plan**: First-match-wins is the semantics Obsidian users already know; isolate is the
  "find node groups" ask — carve the cohort out of a huge graph.
- **Do**: Precedence resolved from panel order: server-side for counts and for submitted
  node ids (`POST /api/groups/resolve`), client-side over the joined memberships when
  rendering.
- **Check**: Scenarios below.
- **Act**: If first-match-wins confuses (nodes "missing" from later groups), show
  multi-membership in the node detail panel rather than changing color semantics.

#### Scenario: First match wins

- **WHEN** node `fn_verifyToken` matches groups "auth" (position 1, orange) and "tests"
  (position 2, grey)
- **THEN** it renders orange; moving "tests" to position 1 re-renders it grey

#### Scenario: Isolate carves the cohort

- **WHEN** the user isolates group "auth" while the `code` facet is active
- **THEN** only resident nodes that are both group members and facet matches render, and the
  overview highlights only communities containing members

### Requirement: Group persistence and portability

Group definitions (name, query, color, order, hide/isolate flags) SHALL persist per graph
(keyed by graph hash) across sessions on the same browser, SHALL survive reload and
graph-hash change (definitions persist; memberships re-evaluate), and SHALL be exportable
and importable as a JSON document so a group set can be shared or versioned alongside the
corpus. The server SHALL keep one group set per graph in `query-groups.json` beside the
served `graph.json`: `GET /api/groups` returns it (an empty set when none was saved),
`GET /api/groups/export` returns it as a download, and `PUT /api/groups` validates and saves
(imports) a set, stamped with the current graph hash. Saving is the API's only write besides
cypher mutations and SHALL require the same API token; an invalid set (unsupported version,
empty name or query, non-hex color, duplicate names, more than 64 groups) SHALL be rejected
with 400 and leave the stored set unchanged.

- **Plan**: Groups are analysis artifacts; losing them on reload would make them toys.
- **Do**: localStorage keyed by hash for per-browser persistence; the file-backed store
  beside `graph.json` for sharing and versioning alongside the corpus (group sets are too
  large for the `viewer-navigation` URL hash).
- **Check**: Scenarios below.
- **Act**: If concurrent editors overwrite each other's sets, add revision checks to
  `PUT /api/groups` rather than per-user stores.

#### Scenario: Groups survive reload

- **WHEN** a user defines three groups and reloads the document
- **THEN** the three groups reappear with their colors and order, and memberships
  re-evaluate against the current graph

#### Scenario: Export and import round-trip

- **WHEN** a user exports their group set and imports it in another browser viewing the same
  graph
- **THEN** the imported panel shows the same groups in the same order with the same colors

#### Scenario: Stored set round-trips through the server

- **WHEN** a client saves three groups with `PUT /api/groups`, then reads `GET /api/groups`
- **THEN** the same three groups come back in the same order with the same colors and
  hide/isolate flags, stamped with the graph hash, and `query-groups.json` exists beside
  `graph.json`

#### Scenario: Unauthenticated or invalid saves are refused

- **WHEN** a client saves without the API token, or saves a set with a non-hex color
- **THEN** the save is refused (401/403, respectively 400) and no group set file is written
