# graph-json-contract Specification

## Purpose

Define `graph.json` as a versioned, tolerantly-read interchange format so that graphs produced
by a different Graphos version, by a partially completed run, or by an external tool can be
loaded by the query family. Today the loader is strict and unversioned: a single unknown enum
value or missing top-level key aborts the whole decode (`UseCase/Load.hs:42–71`, `:89–97`;
`Domain/Types/Edge.hs:48–52`; `Domain/Types/Node.hs:53–62`, `:123–136`), and
`community_aggregates` is written (`Infrastructure/Export/IncrementalJSON.hs:104–107`) but never
read back.

## Requirements

### Requirement: graph.json declares a schema version

Every `graph.json` written by Graphos SHALL contain a top-level `schema_version` string. The
loader SHALL accept a file without `schema_version` as the pre-versioning baseline, and SHALL
refuse a major version it does not implement with a single actionable error naming the file, the
found version and the supported range.

#### Scenario: Written graphs carry a version

- **WHEN** the pipeline exports `graph.json`
- **THEN** the document contains a top-level `schema_version`

#### Scenario: Legacy graphs still load

- **WHEN** a `graph.json` produced before this change (no `schema_version`) is loaded
- **THEN** the load succeeds and is treated as the baseline version

#### Scenario: Unsupported major version fails clearly

- **WHEN** a `graph.json` declares a major version greater than the one implemented
- **THEN** the load fails with one error naming the path, the found version and the supported
  range, and does not emit a decoder-internal message

### Requirement: Unknown enum values degrade instead of aborting

The loader SHALL map an unknown `relation` to `inferred` and an unknown `file_type` to `code`,
each recorded as a counted warning, instead of failing the decode. A `--strict-graph` flag SHALL
restore fail-fast behaviour for producers that want to validate their output.

#### Scenario: Unknown relation is degraded and counted

- **WHEN** a graph contains an edge with `"relation": "re_exports"`
- **THEN** the load succeeds, the edge is present with relation `inferred`, and the run reports
  one degraded-relation warning

#### Scenario: Unknown file type is degraded and counted

- **WHEN** a node declares `"file_type": "other"`
- **THEN** the load succeeds, the node's file type is `code`, and the run reports one
  degraded-file-type warning

#### Scenario: Strict mode still fails

- **WHEN** the same graph is loaded with `--strict-graph`
- **THEN** the load fails, naming the offending value and the node or edge id

### Requirement: Optional node fields and top-level sections

`source_file` SHALL be optional on a node (absent or `null` is accepted and rendered as an empty
location). The top-level `communities`, `cohesion` and `god_nodes` sections SHALL be optional and
default to empty when absent, so an un-clustered or partially written graph still loads for
query purposes.

#### Scenario: Node without a source file loads

- **WHEN** a graph contains a node with `"source_file": null` (for example a synthetic external
  package node)
- **THEN** the load succeeds and the node is queryable

#### Scenario: Un-clustered graph loads

- **WHEN** a graph produced with clustering disabled has no `communities`, `cohesion` or
  `god_nodes` keys
- **THEN** the load succeeds with empty community data and `graphos query` returns node results

#### Scenario: Node-level defects are skipped, not fatal

- **WHEN** a graph contains 100 nodes of which 2 are malformed beyond degradation
- **THEN** the load succeeds with 98 nodes and reports 2 skipped nodes

### Requirement: Reader and writer key sets are symmetric

Every top-level key written by the exporter SHALL be read back by the loader, and every key the
loader requires SHALL be written unconditionally by the exporter. `community_aggregates` SHALL
round-trip.

#### Scenario: Round-trip preserves all top-level sections

- **WHEN** a clustered graph is exported and immediately re-loaded
- **THEN** nodes, edges, communities, cohesion, god nodes, community labels, compositions and
  community aggregates are all present after the round-trip, with the same counts as written

#### Scenario: Externally produced graph is queryable

- **WHEN** a graph produced by `scripts/subgraph_from_patterns.py` from an existing
  `graph.json` is passed via `--graph`
- **THEN** `graphos query`, `graphos explain` and `graphos neighbors` operate on it without
  schema errors

### Requirement: Mutated graphs persist under the same versioned schema

The writer SHALL emit the same versioned schema as the pipeline (top-level
`schema_version` unchanged, `nodes`/`edges` plus the existing top-level sections)
when mutations are explicitly persisted to `graph.json` (capability `cypher-mutation`),
copying the previous file to a timestamped backup first.
Mutation-only changes SHALL ride existing fields: extra node labels in each
node's `extra` object (`extra_labels`), non-model properties in node/edge
`extra`, and model fields (label/kind, source_file, weight, confidence, ...)
written in place. Derived sections (`communities`, `cohesion`, `god_nodes`,
`community_aggregates`) SHALL be carried over from the loaded file, with node
degrees and adjacency recomputed.

#### Scenario: persisted mutation keeps schema version

- **WHEN** a mutated graph is written back to `graph.json`
- **THEN** the document contains the same top-level `schema_version` it was loaded with and loads successfully via the standard reader

#### Scenario: extra labels and properties round-trip

- **WHEN** a node with an added extra label and a `SET` non-model property is persisted and reloaded
- **THEN** the extra label and the property are visible to Cypher queries after the reload

#### Scenario: backup precedes write

- **WHEN** persistence overwrites an existing `graph.json`
- **THEN** a `graph.json.bak-<timestamp>` copy of the pre-mutation file exists before the write completes

### Requirement: null_model top-level section

The exporter SHALL write a top-level `null_model` string key recording which
configuration null model the weighted modularity baseline used
(`degree_config_undirected` for the default undirected configuration model,
`degree_config_directed` for the directed variant). The key is additive: legacy
graphs without it load as before.

#### Scenario: Clustered export carries null_model

- **WHEN** a clustered graph is exported with the default analysis
- **THEN** the JSON contains `"null_model": "degree_config_undirected"` alongside `communities`, `cohesion` and `god_nodes`

### Requirement: Intent relation vocabulary

The edge relation vocabulary SHALL include `tests` (a test exercises its target) and
`maps` (parallel-structure correspondence, e.g. schema field to contract field)
alongside the existing thirteen relations, with the same lowercase text encoding in
JSON, and graph.json documents containing them SHALL load in every graphos consumer.
Consumers built before this change SHALL tolerate the new relations per the
tolerant-decode default (`--strict-graph` reserved for explicit strictness).

- **Plan**: `covered` needs `tests`; `parallel` needs `maps`; the tolerant/strict split
  already exists in the loaders.
- **Do**: Extend `Relation` + `relationToText`/`textToRelation`; round-trip Hspec cases.
- **Check**: Scenario below.
- **Act**: Keep `renderCommandReference` as the single external registry of relations.

#### Scenario: New relations load everywhere

- **WHEN** a graph.json containing `tests` and `maps` edges is queried via
  `graphos cypher` and loaded by the studio
- **THEN** both consumers read the edges with their relation intact and no strict-mode
  failure occurs in tolerant mode

### Requirement: Optional node body hash

The node shape SHALL admit an optional `body_hash` string — the SHA256 of the symbol's
source span. A missing `body_hash` SHALL load as absent, documents written before this
change SHALL load unchanged, and identical span bytes SHALL yield the identical hash
across runs.

- **Plan**: The "body changed, signature stable" discharge rule needs content identity
  at node granularity; the file-level SHA256 cache machinery already exists.
- **Do**: Optional field on `Node` + JSON round-trip; hashing reuses the FileSystem
  cache implementation.
- **Check**: Scenarios below.
- **Act**: If other consumers want span-level dedup, promote the field to the docs of
  the contract rather than inventing a second hash.

#### Scenario: Legacy graphs load without the field

- **WHEN** a graph.json produced before this change is loaded
- **THEN** the load succeeds and every node's body hash is absent

#### Scenario: Hash is deterministic

- **WHEN** two exports run over an unchanged file
- **THEN** every symbol node carries the same `body_hash` in both

### Requirement: community_hierarchy top-level section

`graph.json` SHALL carry an optional top-level section `community_hierarchy` when a Bunch hierarchy
with more than one level was built. It SHALL hold the level whose clusters are the communities
(`community_level`) and a list `levels`, lowest first, where each entry has its number (`level`),
its number of clusters (`clusters`), its MQ (`mq`), and `parents`: for every cluster id of the
level, the id of the cluster that contains it at the next level (absent on the last level). The
section SHALL be absent when one level was built. A reader SHALL treat an absent section as "no
hierarchy" and SHALL load a graph that has the section without needing it; the reader and the
writer SHALL agree on its keys (requirement "Reader and writer key sets are symmetric").

#### Scenario: A graph with three levels

- **WHEN** a build keeps three levels with 45, 14 and 5 clusters and uses level 1 for the
  communities
- **THEN** `community_hierarchy.community_level` is 1, `levels` has three entries with those cluster
  counts, the first has 45 entries in `parents` with values below 14, the second 14 with values
  below 5, and the third has no `parents`

#### Scenario: A graph with one level

- **WHEN** a build uses Bunch with the default options
- **THEN** `graph.json` has no `community_hierarchy` key

#### Scenario: An older reader and a newer graph

- **WHEN** a graph that has the section is loaded by `graphos query`
- **THEN** the load succeeds and the query answers as it does without the section

#### Scenario: The cluster of a file at any level

- **WHEN** a file node has community 12 in a graph whose `community_level` is 1
- **THEN** its cluster at level 2 is `levels[0].parents["12"]`, and at level 3 the parent of that
