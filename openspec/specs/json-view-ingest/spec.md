# json-view-ingest Specification

## Purpose
Accept graph-description JSON that a user, a script or an LLM produced outside the pipeline
(vis-network `{nodes, edges}` or Cytoscape.js `{elements}`), validate it against explicit
bounds, and normalize it to one canonical nodes/edges shape that `graphos serve` and the viewer
can render without running detect→extract→build→cluster.

## Requirements

### Requirement: View files live in the views directory under a safe identifier

A view SHALL be a regular file named `<id>.json` directly inside the `views/` directory of the
served output directory (`graphos-out/views/` by default). A view is persisted by placing such a
file there; this capability SHALL NOT write, rename or delete view files. The view identifier
`<id>` SHALL be the file name without its `.json` extension and SHALL match
`[A-Za-z0-9][A-Za-z0-9._-]{0,127}` with no `..` sequence: no path separator (`/`, `\`), no
leading dot, no absolute path, no NUL or other control character. A file whose name does not
yield a valid identifier, a file in a sub-directory of `views/`, a symbolic link (whatever its
target), and any entry whose resolved path is not inside the resolved `views/` directory SHALL
NOT be a view.

#### Scenario: Valid identifier names a view file

- **WHEN** `graphos-out/views/auth-hypothesis_v2.json` is a regular file
- **THEN** it is the view with id `auth-hypothesis_v2`

#### Scenario: Traversal identifiers are invalid

- **WHEN** the identifier `../graph`, `..`, `a/b`, `a\b`, `/etc/passwd`, `.hidden`, an empty
  string, a 129-character string, or a string containing `%2e%2e` after decoding to `..` is
  checked
- **THEN** each is rejected as an invalid view identifier and no file system path is built from it

#### Scenario: Symbolic links are never views

- **WHEN** `graphos-out/views/leak.json` is a symbolic link to `/etc/passwd` or to
  `graphos-out/views/real.json`
- **THEN** `leak` is not a view: it is not listed and fetching it is refused as unknown

#### Scenario: Sub-directories are not scanned

- **WHEN** `graphos-out/views/nested/x.json` exists
- **THEN** no view with id `x` or `nested/x` exists

### Requirement: View files are bounded before they are parsed

A view file SHALL be at most 8 MiB (8,388,608 bytes); a larger file SHALL be refused as too
large without being read past that bound. Before JSON decoding, the bytes SHALL be checked for
nesting depth, and a document whose arrays and objects nest deeper than 64 levels SHALL be
refused. After decoding, a view SHALL hold at most 20,000 nodes and 50,000 edges, every node
`id` and edge endpoint SHALL be at most 1,024 characters, and every label or title at most 4,096
characters; a view exceeding any bound SHALL be refused with an error naming the bound and the
measured value.

#### Scenario: Oversize file refused before parsing

- **WHEN** a view file of 8,388,609 bytes is loaded
- **THEN** loading fails with a too-large error naming the 8 MiB limit, and the file is not decoded

#### Scenario: Deep nesting refused

- **WHEN** a 2 KB view file holds 65 nested arrays (`[[[…]]]`) inside a node property
- **THEN** loading fails with an error naming the depth limit of 64

#### Scenario: Node count bound

- **WHEN** a view declares 20,001 nodes
- **THEN** loading fails with an error naming the 20,000-node limit and the count 20,001

### Requirement: vis-network shape is the canonical input

A JSON object with a `nodes` array and an optional `edges` array (absent means no edges) SHALL be
accepted as a view. Each node SHALL be an object with a non-empty string `id`; an optional string
`label`, `title`, `group`, `kind` and `source_file` SHALL be kept. Each edge SHALL be an object
with non-empty string `from` and `to`; an optional string `relation` and `label` SHALL be kept.
An optional top-level string `title` SHALL be the view title. Other fields SHALL be ignored. An optional field that is `null` SHALL count as absent, a number or boolean SHALL be kept
as its JSON text, and an object or array SHALL be refused with an error naming the field.
Identifiers are names: any non-empty string is accepted, and JSON numbers are not accepted as
identifiers.

#### Scenario: Canonical file accepted

- **WHEN** the file `{"title":"Auth","nodes":[{"id":"Login","label":"Login form"},{"id":"Session"}],"edges":[{"from":"Login","to":"Session","relation":"creates"}]}` is normalized
- **THEN** the view has title `Auth`, two nodes and one edge `Login → Session` with relation `creates`

#### Scenario: Missing edges means no edges

- **WHEN** the file `{"nodes":[{"id":"A"}]}` is normalized
- **THEN** the view has one node and zero edges

### Requirement: Cytoscape.js elements are normalized server-side

A JSON object with an `elements` key SHALL be accepted as a Cytoscape.js document, `elements`
being either an array of elements or an object with `nodes` and `edges` arrays. Each element
SHALL carry its fields in a `data` object. An element SHALL be an edge when its `group` is
`"edges"`, or, without `group`, when its `data` has both `source` and `target`; otherwise it SHALL
be a node. A node's `data.id` SHALL become `id` and `data.label`, `data.title`, `data.kind`,
`data.source_file` SHALL be kept, `data.name` SHALL be the label when `data.label` is absent or
empty, and `data.parent` (or, when it is absent, the element's `classes` — a string, or an array
of strings joined with a space) SHALL become `group`. An edge's `data.source`/`data.target` SHALL become
`from`/`to` and `data.relation`, `data.label` SHALL be kept. The result SHALL be exactly the
canonical shape, so a client never sees the Cytoscape.js form. A document with both `nodes` and
`elements` SHALL be refused as ambiguous.

#### Scenario: Flat elements array normalized

- **WHEN** `{"elements":[{"data":{"id":"a","label":"A"}},{"data":{"id":"b"}},{"data":{"id":"e1","source":"a","target":"b","relation":"calls"}}]}` is normalized
- **THEN** the view has nodes `a` (label `A`) and `b`, and one edge `a → b` with relation `calls`

#### Scenario: Grouped elements object normalized

- **WHEN** `{"elements":{"nodes":[{"data":{"id":"a"}},{"data":{"id":"b","parent":"g1"}}],"edges":[{"data":{"source":"a","target":"b"}}]}}` is normalized
- **THEN** the view equals the canonical view with nodes `a`, `b` (group `g1`) and edge `a → b`

#### Scenario: Ambiguous document refused

- **WHEN** a document has both a `nodes` array and an `elements` key
- **THEN** normalization fails with an error stating that a view uses either `nodes`/`edges` or `elements`, not both

### Requirement: Missing fields take defaults

Normalization SHALL fill a node with no `label` (or an empty one) with its `id`, an edge with no
`relation` (or an empty one) with `"related"`, and a view with no `title` with its identifier.

#### Scenario: Label defaults to id

- **WHEN** the node `{"id":"Session"}` is normalized
- **THEN** its `label` is `Session`

#### Scenario: Relation defaults to related

- **WHEN** the edge `{"from":"A","to":"B"}` is normalized
- **THEN** its `relation` is `related`

#### Scenario: Title defaults to id

- **WHEN** the view `hypothesis-1` has no `title`
- **THEN** its title is `hypothesis-1`

### Requirement: Malformed views fail with a clear error

Normalization SHALL fail, never render a partial view, when: the bytes are not JSON; the top
level is not an object; neither `nodes` nor `elements` is present; `nodes` is empty; a node or
element is not an object; a node `id` or edge endpoint is missing, empty or not a string; two
nodes share an `id`; or an edge endpoint names no node of the view. The error SHALL be one
human-readable message that never quotes the bytes of a file that is not JSON, naming the offending element by position (for example `nodes[3]`,
`edges[0].to`, `elements[5]`) and, where it exists, the offending identifier.

#### Scenario: Not JSON

- **WHEN** the bytes `{"nodes": [` or `root:x:0:0:root:/root:/bin/bash` are normalized
- **THEN** normalization fails with an error stating the file is not valid JSON, and the error contains none of those bytes

#### Scenario: Numeric id refused with position

- **WHEN** `{"nodes":[{"id":"a"},{"id":7}]}` is normalized
- **THEN** normalization fails with an error naming `nodes[1].id` and stating it must be a non-empty string

#### Scenario: Dangling edge refused

- **WHEN** `{"nodes":[{"id":"a"}],"edges":[{"from":"a","to":"ghost"}]}` is normalized
- **THEN** normalization fails with an error naming `edges[0].to` and the unknown node `ghost`

#### Scenario: Duplicate id refused

- **WHEN** two nodes have the id `a`
- **THEN** normalization fails with an error naming the duplicate id `a` and the second position

#### Scenario: Neither shape present

- **WHEN** `{"vertices":[]}` is normalized
- **THEN** normalization fails with an error stating that a view needs a `nodes` array or an `elements` key
