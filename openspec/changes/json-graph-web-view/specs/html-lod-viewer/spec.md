## MODIFIED Requirements

### Requirement: Two-phase level-of-detail rendering

The HTML viewer SHALL render the graph at a user-selected depth level — `Overview` (one dot per
community, sized by member count, colored by community), `Community` (one community expanded into
its members with internal and bridge edges), `Full` (all individual nodes, no aggregation), or
`Custom` (N-hop neighbourhood around a selected node) — defaulting to `Overview` on initial load.
The viewer SHALL NOT render all individual nodes simultaneously unless the user explicitly selects
`Full` or `Custom`. The former two-phase `currentPhase` state machine is replaced by a
multi-level depth state (see `html-depth-selector`).

The viewer SHALL render any payload with the interned node/edge shape, not only the embedded
pipeline payload: when the payload carries no community aggregates (an empty or absent
`aggregates` list, as for a view loaded through capability `html-view-selector`), the viewer
SHALL skip the overview phase and start at `Full` depth with the `Overview` and `Community`
depth options disabled, rendering the nodes flat; `Custom` SHALL remain available. Loading such a
payload SHALL reset the depth, selection, hops and facets to their initial values for that
payload, and a selection that names no node of the payload SHALL be dropped.

#### Scenario: Overview depth renders community dots only

- **WHEN** the viewer loads a graph with 104,101 nodes across its detected communities
- **THEN** the overview renders exactly one dot per community and zero individual node dots

#### Scenario: Community depth expands a single community

- **WHEN** a user selects a community dot at `Overview` depth
- **THEN** that community's members render as individual nodes with internal edges and dashed
  bridge edges to the remaining collapsed community dots

#### Scenario: Full depth requires explicit selection

- **WHEN** the viewer is at `Overview` or `Community` depth
- **THEN** the number of rendered node-level dots does not exceed the member count of the single
  expanded community, and is strictly less than the total node count for graphs with more than one
  community

#### Scenario: Overview phase renders community dots only

- **WHEN** the HTML viewer loads a graph with 78,529 nodes across 8,519 communities
- **THEN** the overview phase renders exactly one dot per community (8,519 dots) and zero individual node dots

#### Scenario: Drill-down expands a single community

- **WHEN** a user clicks a community dot in the overview phase
- **THEN** that community's members are rendered as individual node dots with their internal edges and any bridge edges to other communities, and the remaining communities stay collapsed as dots

#### Scenario: No simultaneous full-graph render

- **WHEN** the viewer is in any phase (overview or drill-down)
- **THEN** the number of rendered node-level dots SHALL NOT exceed the member count of the single expanded community plus the community dots, and SHALL be strictly less than the total node count for graphs with more than one community

#### Scenario: Payload without aggregates renders flat

- **WHEN** the viewer loads a payload with 12 nodes, 9 edges and an empty `aggregates` list
- **THEN** it renders the 12 nodes and 9 edges at `Full` depth with no community dot, and the
  `Overview` and `Community` depth options are disabled

#### Scenario: Returning to a payload with aggregates restores the overview

- **WHEN** a payload without aggregates is rendered and the embedded pipeline payload is loaded again
- **THEN** the viewer starts at `Overview` depth with one dot per community and all four depth options enabled

### Requirement: Served via graphos serve

The existing `graphos serve --dir <d> --port <p>` command (PRD §13.1) SHALL serve the LOD viewer over HTTP without modification to the static file serving. The HTML file is the same self-contained artifact whether served or opened via `file://`. When served, the same document SHALL also offer the views of `<d>/views/` through its view selector (capability `html-view-selector`); no per-view HTML file SHALL be written or served.

#### Scenario: Serve delivers the LOD HTML

- **WHEN** `graphos serve --dir graphos-out --port 8080` runs and a browser navigates to `http://localhost:8080/graph.html`
- **THEN** the two-phase LOD viewer loads and renders the overview phase

#### Scenario: Views are offered by the same document

- **WHEN** `graphos-out/views/a.json` exists and a browser opens `http://localhost:8080/graph.html`
- **THEN** the overview of the embedded graph renders first, the view selector lists `a`, and no `graphos-out/*.html` file other than `graph.html` is created
