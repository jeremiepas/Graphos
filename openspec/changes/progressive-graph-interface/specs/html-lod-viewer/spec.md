# html-lod-viewer (delta)

The unconditional inline-payload rule cannot hold at 4.4 GB of graph data. It becomes
selectable: the default stays today's embedded document, and the export can opt into a
size-conditional choice (`auto`: embedded below the threshold, remote above it) or force a
remote-mode document whose data is fetched from `graph-slice-api`. Embedded stays the default
until the viewer served by `graphos serve` can boot without an inline payload. Since `split-graphos-studio` (#282)
the viewer JavaScript, stylesheet and vendored renderer are no longer inlined by the Haskell
exporter: they belong to the `graphos-studio` bundle and the document references them by
relative URL, resolved by `graphos serve --frontend-dir`. This delta states that reality for
both modes. All other requirements of this capability (LOD phases, aggregates dataset,
physics, drill-down semantics, latency targets) are unchanged.

## MODIFIED Requirements

### Requirement: Self-contained HTML with inline data

The emitted `graph.html` SHALL by default embed all graph data (nodes, edges, community
aggregates) inline as JSON, whatever the graph size (`--html-mode embedded`). With
`--html-mode auto` it SHALL embed the data when the estimated payload is at most a
configurable threshold (`--html-embed-threshold`) and embed no graph payload above it; with
`--html-mode remote` it SHALL never embed it. The payload estimate SHALL be computed from the
node and edge counts before anything is written, so an above-threshold export never builds
the payload. A remote-mode document SHALL mark itself
(`graphos-data-mode` = `remote`, `graphos-slice-api` = `api/slice/overview`), SHALL carry an
explicit in-page message naming `graphos serve` as its requirement, and SHALL load data
exclusively from the slice endpoints. In both modes the document SHALL reference the viewer
JavaScript, stylesheet and vendored renderer by relative URL only (served by
`graphos serve --frontend-dir` from the `graphos-studio` bundle) and SHALL reference no
external origin, and the streaming-to-handle write approach SHALL be preserved to avoid
building the full HTML in memory.

#### Scenario: Default export embeds the payload

- **WHEN** the pipeline exports a graph of any size without `--html-mode`
- **THEN** the emitted `graph.html` embeds the payload inline, as before this change

#### Scenario: Below-threshold document embeds the payload

- **WHEN** the pipeline exports with `--html-mode auto` a graph whose estimated payload is at
  most the threshold
- **THEN** the emitted `graph.html` is identical to the document emitted before this change:
  the interned payload is inline and no graph data needs to be fetched

#### Scenario: HTML works without a server

- **WHEN** a below-threshold `graph.html` is opened directly via `file://` protocol with the
  `graphos-studio` viewer bundle placed beside it
- **THEN** the viewer loads and renders the overview phase without any network fetch for
  graph data

#### Scenario: Works from file:// without a server

- **WHEN** a below-threshold `graph.html` is opened from the filesystem with networking
  disabled and the viewer bundle beside it
- **THEN** the graph renders, all data is available, and zero network requests are issued

#### Scenario: No external origins referenced

- **WHEN** the emitted document (either mode) is searched for external URLs in `src` or
  `href` attributes
- **THEN** none are found

#### Scenario: Above-threshold export omits the payload

- **WHEN** the pipeline exports with `--html-mode auto` a graph whose estimated payload exceeds
  the threshold
- **THEN** the emitted document contains no embedded graph data (`_payloadData` is `null`),
  keeps its relative viewer asset references, and names `api/slice/overview` as its data
  entry point

#### Scenario: Remote document names its requirement

- **WHEN** an above-threshold document is opened from `file://` with no server reachable
- **THEN** the page shows an explicit message that this graph requires `graphos serve`,
  rather than an empty canvas or a script error

#### Scenario: CLI forces a mode

- **WHEN** the export runs with `--html-mode embedded` or `--html-mode remote`
- **THEN** that mode is emitted regardless of the payload estimate, and the run output states
  the emitted mode, the estimate and the threshold

#### Scenario: Streaming write preserves low memory

- **WHEN** the export runs on a 100K-node graph
- **THEN** the export writes header, inline payload and footer in separate handle writes, so
  peak memory does not hold the full HTML in memory
