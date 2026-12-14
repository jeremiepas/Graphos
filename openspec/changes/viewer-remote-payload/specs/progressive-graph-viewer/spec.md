## MODIFIED Requirements

### Requirement: Aggregates-first load

In remote mode the progressive (slice-based) viewer SHALL boot from the overview aggregates
endpoint alone — rendering the community-dot overview without fetching any individual nodes
or edges — and SHALL fetch community slices only when the user drills down, neighborhood
slices only on expansion/selection. The progressive viewer SHALL never request the full graph
in any mode. The static `graph.html` viewer, which needs the whole graph in memory, MAY
request the full interned payload from `GET /api/payload`; `graphos serve` SHALL refuse that
request above its payload cap (`query-http-port`), so graphs beyond it are reachable only
through the progressive viewer.

- **Plan**: The overview phase already renders purely from aggregates; remote mode makes
  that the *only* boot dependency.
- **Do**: Replace the interned-payload reads with a slice-backed data layer keyed by the
  graph hash.
- **Check**: Scenarios below.
- **Act**: If time-to-overview regresses versus the embedded small-graph path, prefetch the
  first page of the largest community in idle time and record the heuristic.

#### Scenario: Boot on a 4.4 GB graph

- **WHEN** a user opens the remote-mode viewer on a graph whose `graph.json` is 4.4 GB
- **THEN** the overview renders from the aggregates response alone, and no request for the
  full node or edge set is made at any point in the session

#### Scenario: Drill-down fetches one community

- **WHEN** the user drills into community 483
- **THEN** the viewer requests community-483 slice pages only, renders hubs-first as pages
  arrive, and displays "N of M members loaded" from the response totals

#### Scenario: Deep link fetches the addressed slice

- **WHEN** a `viewer-navigation` deep link addressing community 483 + node `mod_Auth` is
  opened in a fresh tab in remote mode
- **THEN** the viewer fetches the aggregates, then the community-483 slice (and the node's
  neighborhood if the node is outside the first pages), and restores the addressed position
  without loading any other community

#### Scenario: Static viewer on a graph above the serve cap

- **WHEN** the static viewer opens a remote-mode `graph.html` whose graph exceeds the serve cap
- **THEN** `graphos serve` answers 413 without building the payload, and the page names
  graphos-studio as the way to open the graph

### Requirement: Mode selection and export threshold

The HTML export SHALL be able to choose the viewer mode by payload size (`--html-mode auto`):
below a configurable threshold it SHALL emit today's embedded document; above it, a
remote-mode document — relative asset references, no embedded payload — plus a clear in-page
message when a remote-mode document is opened without a reachable server. A CLI flag SHALL
force either mode. Until the remote-mode viewer ships in `graphos-studio`, the default SHALL
remain the embedded document, so no existing export loses its working viewer.
Embedded-mode behavior remains exactly as specified by `html-lod-viewer`.

- **Plan**: Keeps the small-graph/file:// experience byte-compatible while making large
  graphs possible at all.
- **Do**: Threshold check in the HTML export (`--html-mode embedded|auto|remote`, default
  `embedded`; `--html-embed-threshold`, default 32 MiB of estimated payload at 200 B/node +
  24 B/edge, used by `auto`);
  remote documents carry the serve origin relative-path convention already used by the query
  navigator (`graphos-slice-api` = `api/slice/overview`) and name the static viewer's payload
  endpoint (`graphos-payload-api` = `api/payload`).
- **Check**: Scenarios below.
- **Act**: Record the chosen default threshold in the design doc after measuring parse-time
  on reference hardware; revisit if browsers move.

#### Scenario: Small graph stays self-contained

- **WHEN** the pipeline exports a graph with the default mode, or with `--html-mode auto` and a
  payload below the threshold
- **THEN** the emitted `graph.html` embeds the payload and works opened from `file://` with
  no server, unchanged from today

#### Scenario: Large graph exports remote-mode

- **WHEN** the pipeline exports with `--html-mode auto` a graph whose payload exceeds the
  threshold
- **THEN** the emitted document contains no embedded payload, names both the aggregates
  endpoint and the payload endpoint, boots under `graphos serve` (the static viewer from the
  payload endpoint, the progressive viewer from the aggregates endpoint), and shows an
  explicit "needs graphos serve" message when opened from `file://`
