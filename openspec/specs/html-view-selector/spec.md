# html-view-selector Specification

## Purpose
A view selector inside the single `graph.html` document that lists the views `graphos serve`
discovered and renders the chosen one on the existing viewer canvas, while a document opened
from `file://` or served without views keeps behaving exactly as before.

## Requirements

### Requirement: Document carries a hidden selector mount and a relative selector script

The emitted `graph.html` (embedded and remote modes) SHALL contain, in its header controls, a
view-selector element that is hidden by default (a `<select>` with id `viewSelect` inside a
container with id `viewSelector` carrying the `hidden` attribute), and SHALL load the selector
script by relative URL (`view-selector.js`) after the viewer script. The document SHALL NOT
contain the selector's JavaScript inline and SHALL reference no external origin.

#### Scenario: Mount and script reference present

- **WHEN** `graph.html` is exported
- **THEN** it contains `id='viewSelector'` with the `hidden` attribute, `id='viewSelect'`, and `<script src='view-selector.js'></script>` after `<script src='viewer.js'></script>`

#### Scenario: Selector code is not inlined

- **WHEN** the emitted document is searched for the selector's functions
- **THEN** none are found; only the relative script reference is present

### Requirement: Selector stays inert without a view catalog

The selector SHALL issue no request and stay hidden when the document is opened from `file://`.
Served over HTTP(S), it SHALL request `api/views` relative to the document once at load; when
that request fails, answers a non-200 status, answers a body that is not a catalog, or lists no
view, the selector SHALL stay hidden and the embedded pipeline graph SHALL render exactly as
without the selector. The selector SHALL NOT delay the first render of the embedded graph.

#### Scenario: file:// stays usable

- **WHEN** `graph.html` is opened from `file://` with the viewer bundle beside it
- **THEN** the embedded graph renders, the selector is hidden, and no request to `api/views` is made

#### Scenario: Server without views

- **WHEN** `graph.html` is served by `graphos serve` whose output directory has no `views/`
- **THEN** `api/views` answers an empty catalog, the selector stays hidden, and the embedded graph renders as before

#### Scenario: Server without the API

- **WHEN** `graph.html` is served by `graphos serve --no-api` (so `api/views` answers 404)
- **THEN** the selector stays hidden and the embedded graph renders as before

### Requirement: Selector lists the pipeline graph and the discovered views

When the catalog lists at least one view, the selector SHALL become visible with a first entry
for the embedded pipeline graph (selected on load) followed by one entry per catalog entry in
catalog order, labelled with the view title and its node and edge counts. An invalid catalog
entry SHALL be listed disabled, with its error as the entry's tooltip. Titles, identifiers and
error messages SHALL be inserted as text, never interpreted as markup.

#### Scenario: Views listed after the pipeline graph

- **WHEN** the catalog lists `a` (title `Alpha`, 3 nodes, 2 edges) and `broken` (invalid)
- **THEN** the selector shows the pipeline-graph entry selected, then `Alpha (3 nodes, 2 edges)`, then a disabled `broken` entry whose tooltip is its error

#### Scenario: Markup in titles is inert

- **WHEN** a view's title is `<img src=x onerror=alert(1)>`
- **THEN** the entry shows that text literally and no element is created from it

### Requirement: Selecting a view renders it on the existing viewer

Selecting a view SHALL fetch `api/view?id=<id>` (identifier URL-encoded) and, on a 200
response, render the returned nodes and edges with the same viewer: the same canvas, search,
facets, node detail panel and depth selector operate on the view's nodes and edges, the header
title shows the view title, and the header statistics show the view's node and edge counts. A
node's `group` SHALL be shown as its kind. No per-view HTML document SHALL be generated or
loaded. When the fetch fails or answers a non-200 status, the selector SHALL show the error
message, revert to the previously rendered entry, and leave that rendering untouched. Selecting
the pipeline-graph entry SHALL render the embedded payload again.

#### Scenario: View replaces the canvas content

- **WHEN** the user selects `Alpha` and `api/view?id=a` answers 3 nodes and 2 edges
- **THEN** the canvas shows those 3 nodes and 2 edges, the header title reads `Alpha`, and searching for a node label of the view finds it

#### Scenario: Failed fetch keeps the current rendering

- **WHEN** the user selects a view and `api/view` answers 422 with an error message
- **THEN** the message is shown next to the selector, the selector returns to the previous entry, and the canvas keeps the previous graph

#### Scenario: Back to the pipeline graph

- **WHEN** a view is rendered and the user selects the pipeline-graph entry
- **THEN** the embedded pipeline graph renders again at its default depth
