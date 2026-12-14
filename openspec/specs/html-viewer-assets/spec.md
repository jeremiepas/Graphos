# html-viewer-assets Specification

## Purpose
Make the viewer editable and testable. Today 675 lines of CSS and JavaScript live as Haskell
string literals inside a 983-line module (`HTML.hs:60–173` for `<head>` and CSS,
`HTML.hs:176–804` for the application), with no linting, no formatting, no tests, and a renderer
loaded from an unpinned CDN URL (`HTML.hs:68`). The consequences are visible in the file: three
near-identical vis-network `options` blocks (`:352–384`, `:429–470`, `:713–754`), options placed
in the wrong section, and emitted CSS classes with no matching rules.

## Requirements

### Requirement: The renderer is vendored, not fetched from a CDN

The rendering library SHALL be vendored at a pinned version in the `graphos-studio` repository and served from the local `graphos serve` origin. The served document SHALL NOT reference any external CDN origin, and the vendored library's license SHALL be recorded alongside it. The renderer is no longer embedded into the emitted document; it is served at runtime.

#### Scenario: No external references

- **WHEN** the served document is searched for `http://` or `https://` in `src`/`href` attributes pointing at a CDN
- **THEN** none are found; the only network origin is the local `graphos serve` server

#### Scenario: Offline open works

- **WHEN** the document is served by the local `graphos serve` origin with no external network available
- **THEN** the graph renders and no request beyond the local origin is attempted

#### Scenario: Renderer version is pinned and recorded

- **WHEN** the vendored renderer is inspected
- **THEN** its version is recorded in the repository along with its license file, and the served document reports that version in a comment or meta tag

### Requirement: Renderer options are defined once

Renderer configuration SHALL be defined in exactly one object in the viewer source, with per-depth
differences expressed as overrides of that object. Interaction options SHALL be placed in the
section the renderer expects.

- **Plan**: Three near-identical `options` literals exist (`HTML.hs:352–384`, `:429–470`,
  `:713–754`), and `hideEdgesOnDrag`/`hideEdgesOnZoom` sit inside `physics` (`:458–459`,
  `:742–743`) instead of `interaction`, so the documented anti-freeze mitigation required by
  `html-lod-viewer/spec.md:44` is inert.
- **Do**: Single base options object plus named overrides; move the interaction keys.
- **Check**: Scenarios below.
- **Act**: Add a lint rule or test asserting a single options definition so duplication cannot
  reappear.

#### Scenario: One options definition

- **WHEN** the viewer source is searched for renderer options objects
- **THEN** exactly one base definition exists, and each depth level applies a named override of it

#### Scenario: Drag optimisation is active

- **WHEN** the viewer renders at any depth
- **THEN** `hideEdgesOnDrag` and `hideEdgesOnZoom` are set within the interaction section and take
  effect during pan and zoom

### Requirement: Emitted CSS covers every emitted class

Every CSS class name written by the viewer JavaScript SHALL have a matching rule in the viewer
stylesheet.

- **Plan**: `renderApiResults` emits `.search-verdict` (`HTML.hs:565`), `.search-suggestions`
  (`:568`) and `.result-item.scored` (`:572`), none of which appear in the stylesheet
  (`HTML.hs:69–120`), so API search results render unstyled.
- **Do**: Add the missing rules; add a test that cross-checks class names against the stylesheet.
- **Check**: Scenario below.
- **Act**: Keep the cross-check test in CI so new classes cannot ship unstyled.

#### Scenario: No unstyled classes

- **WHEN** the class names used in the viewer JavaScript are compared with the selectors in the
  viewer stylesheet
- **THEN** every used class has at least one matching rule

### Requirement: The generated document is syntactically valid and tested

The build SHALL include automated tests over a generated document produced from a non-empty
graph, covering payload shape, budget conformance and JavaScript syntax validity.

- **Plan**: The only existing test module builds an *empty* graph and asserts label fallback
  (`tests/Graphos/Infrastructure/Export/HTMLSpec.hs`, 37 lines); both prior HTML changes waived
  viewer tests, and the resulting defects shipped.
- **Do**: Add golden-file and property tests plus a syntax check of the emitted script.
- **Check**: Scenarios below; `cabal test` green.
- **Act**: Every viewer defect fixed after this change gains a regression test in the same suite.

#### Scenario: Non-empty graph is exercised

- **WHEN** the test suite runs
- **THEN** at least one test exports a graph with nodes, edges and communities and asserts on the
  emitted document

#### Scenario: Emitted script parses

- **WHEN** the emitted document's script content is parsed by a JavaScript parser
- **THEN** parsing succeeds with no syntax errors

#### Scenario: Golden payload shape is pinned

- **WHEN** the payload projection changes in a way that alters emitted keys
- **THEN** the golden test fails, requiring the change to be acknowledged explicitly

### Requirement: Viewer CSS and JavaScript are served at runtime from the frontend repository

Viewer CSS and JavaScript SHALL live in source files owned by the `graphos-studio` repository and SHALL be served by `graphos serve` at runtime. The Haskell exporter SHALL NOT contain viewer CSS or JavaScript as string literals and SHALL NOT embed viewer assets into the binary at compile time.

#### Scenario: No viewer code in the Haskell module

- **WHEN** the Haskell exporter module is searched for JavaScript statements or CSS rules
- **THEN** none are found; the module contains only document assembly and payload projection

#### Scenario: Viewer edits take effect on serve

- **WHEN** the viewer source is modified in the `graphos-studio` repository and `graphos serve` is run against the published bundle
- **THEN** the served document uses the modified viewer without rebuilding the Haskell binary
