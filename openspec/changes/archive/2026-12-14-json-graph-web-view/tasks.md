## 1. Domain: view types and normalization (Graphos)

- [x] 1.1 Add `Graphos.Domain.View` with `ViewId` (smart constructor `mkViewId`, the only constructor exported), `ViewNode`, `ViewEdge`, `ViewGraph`, `ViewError`, `ViewLimits`/`defaultViewLimits`; verify `cabal build` and that `Graphos.Domain.View` imports no `Graphos.Infrastructure` module
- [x] 1.2 Implement `mkViewId` per json-view-ingest; verify `ViewSpec` accepts `auth-hypothesis_v2` and refuses `../graph`, `..`, `a/b`, `a\b`, `/etc/passwd`, `.hidden`, empty, 129 chars, control characters
- [x] 1.3 Implement the string-aware nesting-depth scan and the byte bound; verify `ViewSpec` refuses depth 65, accepts depth 64, and is not fooled by brackets inside strings or escaped quotes
- [x] 1.4 Implement `normalizeView` for the vis-network shape with defaults (label←id, relation←"related", title←id) and element-positioned errors (not JSON, not object, missing shape, empty nodes, non-string/empty id, duplicate id, dangling endpoint, both shapes); verify each error case and each default in `ViewSpec`
- [x] 1.5 Implement Cytoscape.js normalization (flat `elements` array and `{nodes, edges}` object, `group` / source+target edge detection, `parent`/`classes` → group); verify `ViewSpec` shows both Cytoscape forms normalize to the same `ViewGraph` as the equivalent canonical file
- [x] 1.6 Implement count and length bounds (20,000 nodes, 50,000 edges, 1,024-char ids, 4,096-char labels) and canonical `ToJSON`; verify bound errors name limit and value, and the JSON round-trip of a normalized view normalizes to itself

## 2. Use case: catalog summaries (Graphos)

- [x] 2.1 Add `Graphos.UseCase.IngestView` with `ViewSummary`, `summarizeView` and `catalogJSON` (sorted, 200-entry cap, `truncated`, `source` = `views/<id>.json`); verify `IngestViewSpec` covers a valid entry, an invalid entry (`valid: false`, `error`, no counts), ordering and truncation

## 3. Infrastructure: view endpoints (Graphos)

- [x] 3.1 Add `Graphos.Infrastructure.Server.ViewAPI` with `ViewCatalog` (`newViewCatalog`), safe listing (regular files only via `lstat`, valid ids, no sub-directories, canonical path inside `views/`) and bounded read (size check then limit+1 read); verify `ViewAPISpec` lists only `ok` among `ok.json`, a symlink, `.hidden.json`, `notes.txt`, `sub/`
- [x] 3.2 Implement `GET /api/views` with the (size, mtime) summary cache and `GET /api/view?id=` with 400/404/413/422/200; verify `ViewAPISpec`: list, fetch canonical and Cytoscape files, traversal ids (`../graph`, `%2e%2e%2fgraph`, `/etc/passwd`, `a%2Fb`) → 400, escaping symlink → 404, oversize → 413, malformed → 422, unknown → 404, missing directory → empty catalog
- [x] 3.3 Apply the read origin policy and preflight (export `preflightResponse` from `QueryAPI`) and 405 for other methods; verify `ViewAPISpec`: refused origin gets no allow-origin and `Vary: Origin`, loopback origin echoed, `OPTIONS` from a refused origin → 403, `POST`/`PUT` → 405
- [x] 3.4 Route `/api/views` and `/api/view` in `Static.serveApp` (default and `--api-only`; 404 under `--no-api`), create the catalog in `startServeServer` from `--dir`/`views`; verify through `serveAppGuarded` in `ViewAPISpec` that a rebinding `Host` gets 403 before the route runs and that `--no-api` answers 404

## 4. Document markup (Graphos)

- [x] 4.1 Add the hidden `#viewSelector`/`#viewSelect` mount to the header controls and `<script src='view-selector.js'></script>` after `viewer.js` in both modes; verify `HTMLSpec`: mount present with `hidden`, script order, no external origin, no selector code inlined, the viewer-asset boundary test still passes

## 5. Viewer: re-bootable payload, flat degradation, selector (graphos-studio)

- [x] 5.1 In `assets/viewer/viewer.js`, move the payload expansion and indexes into `loadPayload(payload)`, expose `window.graphosViewer.loadPayload`, start at `Full` with `Overview`/`Community` disabled when `aggregates` is empty; verify `node --check` and the node unit test of the degradation rule
- [x] 5.2 Add `assets/viewer/view-selector.js`: inert on `file://` and on catalog failure/empty, lists pipeline entry + views (invalid disabled, text-only insertion), fetches `api/view`, converts with `viewToPayload`, reverts on error; verify `node --test tests/viewer/*.test.js` covers `viewToPayload`, label/kind mapping, and the inert conditions
- [x] 5.3 Open the graphos-studio PR referencing the Graphos PR; verify the PR exists

## 6. Documentation and verification

- [x] 6.1 Document `/api/views`, `/api/view`, limits and status codes in the `serve` section of `docs/reference/cli.md`; add the how-to `docs/workflows/19-view-files.md` (drop a view file, both shapes, defaults, errors) and link it from `docs/workflows/README.md`; verify the links resolve
- [x] 6.2 Add a CHANGELOG `Unreleased` entry; verify it names both endpoints and the graphos-studio dependency
- [x] 6.3 Run `devenv shell -- bash -c 'cabal build all && cabal test graphos-test'` in the worktree; verify it is green and `openspec validate json-graph-web-view --strict` passes
