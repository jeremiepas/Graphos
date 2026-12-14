## Context

See proposal.md (Why). Three facts about the current code shape the approach:

- `graph.html` is assembled by `Graphos.Infrastructure.Export.HTML` from markup plus an inline
  interned payload (`const _payloadData = {strings, files, kinds, relations, nodes, edges,
  aggregates}`); the viewer itself (`viewer.js`, `viewer.css`, vendored vis-network) lives in
  the **graphos-studio** repository since `split-graphos-studio` and is served at runtime by
  `graphos serve --frontend-dir`. `HTMLSpec` forbids viewer JavaScript or CSS as string literals
  in the Haskell module. Any client-side behaviour (the selector, the no-aggregates degradation)
  therefore lands in graphos-studio, and the Haskell side owns only markup, the script reference,
  and the HTTP contract.
- `viewer.js` reads `_payloadData` once at top level into `const`s and builds its indexes from
  it; it cannot render a second payload without a small refactor.
- `graphos serve` already wraps every request in `hostGuard` and applies the read origin policy
  of `OriginPolicy` (PR #387) to static files and `/api/*`. `graphos-out/views/*.json` is
  already reachable as static files through the traversal-guarded `firstExisting`; this change
  adds no new raw-file exposure, only a parsed, bounded API on top.

## Goals / Non-Goals

**Goals:**

- Pure, total normalization of two input shapes into one canonical view type, with bounded cost
  on hostile input.
- Two read-only endpoints that cannot be steered outside `views/` and cannot be used to exhaust
  memory.
- A selector that is invisible and request-free wherever it cannot work (`file://`, `--no-api`,
  no views), so the existing document behaviour is preserved byte-for-byte in those cases.

**Non-Goals:**

- Writing view files (no `PUT`/`POST`, no CLI `graphos view add`); LLM tool-call persistence is
  deferred per the proposal.
- Community detection or layout for views; views render flat.
- Encoding the selected view in the URL (the concurrent `viewer-navigation` change owns the URL
  hash; see Open Questions).

## Decisions

### D1 — Layering: Domain parses, Infrastructure touches the file system

- `Graphos.Domain.View`: `ViewId` (smart constructor, only way to build one), `ViewNode`,
  `ViewEdge`, `ViewGraph`, `ViewError`, `ViewLimits`, the byte-level depth scan, and
  `normalizeView :: ViewLimits -> ViewId -> ByteString -> Either ViewError ViewGraph`. Pure.
- `Graphos.UseCase.IngestView`: catalog entry construction (`ViewSummary` from an id, a byte
  count and a normalization result) and the catalog JSON/ordering/truncation; pure.
- `Graphos.Infrastructure.Server.ViewAPI`: directory listing, safe resolution, bounded reads,
  the (size, mtime, ctime, inode) cache and the two WAI handlers.

*Alternatives:* everything in the server module (rejected: the normalization must be unit-tested
without IO and reused by a future ingest CLI/MCP tool); a `FromJSON ViewGraph` instance via
Aeson's parser (rejected: Aeson's error paths are not position-precise enough for the
`nodes[3].id` messages the spec requires, and the dangling-edge / duplicate-id checks are
whole-document checks anyway).

### D2 — View id is validated before any path is built

`mkViewId` accepts only `[A-Za-z0-9][A-Za-z0-9._-]{0,127}` without `..`, so `<views>/<id>.json`
built from a `ViewId` names an entry directly inside `views/`: there is no separator to climb out
with. That entry is then opened with `O_NOFOLLOW` (see below), so a symbolic link in that last
component is refused whatever its target. There is no separate canonical-path check:

- The `views/` directory itself (and its parents) are resolved as the operator configured them.
  A `views` that is a symbolic link or a bind mount is followed on purpose: it is chosen by
  whoever starts `graphos serve`, like `--dir`, not by the content of the directory.
- Hard links are out of scope. A hard link inside `views/` is a regular file on the same
  filesystem; creating one to a file needs that file to be accessible to its creator (and
  `fs.protected_hardlinks` requires ownership or read/write access), so whoever can plant it could
  already read the target. Graphos serves it like any other view file.

Listing applies the same name filter and an `lstat` (regular files only), so the catalog and the
fetch agree on what a view is; the fetch re-checks everything on the opened descriptor.

*Alternatives:* reuse `firstExisting` (rejected: it follows symlinks that stay inside the root
and allows sub-paths); allow symlinks that resolve inside `views/` (rejected as the conservative
choice — no use case requires them, and refusing them removes a TOCTOU class).

Content is read only through one function that opens `<views>/<id>.json` with
`O_NOFOLLOW | O_NONBLOCK`, runs `fstat` on the opened descriptor (regular file, size within the
limit) and reads at most the `fstat` size plus one byte from that descriptor (a file that grew past
the limit meanwhile is refused). At most four `/api/view` reads run at once. The listing's `lstat` only filters
candidates and keys the cache; it never decides what is read, so swapping an entry for a symbolic
link or a FIFO between listing and reading cannot leak or block (no check-then-open race). Error
bodies use fixed messages (no exception text, no path), and the not-JSON error never quotes the
decoder's message, which would echo the file's bytes.

### D3 — Bounds before work

| Bound | Value | Where enforced |
|---|---|---|
| File size | 8 MiB | `lstat` size check, then a read of at most limit+1 bytes (guards a file growing between stat and read) |
| Nesting depth | 64 | linear byte scan (string- and escape-aware) before `eitherDecodeStrict` |
| Nodes / edges | 20,000 / 50,000 | after decode, before indexing |
| id / endpoint length | 1,024 chars | per element |
| label / title length | 4,096 chars | per element |
| Catalog entries | 200 (sorted, `truncated`) | listing |

The depth scan exists because Aeson decodes nesting recursively into a `Value`; an 8 MiB file of
`[` would otherwise allocate millions of nested vectors. Sizes are chosen so the largest accepted
view stays two orders of magnitude below the pipeline graphs the viewer already handles and so a
fully-valid catalog (200 × 8 MiB) is only ever decoded once thanks to the cache.

*Alternatives:* streaming parser with depth limit (rejected: new dependency); a per-request
total-bytes budget for the catalog instead of a cache (rejected: makes counts disappear under
load, confusing).

### D4 — Catalog cache keyed by (size, mtime, ctime, inode)

`ViewCatalog` holds an `IORef (Map ViewId (FileMeta, ViewSummary))`. Each `/api/views` lists the
directory, filters valid names and keeps the first 201 before any per-entry system call, `lstat`s
those, and re-normalizes only entries whose size, mtime, ctime or inode changed (so a `chmod` or a
replacement by rename invalidates the entry); vanished entries are dropped. Non-regular entries
are dropped after the cap, so a directory holding more than 200 valid names of which some are
links or FIFOs may list fewer than 200 views while reporting `truncated`; filtering them first would
cost one `lstat` per name in the directory, which the cap exists to bound.
`ViewSummary` has only strict fields (title copied, counts evaluated) and is `evaluate`d before it
is cached, so no decoded graph survives a scan and the cache is O(entries). Cold scans are
serialized by an `MVar`, so concurrent catalog requests cannot decode many 8 MiB files at once. `/api/view` always reads and normalizes the file
(bounded by D3) so it never serves a stale body.

### D5 — Status codes

400 invalid/missing id (never touches the FS), 404 unknown / symlink / escaping, 413 over the
byte limit, 422 malformed or over a content bound, 405 for non-GET, 200 otherwise. Error bodies
are `{"error": …, "id": …}`. 404 deliberately does not distinguish "symlink" from "absent", so
the endpoint cannot be used to probe the file system.

### D6 — Routing and access policy reuse

`serveApp` routes `["api","views"]` and `["api","view"]` to the ViewAPI application before the
query API; both sit inside `hostGuard` (via `serveAppGuarded`) and use `requestPolicy` +
`rewriteOriginHeaders` exactly like the other read routes, and `OPTIONS` reuses the query API's
`preflightResponse` (exported for this). `--no-api` routes nothing under `/api`, so the view
routes 404 there; `--api-only` keeps them. The views directory is `--dir`/`views` in every mode.

*Alternative:* thread the catalog through `SharedLoad` into `apiAppRef` (rejected: couples graph
state with an unrelated directory and grows a central module the concurrent changes also edit).

### D7 — Rendering: same viewer, re-bootable payload, conversion in the browser

The proposal requires reusing the existing renderer with no per-view HTML. In graphos-studio:

- `viewer.js`: the payload expansion and the index construction move into one
  `loadPayload(payload)` function (called at boot with `_payloadData`); a small public hook
  `window.graphosViewer = { loadPayload, ... }` resets state for the new payload and re-renders.
  When `aggregates` is empty the initial depth is `Full` and the `Overview`/`Community` options
  are disabled (html-lod-viewer delta). The change is confined to the expansion block and one
  block at the end of the file, to keep the merge with `viewer-navigation` mechanical.
- `view-selector.js` (new file, separate from `viewer.js`): fetches `api/views`, fills the
  hidden `#viewSelect`, and on change fetches `api/view?id=…`, converts the canonical view to
  the interned payload (`viewToPayload`, a pure function exported for tests) and calls
  `graphosViewer.loadPayload`. Group → kind; source_file → file; aggregates `[]`.
- Haskell `HTML.hs`: only the hidden mount markup and `<script src='view-selector.js'>` after
  `viewer.js`. An older bundle without `view-selector.js` yields one harmless 404 and the
  document behaves as before.

*Alternatives considered:*

| Alternative | Rejected because |
|---|---|
| Server renders `graph.html?view=<id>` with the view payload | Generates per-view HTML (proposal forbids it) and duplicates document assembly in the request path |
| Synchronous XHR / `document.write` before `viewer.js` | Deprecated APIs, blocks the main thread, still needs a viewer change |
| Selector draws its own vis-network on `#graph` | Search, facets and detail panel would keep showing the pipeline graph — two inconsistent viewers |
| Server returns the interned payload | Couples the public endpoint to a private viewer format; the canonical shape is what other clients want |
| Selector JS inline in `HTML.hs` | Violates the viewer-asset boundary enforced by `HTMLSpec` |

### D8 — Ambiguities resolved conservatively

- "persist under `graphos-out/views/<id>.json`" (proposal, json-view-ingest): read as "a view is
  persisted by placing the file there"; Graphos writes nothing in this change.
- "id/from/to being strings (names allowed)": numbers are refused rather than coerced.
- Dangling edge endpoints and duplicate ids are errors, not silently dropped or merged.
- Symbolic links are refused even when they point inside `views/`.
- Only listed display fields are kept; unknown fields are dropped from the normalized output.

## Risks / Trade-offs

- [Cross-repository delivery: the selector and the degradation ship in graphos-studio] →
  the Haskell side degrades gracefully without them (hidden mount, 404 on the script); the PRs
  reference each other and the selector conversion has a node-run unit test in graphos-studio.
- [Concurrent `viewer-navigation` edits to `viewer.js`] → changes confined to the payload block
  and an appended block; the selector lives in its own file; whoever merges second resolves.
- [Catalog of many large valid files costs up to 200 × 8 MiB of decoding on first listing] →
  decoded once per (size, mtime, ctime, inode); counts are cached, graphs are not.
- [Timestamp granularity: a file rewritten in place within the same clock tick with the same size
  summary] → only the catalog summary can be stale; `/api/view` always re-reads.
- [View titles and labels are user-controlled] → the selector inserts text only; the viewer
  already escapes labels in its detail and search panels.

## Migration Plan

Additive. No flag, no data migration. Rollback is reverting the PRs; an output directory with
`views/` keeps working as plain static files.

## Open Questions

- Should the selected view be part of the `viewer-navigation` URL hash (`#view=<id>&…`) so a
  view position is shareable? Deferred until both changes are merged; it does not change these
  specs (the selector already works without it).
- Should numeric ids be coerced to strings to accept more LLM output? Refused for now (D8); a
  later change can relax it without breaking any accepted file.
- graphos-studio's scope export (`Studio.Scope.encodeCanonical`) already writes this canonical
  shape plus `color` and `community_id` per node; both are accepted and ignored here. Keeping
  them (colour per node, aggregates built from `community_id` so a view regains an overview) is
  an additive follow-up that changes no accepted file.
- A write path (`graphos view add`, MCP tool) is the deferred hypothesis-flow change; it should
  reuse `normalizeView` and write the normalized form atomically.
