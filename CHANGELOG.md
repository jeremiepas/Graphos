# Change Log

## Unreleased

## 0.4.0 - 2026-12-18

This section also holds the changes shipped in 0.3.1 to 0.3.5, which were
tagged without rolling this file. New in 0.4.0: the LSP fixes from field
feedback (module nodes and complete nesting, resolved references, no call
hierarchy cap by default with a coverage line per server, refusal of a server
without `documentSymbol` and exit code 3 when nothing used LSP), the Build drop
diagnostics, and the portable release binary with its Debian package and
container image.

### Changed (exit code)
- **An LSP build that extracts nothing through LSP exits 3 (lsp-unusable-server).**
  A language server that answers `initialize` without `documentSymbolProvider`
  (for example `typescript-language-server` with only TypeScript 7 installed)
  used to give one empty extraction per file and exit 0. Graphos now shuts such
  a session down, logs a WARN naming the command, the server's `serverInfo` and
  the extensions, and extracts its files as if no server were configured:
  tree-sitter when a grammar exists (an `extractors` entry in `mode: lsp` that
  names no grammar uses the built-in one), otherwise a stub, each with an `lsp`
  extraction error. A server that is not found, fails to connect or dies with
  no restart left now takes the same path (it used to give stubs). One line at
  the end of the LSP pass counts the fallen-back files by reason (`not found`,
  `connection failed`, `no documentSymbol`, `server died`). When every code
  file of the build fell back, that line is a WARN and the run exits with the
  new **exit code 3** after writing its outputs; `--allow-lsp-fallback` keeps
  exit 0. A CI job that runs LSP mode without a usable server now fails: add
  the flag if the tree-sitter fallback is acceptable. `graphos lservers` now
  starts each server once and marks one without `documentSymbol` as
  `unusable (no documentSymbol)`. Requires graphos-lsp-extract 0.2.2. See the
  new how-to `docs/workflows/20-typescript-lsp.md`.

### Changed (build time)
- **LSP mode asks every symbol for its callers (lsp-call-hierarchy-coverage).**
  The default of `call_hierarchy_max_symbols` is now 0 (no cap) instead of 5.
  The cap applies to the callee's file, so a port with 30 methods used to get
  the callers of 5 of them: on the 30-method repro (`test-corpus/lsp-port-calls`)
  a default build now gives 60 `calls` edges instead of 10. LSP builds get
  slower in proportion to the number of symbols (two requests per symbol, each
  bounded by a 5 s timeout); `call_hierarchy_max_symbols: 5` in an `lsp:` entry
  restores the old behaviour. Each LSP server now logs one coverage line at the
  end of its pass (symbols asked, files cut by the cap, symbols not asked,
  timed-out requests): INFO when nothing is missing, WARN naming the option and
  the extension otherwise. Requires graphos-lsp-extract 0.2.1.

### Fixed
- **LSP graphs keep their edges (lsp-extraction-edges).** With
  graphos-lsp-extract 0.2, an LSP-extracted file has a `Module` node, with
  the id tree-sitter gives the same file, and a `contains` edge from it to
  each top-level symbol; every nested symbol gets its `contains` edge from
  its parent, not only the first child; and a `references` edge now goes
  from the node that holds the reference location to the referenced
  symbol, resolved once every LSP file is extracted (a location outside
  the build is counted in the log, not turned into an edge). These edges
  used to point at ids no node carried and were dropped by the build: the
  30-method port repro (`test-corpus/lsp-port-calls`) went from 162 edges
  dropped for unknown endpoints to 0. LSP graphs gain `Module` nodes,
  `contains` and `references` edges, so their clusters and reports change;
  the `graph.json` schema does not. LSP extractions are never read from the
  extraction cache, so no `--fresh` is needed after the upgrade.

### Changed
- **Portable Linux release binary (portable-release-binary).** The
  `graphos-linux-x86_64` release asset is built in an `ubuntu:22.04` container
  with GHC from ghcup instead of the Nix shell. It requests the standard
  loader `/lib64/ld-linux-x86-64.so.2`, needs glibc 2.35 or newer and links
  `libgmp`, `libffi`, `libnuma`, `zlib`, `libstdc++` and `libgcc` statically,
  so it runs on Debian 12+ and Ubuntu 22.04+ with no extra package (it was
  advertised as static but needed Nix's glibc 2.42 loader). A release gate
  checks the ELF interpreter, the glibc symbol versions and the needed
  libraries, then runs the asset in stock `debian:bookworm-slim` and
  `ubuntu:22.04` containers before anything is published. The binary
  switches to UTF-8 by itself under an unset, `C` or `POSIX` locale, and the
  memory-budget re-exec works when the binary is started through a dynamic
  loader (`/lib64/ld-linux-x86-64.so.2 ./graphos …`).
- **Extracted 6 libraries (extract-haskell-libs).** The core types and graph
  algebra, Leiden community detection, the Cypher subset, LLM context
  selection, the LSP extraction client and the Neo4j / GraphML / JSON
  exporters are now separate packages in their own public repositories:
  `graphos-types`, `graphos-leiden`, `graphos-cypher`, `graphos-context`,
  `graphos-lsp-extract` and `graphos-graph-export`. Graphos depends on them
  through `source-repository-package` pins in `cabal.project` (they are not
  published to Hackage yet); their modules are renamed (`Graphos.Domain.Types.*`
  → `Graphos.Types.*`, `Graphos.Domain.Graph.*` → `Graphos.Graph.*`,
  `Graphos.Domain.Community` → `Graphos.Leiden`, `Graphos.Domain.Query.Cypher.*`
  → `Graphos.Cypher.*`, `Graphos.Domain.Context` / `UseCase.SelectContext` /
  `UseCase.FormatContext` → `Graphos.Context.*`, `Graphos.Infrastructure.LSP.*`
  → `Graphos.LSP.*`, `Graphos.Infrastructure.Export.{Neo4j,GraphML,JSON}` →
  `Graphos.Export.*`). CLI behaviour and output formats are unchanged. See
  the README's Libraries section.

### Added
- **Build drop diagnostics (build-drop-diagnostics).** Stage 3 Build no longer
  reports only a count of the edges it drops for an unknown endpoint. The
  `Build drops:` line now says how many edges Build was handed and is followed
  by a breakdown by relation and missing end (`source`, `target`, `both`),
  largest group first, at most 10 groups, each with an example edge id; it is
  a WARN when more than half of the edges were dropped. `--verbose` logs every
  dropped edge at DEBUG. Every build writes the full list to
  `<output>/cache/build-drops.jsonl` (id, relation, source, target, missing
  end, source file) through the atomic writer and removes it when nothing was
  dropped; `--watch` ticks do the same. See "Troubleshooting: Build drops" in
  `docs/workflows/01-full-pipeline.md`.
- **Debian package and container image (release-container-and-deb).** Each
  release also publishes `graphos_<version>_amd64.deb` (Debian 12+, Ubuntu
  22.04+) and `ghcr.io/jeremiepas/graphos:<version>` (`latest` for stable
  releases), both holding the gated binary byte for byte and smoke-tested
  before publication, with GitHub build-provenance attestations. The GitHub
  release is created last, with every asset, so a failed push or attestation
  publishes nothing. See `docs/install.md`.
- **Viewer navigation (viewer-navigation).** The `graph.html` document now
  has mount points for the history controls, the breadcrumb, the path panel
  and the keyboard help overlay; the graphos-studio viewer fills them. With
  that viewer, the position (depth, community, node, hop radius, facets)
  lives in the address fragment, so links restore it on `graphos serve` and
  on `file://`; browser Back and Forward step through positions (facet and
  hop changes rewrite the current entry); a breadcrumb shows Overview ▸
  community ▸ node; `/`, `Esc`, `f` and `?` focus the search, walk back up,
  fit the view and list the shortcuts; and two marked nodes get a shortest
  path, highlighted across communities. The navigation bar and path panel
  are emitted hidden for older viewer bundles. See
  [HTML viewer navigation](docs/reference/html-viewer.md).
- **Remote-mode `graph.html` boots under `graphos serve` (viewer-remote-payload).**
  `graphos serve` answers `GET /api/payload` with the interned viewer
  payload of the graph it holds (the JSON an embedded document inlines),
  through the same origin and Host policy as the other reads and never
  cached; a remote-mode `graph.html` names it in
  `<meta name="graphos-payload-api">`, and the graphos-studio viewer boots
  from it (jeremiepas/graphos-studio#42). Above 256 MiB of estimated payload
  the endpoint answers 413 and points to graphos-studio. A 300,000-node graph
  (59.5 MB payload) is served in under 3 s and boots in the browser in under
  5 s.
- **Optional Lean 4 surprise-score backend (AVI-1677).** A build with the
  `lean-critique` Cabal flag links the pinned `graphos-lean-critique` 0.2.1
  release (`scripts/lean-critique/pin.env`: exact version and SHA256) and can
  score surprising connections with it; `GRAPHOS_CRITIQUE_BACKEND`
  (`auto` / `haskell` / `lean`) selects the backend at run time, falls back
  to the Haskell reference on an ABI mismatch, and the choice is logged. The
  default build is unchanged and needs no Lean toolchain. Parity with the
  Haskell reference is checked by the new `graphos-lean-parity` suite
  (`scripts/lean-critique/test.sh`, report-only CI job) against golden
  fixtures under `tests/fixtures/golden/lean-critique/`. See
  `docs/reference/lean-critique-backend.md`.

### Fixed
- **`graph.html` community ids (#404).** The `graph.html` a build writes
  now carries each node's community: every node was `community_id: -1`
  while `graph.json` from the same run had the real ids, so drill-down in
  the static viewer never found a community. The clustering stage handed
  the exporters a graph without the community join it streamed to
  `graph.json`; it now returns one graph, shared by `graph.json` and every
  export (full build, `--cluster-only`, watch ticks and single-file ingest).
- **`.m` detection and Nix directory imports (#394).** A MATLAB, Octave or
  Mercury `.m` file is now recognised when it starts with a UTF-8 byte-order
  mark or an Octave `#` comment, and an Objective-C marker counts only at
  the start of a line, so a `% … #include …` comment no longer makes a
  MATLAB file Objective-C. A Nix `import ./dir` reads `./dir/default.nix`
  only when the build holds that file (`import ../../etc/passwd` no longer
  targets `…/passwd/default.nix`), and the `Import` label keeps the written
  path without redundant `.` segments. Relative path imports of Nix, Zig,
  Dart, PowerShell, Julia and Lua files now follow the #389 / #393 rule: an
  import naming no file of the scanned tree leaves no placeholder module
  (it is counted as unresolved), while an ignored, asset or above-root
  path keeps its own placeholder, with its `..` kept.
- **COBOL parse cancellation and test guards (#395, cobol-grammar-followups).**
  A COBOL parse that reaches its time limit is stopped inside C by
  tree-sitter's own limit; a watchdog sets a cancellation flag one second
  later as a backstop that also covers the tree walk. The call always returns
  and frees what it built, so the node buffer is released; before, a Haskell
  `timeout` arriving as the call returned could lose the returned buffer. The scanner regression parses run in
  a child process killed after 10 s, so a scanner loop fails its test
  instead of hanging the suite. `scripts/check-ts-abi14-symbols.sh` checks
  the newest `cobol_grammar.o`. The COBOL documentation now says program
  names are the line reader's.
- **Import resolution edge cases (#393).** Follow-up of #385:
  `require("./x")`, `import("./x")` and `export … from "./x"` now give
  `Import` / `Export` nodes and `imports` edges from the file's module
  (re-exports marked as such), so they resolve, and heal in watch mode,
  like `import` statements. Calls inside function bodies count too
  (`lazy(() => import('./Page'))`, `function run() { return require('./b').b() }`),
  with one `Import` node per specifier, none when an `import` statement
  already names it, and only in JS-family files. A path climbing above the start of the importing file's path
  keeps its `..` (`../shared/x`) instead of being clamped into the scanned
  tree. The full and watch builds pass the scan root and ignore rules to
  the corpus pass: an unresolved relative import is dropped only when it
  names a missing module of the scanned tree; an ignored file, a path
  outside the tree and any asset (`.css`, `.svg`, fonts, media, `.json`,
  `.md`, …) keep their target node, wherever they lie. In watch mode a
  changed file counts as created only when it is new to the graph and
  extraction gives it a node, so saving a `.css` file no longer
  re-extracts its importers every time. The extraction fingerprint gains
  `relativeImports=1`.
- **Kotlin: nested block comments and raw strings ending in a quote (#392).**
  The Kotlin pre-pass in front of the Java grammar blanked a nested block
  comment (`/* a /* b */ fun f() = 1 */`) only in its own view: Java closed
  the comment at the first `*/`, so `f` became a phantom method, the next
  function was lost and a false `calls` edge appeared. A raw string ending
  in a quote (`"""x""""`, content `x"`) closed on its first `"""` with the
  same effect. Inner comment delimiters are now blanked in the bytes the
  grammar reads, and a raw string closes on the last three quotes of a run.
  The extraction fingerprint's `kotlinFunctions` entry goes to `2`.
- **A missing relative import leaves no phantom module (#385).** In a
  `.svelte` file, `import x from "./x"` with no `x.ts`, `x/index.ts`, …
  in the repository left a `Module` node for `./x` (no source file, no
  line span) and an `imports` edge to it. A `.ts` file did exactly the
  same, so the fix is in the corpus-wide import pass shared by the whole
  TS/JS family (`.ts`, `.tsx`, `.js`, `.jsx`, `.mjs`, `.cjs`, `.mts`, `.cts`,
  `.vue`, `.svelte`): a relative import whose path names no corpus file is
  unresolved; its `imports` edge, the calls bound to it and the
  placeholder node are removed, and the build log counts it ("N relative
  import(s) naming no file of the corpus", in full and watch builds). Only
  a path in a directory holding files of the corpus is dropped: a path
  leaving the scanned tree (`../../shared/x`) or in a directory with no
  corpus file (ignored, generated) keeps its placeholder. Relative imports
  now also resolve `./types` to `types.d.ts`, ignore bundler queries
  (`./w?worker`), and end on the file node of a `.json` / `.yaml` / `.md`
  file. In watch mode, creating a file re-extracts the TS/JS files whose
  relative import names it, so the import heals as in a full build. A
  relative import of an asset no extractor emits a node for (`./app.css`)
  is unresolved. Aliases, tsconfig `paths` and packages are unchanged.
- **Kotlin functions with an expression body are functions (#384).**
  Kotlin is parsed with the Java grammar, which cannot read
  `fun run(): Int = 1`: a member came out as a `Field`/`Variable` named
  after its return type (or not at all) and a top-level function, with
  either body, as a `Variable`, so none had `calls` edges or a place in
  function-granularity views. Such declarations are now rebuilt from the
  Java parse: a member is a `Method` (like its block-bodied sibling), a
  top-level function a `Function`, each with its parameters, a signature
  that stops before the body, and the calls of its body. An expression body
  followed by another declaration no longer swallows it (string literals,
  raw strings and comments are skipped when looking for it), and a Kotlin file
  the grammar reads only as an error keeps its module node (and so its
  `imports` edges). On a 432-file Kotlin backend: functions and methods
  102 → 437, `calls` edges 102 → 304, module nodes 253 → 432. Node ids of
  these functions change (`Variable:run` → `Function:run`); the extraction
  fingerprint gains `kotlinFunctions=1`, so cached Kotlin files are
  re-extracted once. This applies to the built-in Java alias only; a
  user-supplied kotlin grammar is used as is. Generic functions
  (`fun <T> f`) and a declaration right after a one-line block body
  (`{ return 1 }`) stay coarse.
- **`graphos serve` no longer lets any website read the served graph
  (#383).** Every read response (`/api/query`, `/api/symbols`,
  `/api/neighbors`, `/api/research`, `/api/slice/*`, `/api/groups*`) and
  every static file (`graph.json` included) answered
  `Access-Control-Allow-Origin: *`, so a page on any site the user visited
  could read symbol names, file paths, signatures and saved group queries.
  Reads and static files now follow the allow-list #372 introduced for
  writes: an allowed origin (loopback on any port, or listed in
  `GRAPHOS_SERVE_ALLOWED_ORIGINS`) is echoed with `Vary: Origin`; any other
  origin gets no `Access-Control-Allow-Origin`. Against DNS rebinding,
  every request whose `Host` is not `localhost`, an IP address, the `--host`
  bind name or the host of a listed origin is refused with 403. A `*` entry
  in `GRAPHOS_SERVE_ALLOWED_ORIGINS` is an explicit, unsafe opt-in that
  restores `*` on reads and turns the Host check off; it does not widen
  preflights (`OPTIONS` on `/api/*` and static files) or writes. Listed
  origins are compared case-insensitively with trailing `/` ignored; a
  `null` entry or one without `scheme://` is ignored with a startup
  warning (`null` would admit every sandboxed iframe). The Prometheus
  metrics endpoint gets the same Host check.
  **Upgrade note:** the graphos-studio dev stack (Studio on
  `http://127.0.0.1:8090`, API on `127.0.0.1:8080`) and any other loopback
  client need nothing. A client on another origin must be listed in
  `GRAPHOS_SERVE_ALLOWED_ORIGINS`; a server reached by a hostname other than
  `localhost` (LAN name, reverse proxy) must list the origin browsers use,
  or every request gets 403; a `graph.html` opened from `file://` (Origin
  `null`) can call the API only through `graphos serve` itself or under
  the `*` opt-in.
- **Test suites no longer share fixed temp paths (#382).** `SDKSpec`,
  `IgnoreSpec`, `DetectSpec`, `LabelCacheSpec`, `HTMLSpec` and
  `PipelineSpec` wrote under fixed names in the system temp directory
  (`graphos-sdk-test-bound`, `/tmp/graphos-test-ignore-spec-*`,
  `graphos-labelcache`, ...), so two `cabal test graphos-test` runs on one
  machine read and deleted each other's files; the bounded trace-buffer
  test counted both runs' lines and failed. Each test now writes into a
  directory unique to its run (`withSystemTempDirectory`), removed when the
  test ends. Test code only.
- **Removed the collision-prone FGL adapter (#375).** `FGL.nidToInt`
  keyed fgl nodes by a base-31 hash of the node id, so two distinct ids
  could share a key and `toFGL` merged them silently (one node lost, both
  nodes' edges on the survivor). Production never used it: analysis,
  communities, paths and Cypher go through `Analysis.toCachedFGL`, which
  numbers nodes sequentially. `nidToInt`, `toFGL` and `fromFGL` are deleted
  so the path cannot be picked up again; the naturality tests now check the
  sequential view against the graph itself, including the pair of ids that
  collided under the old hash.
- **`graph_hash` changes on property-only edits (#371).** The hash
  covered node ids and edge endpoints only, so a `cypher_mutate`
  `SET n.label = …` left it unchanged: slice clients (`/api/slice/*`,
  `/api/groups*`) kept their old labels and cursors issued before the edit
  stayed valid. The hash now covers every field a slice serves (node label,
  kind, community, file type, source file, start line and bridge flag; edge
  relation and weight), so such an edit changes it and the server answers
  409 to older cursors. Fields no slice serves (signature, extra properties)
  still leave it unchanged. The `graph_hash` written to `graph.json` is
  recomputed at export, so it matches what a reload computes. Edge weights
  are hashed by their IEEE-754 bits, with `-0.0` counted as `0.0`.
  **Upgrade note for graphos-studio:** Studio keys its saved groups, tuning
  and edit log by `graph_hash`. Every existing `graph_hash` value changes
  once on upgrade, so those stored entries are orphaned once. From now on a
  property edit (Studio's own Relabel or Retype, i.e. `SET n.label` or
  `SET n.kind`) also changes the hash, so after such an edit and a
  reconnect Studio no longer finds that graph's groups and tuning. The
  Studio-side migration is tracked in jeremiepas/graphos-studio#34.
- **`get_community` finds communities on JGF graphs that carry them only
  on their nodes (#333).** A `graph.json` whose nodes have
  `metadata.community_id` but whose `graph.metadata.graphos` has no
  `communities` section loaded with an empty community map, so the MCP
  `get_community` tool, the slice API and the CLI saw no community at all.
  The loader now rebuilds the map from the nodes' `community_id` when the
  section is absent or empty; a non-empty section still wins. When it
  derives the map and the file has no `cohesion` section, it also scores
  each community's cohesion, so `push`, `push-memgraph` and the MCP server
  no longer report cohesion 0. A subgraph written by `graphos subgraph`
  (whose nodes keep their parent graph's `community_id`) now reloads with
  those parent communities, restricted to the nodes it contains, where it
  used to reload unclustered.
- **`graphos serve` answers CORS preflights for allowed origins only, and
  refuses the dev token from other origins (#372).** The `OPTIONS` answer
  carried only `Access-Control-Allow-Origin: *`, so a Studio served from
  another origin could not `POST /api/groups/resolve` (JSON body) or
  `PUT /api/groups` (token header). The preflight now answers an allowed
  origin with that origin echoed (never `*`), `Vary: Origin`,
  `Access-Control-Allow-Methods: GET, POST, PUT, OPTIONS` and
  `Access-Control-Allow-Headers: Content-Type, X-API-Key, X-Api-Token,
  Authorization`. Allowed origins are loopback (`http(s)://localhost`,
  `127.0.0.1`, `[::1]`, any port) plus the comma-separated list in the new
  `GRAPHOS_SERVE_ALLOWED_ORIGINS` environment variable; any other origin
  gets a 403 preflight. Write responses (`POST /api/cypher/mutate`,
  `PUT /api/groups`) echo an allowed origin instead of `*`. **Security:**
  without `GRAPHOS_API_KEY` the server accepts the public `graphos-dev`
  token; it now refuses that token on a request whose `Origin` is not
  allowed, so a page on another site cannot write to the served graph. A
  configured secret token still works from any origin, and requests with
  no `Origin` (curl, scripts) are unchanged. Read responses kept
  `Access-Control-Allow-Origin: *` until #383 (above).
- **Watch mode writes `graph.json` on every tick (#370).** A `--watch` tick
  rewrote `GRAPH_REPORT.md` but never `graph.json`, so each tick restarted
  from the initial build's graph (a file added by one tick was gone by the
  next) and anything reading the file never saw an update. Each tick now
  writes `graph.json` through the full build's writer, atomically (temp
  file then rename; a failed write leaves the previous file and no temp
  file), with the same sections (JGF wrapper, communities joined to nodes,
  cohesion, god nodes, compositions, aggregates). Tools that read the file
  when they run (a Neo4j push from file, `query`) see the tick's graph; the
  MCP server and `serve` load it once at startup and must be restarted.
  Each tick re-encodes and fsyncs the whole graph (about 1-2 s for a 34 MB
  `graph.json`). `graph.checkpoint.json`, which only `--cluster-only`
  reads, is refreshed by a tick only when the output already has one.
  Without clustering a tick's `graph.json` is byte-identical to a full
  build of the same tree. With clustering it differs by design in what
  reads the partition: a tick keeps the bounded-delta update of the
  previous partition instead of clustering afresh (communities, inferred
  edges, cohesion, aggregates), and carries no Bunch hierarchy; it calls no
  LLM, and keeps the `--label` labels of the communities it carries over.
  Files written under the output directory are no longer reported as
  changes, so a tick does not start the next one. Watched paths now take
  the full build's spelling for every language, not only COBOL (#369): a
  relative input, an absolute input through a symlink, symlinked and
  deleted files map onto the input as the build spells it, and a
  `sources:` build keeps its canonical roots and tags the changed files
  with their source; a changed file replaces its nodes instead of being
  extracted a second time under other ids. A deleted file is removed
  without leaving a placeholder node, and loading `graph.json` keeps the
  `source` of a node.
- **Node ids no longer collide across directories (#362).** The directory
  prefix of every node id was a 16-bit hash, so two directories could share
  it (on langgraph, `libs/sdk-py/langgraph_sdk/stream/transport/` and
  `libs/langgraph/langgraph/managed/` both hashed to `63407`), and their
  same-named files (`base.py`, `__init__.py`) merged into one node with
  wrong edges. The prefix is now the 64-bit FNV-1a hash of the directory,
  as 16 hex digits, computed by one shared helper for every extractor.
  **Every node id in `graph.json` changes** (`65227_db_Function:dbGetById`
  becomes `79588d18feba99d2_db_Function:dbGetById`): the cache fingerprint
  token `idScheme` moves to 7, so existing extraction caches miss and are
  rebuilt. Upgrade notes:
  - **Neo4j:** the push MERGEs nodes on `sha1(id)` and never deletes, so
    re-pushing a project leaves every old node beside its new twin. Clear
    the project's nodes before the first push after upgrading.
  - **Saved conversations:** the `source_nodes` of conversations in
    `memory/` hold old ids. When the MCP server restores them, a link whose
    old id is gone is pointed at the current node with the same id after
    the directory prefix, when exactly one node matches; other links are
    left as they are. The files are not rewritten, and the server logs one
    line: `N conversation link(s) remapped to the new id scheme, M
    unresolved`.
  - **Labels:** the community fingerprints in `label-cache.json` are built
    from member node ids, so the cache misses once: expect one full relabel
    on the first labelled build.
- **Calls to functions imported from another Python file get a `calls`
  edge.** The call resolution only read quoted import specifiers, so the
  names Python's `import` / `from … import` statements bind never reached
  it. The bindings found by the Python import resolver now do:
  `from one import b` then `b()` (also `from one import b as g`, relative
  `from .mod import f`) ends on `b` in `one.py`, and `import pkg.mod as m`
  then `m.f()` (or `pkg.mod.f()`, `import one` then `one.b()`) ends on `f`
  in `pkg/mod.py`. An import in a function body binds inside that function
  only, and a definition of the file still wins over a module-level import
  of the same name. A name bound by two imports, by an external or
  unresolved import, or only through a shorter module prefix gives no
  edge. Each file's imports are resolved once for both the import edges
  and the calls. Cached extractions are redone (`callEdgesVersion` 5)
  (#361).
- **The `graphos research` HTML keeps its graph in the window and inspectable.**
  The page grew with its community list, so on a view with many communities
  the canvas ran past the viewport and nodes below the fold could not be
  hovered; the canvas now fills the window and the sidebar scrolls. vis-network
  no longer logs errors for two unknown options, a hovered or selected node
  keeps its term colour, and moving off a hovered node shows the selected
  node's details instead of an empty panel (openspec change `research-view`).
- **The `mcp:` configuration serialises with its graphos.yaml key names.**
  Its JSON encoding dropped one letter too many from each field
  (`axRequestNodes`, `equestTimeout`); it now writes `maxRequestNodes`,
  `requestTimeout` and `reclusterAfter` (openspec change
  `mcp-graph-mutation-tools`).
- **A project config can opt out of sending data to an LLM provider.**
  Merging the global (`~/.config/graphos/graphos.yaml`) and project
  configs kept the global section whenever the project section equalled the
  defaults, so a project `embedding: {enabled: false}`, `vision: {enabled:
  false}` or a local-default `labeling:` section was replaced by a global
  remote one. The sections that decide whether text or images leave the
  machine (`summarization`, `embedding`, `labeling`, `vision`,
  `semantic_search`) now win by presence in the project file; every other
  section keeps the equality-with-default rule (openspec change
  `conversation-summarization`).
- **`select_context` no longer returns an empty selection for a match in no
  community.** The community-aware strategy (focused and module-level
  questions) returned nothing when its best match was listed in no
  community, for example a node created by `cypher_mutate`; it now selects
  that node alone (openspec change `conversation-reverse-index`).
- **Embedding requests no longer swallow a caller's timeout.** The
  embedding client turned every exception into a provider error, including
  asynchronous ones (timeouts, cancellation, heap-budget overflow), so a
  deadline around an embedding request could not interrupt it. Asynchronous
  exceptions now propagate (openspec change `semantic-node-search`).
- **MCP conversations from earlier sessions come back as graph memory.**
  At startup the MCP server now restores every conversation stored in its
  memory directory into the live state, as community 0 conversation nodes
  with their one-way edges, so `select_context include_history=true`
  selects (and recency-weights) them and `conversation_history` finds them.
  Before, only their ids were appended to community 0. A reference to a node
  id absent from the loaded graph gets no edge (it comes back if the node is
  re-created) and is counted on stderr; the conversation keeps its node list.
  An unreadable file, or one whose front matter lacks `timestamp` or
  `relevant_nodes`, is skipped and named. `graphos
  --mcp` reads and writes conversations in `<output>/memory/`, honouring a
  configured `output:` (it always used `graphos-out/memory/`). Conversation
  files are written atomically, carry a `format: 2` marker and JSON-escaped
  front-matter values, so quotes, backslashes and newlines round-trip;
  unmarked files of the previous writer are read with its own rules
  (backslashes stay literal, multi-line values and `---` lines in a summary
  are restored, a leading BOM is ignored). A new id is claimed with an
  exclusive create, so two servers sharing a memory directory never
  overwrite each other. `conversation_history` honours `limit` above 10.
  **Breaking:** `conversation_history` answers from the live state only; the
  per-call disk re-scan is gone and `from_disk` is always empty, kept for
  one release
  (openspec change `mcp-conversation-persistence`, #6).
- **Office documents are extracted from their converted markdown.**
  `.docx`/`.pptx`/`.xlsx` files were converted to markdown and then the
  original ZIP was re-read as text, so every office document became one
  empty `stub (read error)` node. The converted markdown is now extracted in
  memory with the document parser: the file node's `doc_body` holds the text,
  `.docx` heading styles become `Header` nodes, `.pptx` slides `Slide N` and
  `.xlsx` sheets `Sheet N` headers, all keyed on the office file's path. A file
  that does not convert still gives one stub and a warning. Graphs of
  corpora with office documents gain these nodes (openspec change
  `office-and-xml-extraction`, #163).

### Added
- **View files in `graph.html` (json-graph-web-view).** `graphos serve` now
  serves the graph-description JSON files dropped in `<dir>/views/`:
  `GET /api/views` lists them (id, title, node/edge counts, or the error of
  an invalid file) and `GET /api/view?id=<id>` returns one normalized to the
  vis-network `{nodes, edges}` shape; a Cytoscape.js `{elements}` file is
  converted server-side, a missing `label` takes the `id` and a missing
  `relation` is `related`. A malformed file is refused with a message naming
  the element (`edges[0].to names the unknown node "ghost"`). View ids are
  file stems (no `/`, `..` or leading dot), symbolic links are never
  followed, files are capped at 8 MiB, 64 nesting levels, 20,000 nodes and
  50,000 edges, and both routes follow the serve origin policy and `Host`
  guard (#387). `graph.html` gains a hidden **View** selector and loads
  `view-selector.js` from the graphos-studio bundle, which lists the views
  and renders the chosen one flat on the same viewer; opened from `file://`
  or served without views the page is unchanged. See
  `docs/workflows/19-view-files.md`.
- **Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and PowerShell grammars
  (#158, remaining-language-grammars).** `.nix` no longer logs `No grammar
  for nix` per file, and `.lua`, `.zig`, `.jl`, `.swift`, `.dart`, `.m`,
  `.mm`, `.ps1` and the new `.psm1` are parsed instead of being bare stubs.
  Eight grammars are vendored under `vendor/`, each regenerated at ABI 11
  with tree-sitter CLI 0.16.9 from a pinned upstream revision (Unicode
  identifier classes narrowed for Julia, Swift and Objective-C, as for
  Elixir and HCL). A per-grammar reshaping pass maps their definitions to
  the usual kinds: functions, methods, constructors, macros, classes,
  structs, unions, enums, protocols (`Interface`), extensions and
  `@implementation` (`Impl`), mixins, type aliases, Julia modules,
  constants, variables and properties, plus Nix top-level bindings. Imports
  written as a relative path resolve to the file (`import ./lib.nix`,
  `include("util.jl")`, `@import("util.zig")`, `import 'utils.dart'`,
  `. "$PSScriptRoot\lib.ps1"`), others become `external:<name>`;
  Objective-C `#import` / `#include` go through the C include resolver, and
  `.m` / `.mm` node ids keep the extension like C files. A `.m` file that is
  MATLAB or Mercury (no Objective-C marker, first line `function`,
  `classdef`, `%` or `:- module`) gets its module node only. A definition
  whose name is missing after a parse error is no node, Lua function
  expressions are no nodes (a callback is no definition), an import of an
  absolute path goes to `external:<path>`, and a Nix `import ./dir` reads
  `dir/default.nix`. Every code
  extension of the default configuration now resolves to a grammar or a
  built-in extractor, or is a declared file-level extension (`.xml`). The
  extraction cache fingerprint changes, so these files are re-extracted on
  the next build.
- **COBOL tree-sitter grammar (cobol-tree-sitter-grammar).** COBOL files are
  now parsed with the vendored `tree-sitter-cobol` grammar (upstream
  `550020d`), in a fixed- and a free-format variant sharing one parse table.
  At `--granularity fine`, sections and paragraphs come from the parse tree;
  program names are in effect the line reader's (the tree's are used only
  when they agree with them), and `COPY`, `CALL "…"`, `SET … TO ENTRY "…"`,
  `END PROGRAM` and `FUNCTION-ID` stay lexical. A file whose tree names its
  programs differently from the line reader keeps the lexical programs, and a
  section or paragraph header on a line the tree did not parse (an error
  region) is still read from the line, so `fine` loses nothing. In fixed
  format a header the grammar parses is now a node even outside area A
  (columns 8–11), which the line reader required. The grammar is ABI 14 and cannot be rewritten
  to the ABI 11 the embedded runtime reads (558 production ids against 8 bits),
  so it is read by a second tree-sitter runtime (v0.24.7) compiled with
  every symbol prefixed `graphos_ts14_`. Each COBOL module node carries
  `cobol_parse_errors`, and the extract stage logs
  `COBOL parse errors: N of M COBOL files parsed with errors` when N > 0.
  `cobol` is no longer a built-in extractor grammar, and the COBOL cache key
  version is 3, so cached COBOL extractions are rebuilt once.
- **COBOL.** `.cob`, `.cbl` and `.cpy` (in any case, `.CBL` too) are read by
  a built-in, line-based COBOL extractor, in fixed or free source format
  (detected per file, `source_format` pins it; fixed-format continuation
  lines are joined); a tree-sitter grammar is a planned follow-up. Programs and functions become nodes, nested
  programs contained in their parent; `COPY` becomes an `imports` edge to the
  copybook, `CALL "Name"` a `calls` edge and `SET … TO ENTRY "Name"` a
  `references` edge to the COBOL program of that name, resolved at build
  time, nearest scope first, with resolved / ambiguous / external counts in
  the log. In watch mode a COBOL change re-extracts every COBOL file, so the
  edges match a full build. `mode: lsp` maps the three extensions to SuperBOL (`superbol-free
  lsp`). A new CI job, `cobolcraft`, builds meyfa/CobolCraft at a pinned
  commit with the default extractor, Bunch and SuperBOL and checks each graph
  against counts taken from the files (on CobolCraft: 631 of 631 programs,
  526 of 526 `COPY` file pairs). Walkthrough in `docs/tutorials/cobol.md`
  (openspec change `cobol-language-support`).
- **C and C++ prototypes, `extern` declarations and tentative definitions
  are symbols.** At function and fine granularity a header that only
  declares now holds a `Function` node per prototype and a `Variable` /
  `Constant` node per `extern` object, marked `extra.declaration = true`; a
  tentative definition (`struct options *global_options;`) is a definition
  node; `static` declarations and function definitions, and anonymous
  namespace members, carry `extra.linkage = "internal"`, and namespaced or
  qualified ones carry `extra.scope` (`a::b`, `A` for `void A::f() {}`). A
  forward declaration of a same-file definition is not emitted, and a
  definition keeps the plain id of its name, so no existing node id changes.
  The build links each non-`static` declaration to its single external
  definition of the same scope with an `implements` edge (none for a library
  API, none when the name is defined twice), and a
  C/C++ call to a name the file neither defines nor binds is resolved through
  the transitive closure of the file's in-corpus `#include`s, ending on the
  definition (or on the declaration of a library function) at confidence 0.8.
  Calls resolved this way record it in `extra.resolution`, so `--watch` and
  `--update` resolve them again when a definition disappears or becomes
  ambiguous. On tmux 1,578 declarations appear (1,551 linked) and `calls`
  edges grow from 4,455 to 10,853; symbol-less headers drop from 10 to 5 on ugrep and from 5
  to 2 on tmux. A label naming a definition and its linked declarations
  resolves to the definition in `callers`, `neighbors` and the other node
  queries. The cache fingerprint gains `cDeclarations=1` and `callEdges`
  becomes `6`, so C/C++ files are re-extracted once (openspec change
  `c-declaration-prototypes`).
- **Nodes recorded through `cypher_mutate` join a community.** A node
  created at runtime now joins the community holding the largest summed edge
  weight among its neighbours (ties to the lower id), or a new community
  above every existing id when it has none (never community 0), so
  `get_community` answers for it and community-aware `select_context`
  reaches it. Only code nodes count as neighbours, so a node next to a code
  community numbered 0 joins it. A lone node of a new community moves once
  it gets connected, and communities emptied by deletions are removed. The
  response lists the placements under `assigned_communities`, and the
  node's `community` property (`n.community`, `get_node`) follows the live
  community; writing that property through `cypher_mutate` is rejected.
  After `mcp.recluster_after` structural mutations (default 50, `0`
  disables, negative rejected at load) the server re-clusters the code
  graph in the background with the project's clustering configuration and
  publishes it over the current graph, placing nodes created meanwhile by
  the same rule, so a stream of mutations cannot starve it
  (`recluster_scheduled` in the response); community 0's conversations are
  kept.
  `persist=true` now writes the live communities instead of the loaded ones.
  Agents record knowledge with `cypher_mutate`; no separate
  `add_node`/`add_edge` tools are added (openspec change
  `mcp-graph-mutation-tools`, GitHub issue #10).
- **Terraform and HCL files enter the graph.** `.tf`, `.tfvars` and `.hcl`
  are code extensions, parsed with a vendored `tree-sitter-hcl` (`64ad627`,
  `parser.c` regenerated at ABI 11 with CLI 0.16.9, its `identifier` token
  narrowed to Latin-1 / Latin Extended-A). Each top-level block of a `.tf`
  file is a node named by its Terraform address: `Resource` `aws_vpc.this`,
  `DataSource` `data.T.N`, `Variable` `var.N`, `Output` `output.N`, `Local`
  `local.N` (one per `locals` attribute), `ModuleCall` `module.N`,
  `Provider` `provider.P` (`provider.P.A` when aliased), `Block` for the
  rest; nested blocks are not nodes.
  `.tfvars` attributes are `VariableValue` `var.N` nodes, `.hcl` (Terragrunt)
  top-level blocks generic `Block` nodes. A `module` block with a local
  `source` (`./…`, `../…`) gets `imports` edges from its file to every `.tf`
  file of that directory (weight `1/n`, `extra.module_files = n`); a
  registry, Git or missing local source targets
  `external:<source>`. A reference between blocks of one module directory
  (`aws_vpc.this.id` in `outputs.tf`, `var.x`, `local.y`, `module.m`,
  `data.T.N`, a `.tfvars` assignment) becomes a `references` edge, resolved
  by a corpus pass over the addresses kept in `extra.tf_references`;
  `each`/`count`/`path`/`self`/`terraform` and other directories give none.
  The references are recomputed on every build, watch mode included, so a
  declaration added or removed in a sibling file moves them. A non-Latin
  identifier (the grammar's narrowing) is a parse error: the block after it
  is kept, the broken one is lost, and the build warns with the count
  (`extra.hcl_parse_errors`). `.terraform/` directories are ignored.
  Node ids of these files include the extension (`idScheme=6`), so the
  extraction cache is redone once; watch mode does not cache `.tf` files.
  Expressions are not evaluated and Terragrunt semantics are out of scope. On
  terraform-aws-modules/terraform-aws-vpc `b3abd6df`, where #161 counted 790
  of 791 nodes from markdown, the 77 `.tf` files give 1,986 nodes, 90
  `imports` edges (each `examples/*/main.tf` to the 5 root `.tf` files at
  weight 0.2) and 2,412 `references` edges (openspec change
  `terraform-hcl-extraction`, #161).
- **Stored conversations always carry a summary.** `add_conversation`
  accepts the full `answer`; when `answer_summary` is empty the stored
  summary is the summary written by the provider of the new graphos.yaml
  `summarization:` section (`provider: none | ollama | openai | litellm`,
  `model`, `base_url`, `api_key` with `${VAR}`, `headers`, `max_tokens`
  default 100, `timeout_seconds` default 10), else the first 200 characters
  of the answer, else the question. The `(no summary)` placeholder is gone.
  The response reports `summary` and `summary_source` (`provided`, `llm`,
  `answer_excerpt`, `question`), plus `summary_fallback_reason`
  (`provider_error`, `timeout`, `empty_reply`) when the provider was asked
  but not used; a provider error or timeout never fails the call. The
  default `provider: none` sends nothing: question and answer leave the
  process only for a configured provider. The provider call is bounded by
  `timeout_seconds` and the call's request timeout, runs before the write
  lock is taken, and the file is written once, so file, live state and
  `conversation_history` agree. Provider replies lose a leading
  `<think>…</think>` block and wrapping quotes or backticks; an unused
  provider call logs one stderr line with the reason and error (openspec
  change `conversation-summarization`, #8).
- **`select_context` can send only what the session has not seen.** The
  MCP server now remembers, per session, every node and edge
  `select_context` rendered, with the value it was sent with. With
  `differential=true` the normal selection runs and every node and edge
  already sent is left out; the markdown starts with an `Already provided:
  N nodes in communities ...` line and the response adds
  `strategy = "differential_context"`, `omitted_known`,
  `omitted_known_edges` and `omitted_known_communities`. `reset=true` clears
  the record before selecting. Nodes deleted, re-created or changed by a
  mutation count as new again, and the record is pruned to the current graph
  on every state change. Calls without `differential` return exactly what
  they did before (openspec change `differential-context-selection`, #12).
- **Which conversations discussed this node?** The MCP server keeps a
  reverse index from node id to the conversations that reference it, kept
  with the conversations (updated by `add_conversation` in the same state
  change, rebuilt from the memory directory at startup) and never as graph
  edges, so code node degrees are unchanged. `conversation_history` accepts
  `node_id` and returns those conversations newest first, filtered by
  `query` when given; `query` is now required only without `node_id`, and
  the result lists `conversation_ids`. With `include_history=true`,
  `select_context` boosts a code node's relevance by
  `min(cap, 1 + weight * S)`, `S` the summed recency boosts of the
  conversations referencing it, configured under `history_boost:` in
  `graphos.yaml` (defaults `weight: 0.25`, `cap: 2.0`; `cap < 1`, a
  negative weight and infinite values are rejected; a conversation whose
  timestamp does not parse counts 1.0). History-excluded selection is
  unchanged. `openMcpServerFromFile` takes the boost configuration
  (openspec change `conversation-reverse-index`, #11).
- **MCP `search_semantic`: find nodes by meaning, not only by substring.**
  The new tool ranks the live code graph's nodes against a free-text query
  with a hybrid score: `text_score` (share of query terms found in the
  label), `embedding_score` (cosine between the query, embedded with the
  configured `embedding:` model and `queryPrefix`, and the node vectors of
  the `embeddings.json` sidecar, clamped at 0) and `community_score` (shares
  a community with one of the top five hits), weighted `1.0 / 0.7 / 0.3`.
  So "how does authentication work" finds `LoginService` on a graph built
  with `--embed`. `mode` is `hybrid` (default), `embedding` or `text`; each
  result carries its component scores. Without vectors, without a query
  embedder, on a provider error or a dimension mismatch the call answers with
  text-ranked results, `mode_used: "text"` and a `fallback_reason`
  (`no_embeddings`, `embeddings_disabled`, `provider_error`,
  `dimension_mismatch`), never an error; a graph without vectors sends no
  request; a call that outlives `requestTimeoutMs` while the query is being
  embedded returns the text ranking as `partial` (`embedding_timeout`). New
  `graphos.yaml` section `semantic_search:` (`text_weight`,
  `embedding_weight`, `community_weight`, each `>= 0` and not all 0, and
  `embed_queries`, default `true`; `false` never sends query text to the
  provider), validated at load. The text score is substring matching over
  query terms longer than two characters.
  Ranking takes about 18 ms for 10,000 nodes × 768 dimensions, excluding the
  embedding request. `select_context` and `query_graph` are unchanged
  (openspec change `semantic-node-search`, #7).
- **Shell scripts enter the graph; extensionless scripts are detected by
  their shebang.** `.sh`, `.bash` and `.zsh` are code extensions, parsed with
  a vendored `tree-sitter-bash` (`v0.25.1`, `parser.c` regenerated at ABI 11
  with CLI 0.16.9): a module node per script and a `Function` node per
  `f() { … }` / `function f { … }`. A file with no extension whose first line
  is a shebang naming `sh`/`bash`/`zsh`/`dash`/`ksh` (directly or through
  `env`) is detected as shell; `python`, `node`, `ruby` and `perl` shebangs
  route to those languages' extractors. `source PATH` / `. PATH` with a
  static path (or the `$(dirname "$0")/`, `${BASH_SOURCE%/*}/` idioms)
  becomes an `imports` edge to the sourced repository file, else to
  `external:<path>` (a dynamic path gives none); a command naming a function
  of the script, or of a file it sources, becomes a `calls` edge. Shell node
  ids include the extension (`foo.sh` / `foo` do not collide), and a
  shebang-detected script is keyed on its name followed by a dot (`bin/tool`
  and `bin/tool.py` do not collide), so the extraction cache is redone once.
  Some constructs of large scripts still parse as `ERROR` (on `nvm.sh`, 14
  of 149 functions are lost, `nvm` and `nvm_version` among them); watch mode
  does not cache shell scripts. On nvm-sh/nvm `5e38bc0c` the graph goes from the
  318 nodes of #160 (markdown and text only) to 1,757: `nvm.sh` with 135 functions,
  254 `test/fast` scripts with an `imports` edge to it (openspec change
  `shell-script-extraction`, #160).
- **C/C++ table entries are symbols, and module-level constants carry their
  shape.** A C or C++ declaration with an initialiser at file scope (also
  under an include guard, in a namespace, an `extern "C"` block or a
  template) gives one node per initialised declarator, named through its
  declarator chain (`int &ref = x` is `ref`, `void (*cb)(int) = 0` is
  `cb`), `Constant` when the declaration is `const`/`constexpr` or the
  pointer nearest the name is `*const`, `Variable` otherwise; prototypes,
  `extern` declarations, tentative definitions, locals, class members and
  declarations the parser misreads around a macro stay out, and nothing
  changes at `file` granularity. Module-level
  `Constant`/`Variable` nodes of C, C++, TypeScript, JavaScript, Go and
  Rust carry `extra.declared_type` (the written type) and
  `extra.initializer_kind` (`aggregate`, `array`, `string`, `number`,
  `boolean`, `function`, `call`, `reference`, `other`), next to their
  existing `extra` keys. On tmux every `const struct cmd_entry
  cmd_<name>_entry` of the 61 `cmd-*.c` command files is a node, so a
  `jq` query over `graph.json` groups the command family
  (`docs/reference/graph-json.md`). The extraction fingerprint gains
  `declShapes=2`, so cached extractions are redone once
  (openspec change `declaration-symbol-shapes`, #164 section 3).
- **C, Scala, Elixir, Svelte and Vue are parsed; C/C++ `#include` becomes
  an `imports` edge.** `tree-sitter-c` (ABI 11, `99151b1`) is compiled in, so
  `.c` files stop logging `No grammar for c` and give functions, structs,
  unions and enums with a body, typedefs and includes. `.h` files now use the
  `cpp` grammar (which parses C headers and header-only C++ libraries alike),
  matching the grammar registry. `tree-sitter-scala` (`211bb72`) and
  `tree-sitter-elixir` (regenerated at ABI 11 with CLI 0.16.9) are compiled
  in and `.scala`, `.sbt`, `.ex`, `.exs` get default extractors: Scala
  classes, objects, traits and functions; Elixir `defmodule` modules and
  `def`/`defp`/`defmacro` functions, `alias`/`import`/`require`/`use` as
  `Import` nodes; Scala imports resolve like Java ones and Elixir module names
  to the `defmodule` node of `lib/<path>.ex`, else to `external:<name>`. The
  `<script>` blocks of `.svelte` and `.vue` files are
  parsed with the TypeScript or TSX grammar, with line numbers of the
  component file; the component is the module node and its imports resolve
  like TypeScript ones. Every `#include` of a C/C++ file becomes one
  `imports` edge per target: a quoted include resolves against the including
  directory, then the including file's nearest enclosing `include/`
  directories, the repository root and `src/`, then the other `include/`
  directories (two or more hits there count as ambiguous, never guessed);
  otherwise `external:<name>`, with a C-specific node id; a macro include
  gives no edge and no `Import` node. The build logs the
  resolved/external/unresolved/ambiguous include counts. Node ids of C/C++
  files now include the extension, so `foo.c` and `foo.h` no longer collide;
  `.inl`, `.ipp` and `.tpp` are parsed as C++. Graphs of C,
  C++, Scala, Elixir, Svelte and Vue corpora gain symbols and edges, so their
  communities change; the extraction cache is redone once, and adding or
  removing a C/C++ file re-extracts the C/C++ files. A struct, union or enum
  or class specifier without a body (`struct item *p`, `class Fwd;`) is no
  longer a node in C++ either. Only `.nix` still has no grammar (openspec change
  `tree-sitter-missing-grammars`, #158, #164).
- **Bunch hierarchy: clusters of clusters (`--bunch-levels N|auto`).** With
  `--cluster-algorithm bunch`, level `k+1` is a Bunch search on the graph
  whose nodes are the clusters of level `k`, weighted by the number of file
  pairs that cross two clusters; a cluster with no crossing edge stays alone,
  and a level is kept only when it has fewer clusters than the one below.
  `auto` stops once a level has at most `--bunch-target-clusters` clusters
  (default 8). `--cluster-level L` chooses the level the symbols receive as
  their community (default 1). `graph.json` gains an optional
  `community_hierarchy` section (per level: cluster count, MQ, parent of every
  cluster) and `GRAPH_REPORT.md` one line per level. With the default options
  nothing changes (openspec change `bunch-hierarchy`).
- **Python `imports` edges.** The tree-sitter path reads every `import` and
  `from … import …` of a Python file (module level, function bodies, `try`,
  `if TYPE_CHECKING:`) and resolves it to the module file of the repository
  under the source roots: directories with a `pyproject.toml`, `setup.py` or
  `setup.cfg` and their `src/`, the tops of `__init__.py` chains, every root
  tried so a namespace package spread over several distributions resolves, or
  the roots of `resolve: { ".py": { kind: package, roots } }`. Standard-library
  and third-party modules end on one `external:<name>` node; an import whose
  package is in the corpus but whose module is not is counted as unresolved
  and creates nothing. One edge per file pair, with `sites` and `deferred` in
  its metadata; the build prints the roots and the resolved/external/unresolved
  counts. On the `libs` directory of LangGraph (260 files, tests left out) the
  graph goes from 0 to 1,917 Python `imports` edges (799 file pairs); on
  gothinkster/flask-realworld-example-app from 0 to 99 (50 file pairs). Cached
  Python extractions are not reused: their cache key now names the resolver
  version and the source roots (openspec change `python-import-resolution`,
  #164).
- **`graphos view` covers the whole OpenSpec workspace state.** `view changes`
  now prints `lastModified`, filters with a repeatable `--status`
  (`in-progress`, `complete`, `archived`, `no-tasks`), lists archived changes
  with `--archived`, and prints the `openspec list --json` shape with `--json`
  (its `changes` array equals `openspec list --json`'s on this repository).
  `view artifacts` takes a change name as well as a directory, marks each
  artifact `done`, `pending` or `not-applicable` (a spec is expected for every
  capability the proposal names) and prints at `--depth summary|full|sections`.
  `view diff` applies delta specs as OpenSpec 1.13.0 does (ADDED / MODIFIED /
  REMOVED, bullet form included / RENAMED; exact name matching with
  case/spacing near-misses reported; a MODIFIED block that drops a scenario
  is flagged; unmentioned requirements are unchanged, where it used to report
  every one of them as removed), shows requirement ids and a line diff for
  modified requirements, diffs a whole change with `--change`, and ends with
  a validation section (`--strict` exits 1 on a mismatch; already-synced
  no-ops are warnings). `view
  dashboard` adds the archived count, spec count, artifact completeness,
  `lastModified` per change and risks for tasks without artifacts, artifacts
  without tasks, pending artifacts and stale changes (`--stale-days`, default
  30). The logic lives in `Graphos.UseCase.OpenSpecView.*` on top of the
  `openspec-view` package's task reader; `lastModified` is computed here
  because that package pads milliseconds on the wrong side (32 ms printed as
  `.320`). Conventions are documented in `docs/reference/cli.md` (openspec
  change `openspec-view`).
- **`.xml` files are detected, one `File` node each.** `pom.xml`, Android
  layouts and manifests now appear in the graph and in the coverage report
  as file-level nodes (no element structure). They count as detected files
  but never as stubbed ones (new `File-level only:` line in the report when
  any is present), so Android/Maven repositories do not trip the
  stub-coverage warning. Drop `.xml` from `file_extensions.code` to opt out
  (#163).
- **`.json` files are detected by default pipeline runs.** `.json` had a
  default extractor (file granularity) but was missing from the default
  `file_extensions.code`, so only directory-only detection saw it. Each JSON
  file now adds one node; on this repository that is 25 nodes. The
  directory-only fallback list is now derived from `file_extensions`
  defaults instead of being a second hand-kept copy, which also makes it
  detect `.pl`/`.pm`/`.psgi` (#163).
- **Haskell `calls` edges.** The Haskell extractor reads each top-level
  function's body through its line range (type signature, comments, string
  and character literals left out) and emits a `calls` edge (confidence 0.8)
  to each function of the same file it names. A name declared in another file
  becomes an edge when the caller's imports bring it in from exactly one
  module of the corpus that declares it: qualified uses (`S.get`) are looked
  up only in the module imported as `S`, import and `hiding` lists are
  honoured, and an ambiguous or external name gives no edge. `graphos
  callers` / `callees` now work on Haskell graphs. On this repository the
  graph goes from 0 to 5,810 Haskell `calls` edges (3,159 same file, 2,651
  cross file) with the same 25,378 nodes; 49 of a 50-edge sample are right.
  Cached Haskell extractions are rebuilt (`haskellDecls=3` in the
  fingerprint) (openspec change `haskell-call-edges`, #297).
- **`graphos callers <node>` and `graphos callees <node>`.** Both resolve the
  node like `neighbors` and follow `calls` edges in one direction, up to
  `--depth` hops (default 1); each row carries the distance, the node's kind,
  file and line range, and the edge confidence. A graph with no `calls` edge
  is reported as such (exit 1, JSON `{"error":"no_call_edges"}`) instead of
  an empty list (openspec change `function-call-graph`, #297).
- **`calls` edges at the default `function` granularity.** The tree-sitter
  extractor now collects calls inside function and method bodies, which stay
  opaque for nodes: no node is added. On the `test-corpus/ts-calls` fixture
  the graph goes from 0 to 3 `calls` edges with the same 8 nodes.
- **A call nested in another call emits its own `calls` edge.** `parse({ x: f(y) })`,
  `f(x).map(g)` and `send(toView(x))` now give an edge to `f` and `toView`; before,
  only the outermost call did. Only the Ruby wrapper pair (`method_call` over its
  `call`) counts once. On solario-core the
  graph goes from 37,686 to 63,019 `calls` edges with the same nodes. Cached
  extractions are rebuilt (`callEdges=2` in the fingerprint).
- **`mode: lsp` keeps its server alive and emits `calls` edges.** `initialize`
  now sends the real Graphos process id (the constant `42` made
  `typescript-language-server` exit after 3 s) and declares the `references`
  and `callHierarchy` client capabilities, so servers advertise call
  hierarchy. Document URIs are absolute `file://` URIs, and symbol requests
  are asked at the symbol's name (`selectionRange`). On the
  `test-corpus/ts-sample` fixture the graph goes from 3 nodes and 0 edges to
  5 nodes and the 3 expected `calls` edges (openspec change
  `lsp-project-session`, #293, #294, #295).
- **Per-server LSP session options in `graphos.yaml`.** Each `lsp:` entry
  accepts `initialization_options`, `timeout_seconds` (default 300),
  `call_hierarchy` (`auto` | `on` | `off`), `call_hierarchy_max_symbols`
  (default 5, 0 = every symbol) and `max_restarts` (default 1). Invalid values
  fail config loading with a message naming the extension and the key.
- **A dead language server is reported and restarted.** Its exit status and
  the file in flight are logged, it is restarted up to `max_restarts` times,
  and when no restart remains one summary line names the server, the exit
  status and the number of files not extracted.
- **`graphos source <node>` prints a node's code.** The command resolves the
  node like `neighbors`, reads its file under `--root` (default `.`) and prints
  its numbered lines, with `--context N` and `--json`. It exits non-zero, naming
  the cause, when the node has no line range, the file is missing or shorter
  than the node, and warns when the lines no longer match the node's
  `body_hash` (openspec change `function-source-access`, #298).
- **Haskell declaration nodes carry `line_start`, `line_end` and `signature`.**
  The line-based Haskell extractor now records where each top-level
  declaration starts and ends and its type signature (or first line). On this
  repository 3,285 Haskell declarations gain a range, all passing the range
  sanity check; node ids are unchanged. Because colliding ids now merge toward
  the file that declares the name, 28 nodes change `source_file` and 96
  `documents` edges move with them. Rebuild Haskell graphs to get the fields;
  cached Haskell extractions are invalidated by the extraction fingerprint.

### Changed
- **Community labelling requests let a caller's timeout through.** The
  chat client behind labelling now re-throws asynchronous exceptions instead
  of turning them into an LLM error; its request is otherwise unchanged
  (openspec change `conversation-summarization`).
- **`select_context` prepares its per-graph data once.** The MCP server keeps
  a prepared selection context in its live state (code graph and history
  view, rebuilt on every state change): lowercased labels, parsed capture
  timestamps, node → community maps, bridges, community representatives and
  a successor table for shortest paths. A call makes one pass over the labels
  (shared by classification and selection, which the handler used to do
  twice) and otherwise works on its candidates; edges are read from the
  selected nodes' key ranges instead of a scan of every edge, and the
  path-based strategy runs a breadth-first search over the successor table
  instead of converting the graph to FGL per call. Results are identical —
  same nodes, order, edges, communities and bridges, with or without the
  recency boost — which a QuickCheck property checks against a copy of the
  previous implementation. On a synthetic 100k-node graph the median call
  drops from 92–1,554 ms to 0.7–46 ms depending on the query class (see
  `openspec/changes/context-selection-performance/BENCHMARK.md`); the new
  `select-context-timing` benchmark (`cabal bench select-context-timing`)
  measures it (openspec change `context-selection-performance`, #13).
- **A cross-file call ends on the called function.** A call to an imported
  name now ends on the definition of that name in the imported file when the
  corpus declares exactly one, instead of on that file's module node; a
  callee outside the corpus or declared twice keeps the module target. Cached
  extractions from earlier versions are not reused (`callEdges=1` in the
  extraction fingerprint).
- **LSP `calls` edges start at the caller's own file.** The source node id of
  an incoming call is built from `from.uri`, not from the callee's file, so a
  cross-file caller id changes from "callee file + caller name" to "caller
  file + caller name". LSP graphs had no `calls` edges before (the server
  died first), so few stored ids are affected.
- **The frontend left the Haskell repository.** `studio/` (the Elm Graphos
  Studio SPA) and `assets/viewer/` (the HTML viewer assets) are now owned by the
  separate `graphos-studio` repository, which brings its own Elm 0.19.2
  toolchain, tests, and CI. `devenv.nix` no longer provides `elm`, `elm-test`,
  `elm-format`, or `elm-review`, the in-repo `Studio CI` workflow and the
  `studio-contract` job are gone (the `fixture` job still emits `graph.json` for
  the frontend's contract check), and `graphos serve` resolves the viewer from
  the `--frontend-dir` bundle as before. The `graphos view` backend
  (`openspec-view`) is no longer vendored here either: it is its own package in
  `graphos-studio`, fetched through `cabal.project`'s
  `source-repository-package` stanza. `README.md` and `CONTRIBUTING.md` now
  document the frontend setup against `graphos-studio`
  (openspec change `split-graphos-studio`, D3/D5).

## 0.3.0 - 2026-11-20

### Documentation
- **Documentation overhaul (Diátaxis + drift guard).** `docs/` is restructured
  into Tutorials, How-to/Workflows, Reference, and Explanation with
  `docs/README.md` as the single index; internal notes and point-in-time
  snapshots move to `docs/internal/`. `README.md` is rewritten as a ~150-line
  front door with one LSP security section. `CONTRIBUTING.md` now defers to
  `GITFLOW.md` for the branch model and to `docs/reference/release-policy.md`
  for releases instead of duplicating a `develop`-based flow. The workflow
  index matches the 18 files on disk, the MCP reference lists all 13 tools, and
  a new `tests/DocsSpec.hs` runs in `cabal test` to fail on broken links,
  anchors, workflow-index drift, MCP tool drift, CLI coverage gaps, or
  duplicated README sections.

### Added
- Tree-sitter grammars for PHP, Kotlin (aliased to the Java parser), Perl, and
  C# are registered, plus vendored Perl/C# parsers and Hackage PHP; Java
  imports of the form `a.b.C` now resolve to `source-root/a/b/C.java`.
- Kotlin import resolution (AVI-1765): `import a.b.C` resolves against
  `src/main/kotlin` / `src/test/kotlin` first, then the Java source roots for
  Kotlin/Java interop, then falls back to an external node.
- **Stub extraction is now a visible, reported outcome.** Any code file that
  falls through to stub extraction (no tree-sitter/LSP structure) is now
  named at INFO level with a per-extension breakdown (was silent debug
  logging), and `GRAPH_REPORT.md` gains an "Extraction Coverage" section
  (`Files detected`, `Files with structure`, `Stubbed: N (.ext n, …)`). A
  corpus where stubbed files exceed 50% additionally states that the graph
  likely under-represents the corpus and names the dominant stubbed
  extension.

### Fixed
- **PHP, Perl, C# and Kotlin now actually produce import edges and labelled
  import nodes (AVI-1765).** Their grammars write the specifier unquoted, so
  `Convert.extractSpecifier` — which only looked for string literals — yielded
  nothing: `Import` nodes carried an empty label and no `imports` edge, which
  the `import-resolution` spec forbids. Alongside that, PHP's import forms
  (`namespace_use_declaration`, `include`/`require` expressions) were missing
  from the emission whitelist, C#'s file root `compilation_unit` was missing
  from `structureTypes` (so `.cs` files had no module node and their `using`
  edges had no source), and three Perl node names in the whitelists did not
  exist in the vendored ABI 11 grammar — `use Foo;` is `use_no_statement` and
  a named `sub f { }` is `function_definition`. Verified node names are
  recorded in `vendor/README.md`.
- **Declarations that name themselves with a non-`identifier` node no longer
  collapse onto one empty node id.** Perl `package Shop::Cart;`
  (`package_name`), PHP `namespace Shop;` (`namespace_name`), C#
  `namespace A.B { }` (`qualified_name`) and C#/Java field declarations (the
  name sits in the `variable_declarator`) all resolved to no identifier, so
  each got the node id `""` — and every such node in a corpus collided on
  that id when the per-file extractions were merged, leaving exactly one
  survivor for the whole graph.
- **Every YAML and JSON file in a corpus collapsed into one node.** A
  tree-sitter `document` node has no identifier child, so it fell to the same
  empty node id as the declarations above and only one survived the merge.
  A `document` *is* its file, so it is now named after the file like any
  other root. Measured on Apache Fineract: 92 YAML/JSON files, 1 node in the
  graph before the fix.
- **`.pl`, `.pm` and `.psgi` are in `fecCode`.** They were registered as
  tree-sitter extensions but absent from the file-category defaults, so Perl
  files were never detected and never reached the extractor.
- **Java imports resolve across source roots.** Resolution walked only the
  importing file's ancestors, so a class under `src/test/java` could not
  resolve an import of a class under `src/main/java`. Candidate roots now
  include each ancestor's `src/main/java` and `src/test/java`. Static imports
  (`import static a.b.C.m;`) resolve to the enclosing type, and a file is
  never its own import target.
- Java wildcard imports deduplicate source files discovered across ancestor
  directories.
- Apply review-driven changes from AVI-10 verdicts (AVI-11).

### Changed
- Node ids now use the `<dirHash>_<stem>_<kind>:<identifier>` layout (Group 3
  node identity, `idScheme=2`), with a `#L<line>` suffix for in-file
  collisions; `makeNode` labels nodes with the identifier and stores the
  normalized declaration text as the bounded signature. Caches/checkpoints
  built with the previous layout miss.

## 0.2.0 - 2026-10-29

### Fixed
- `--cluster-only` now persists its output: `graph.json` (with communities
  filled, written atomically), the report exports and `community_graph.json`
  under `--community-graph`, plus the checkpoint, instead of dropping them.
- Leiden no longer collapses code graphs: doc↔code co-location links are
  capped (one node per doc file to one node per code file; docs spanning more
  than 25 code files are skipped), `--edge-density Sparse` drops the
  co-location heuristic, community detection and cohesion run on the
  undirected projection, and `addEdges` merges adjacency sets instead of
  keeping only the old set.

## 0.1.1 - 2026-10-20

### Changed
- **`graph.json` is now a JSON Graph Format (JGF) document** (media type
  `application/vnd.jgf+json`, spec at jsongraphformat.info): the graph lives
  under a top-level `graph` object with `directed: true`,
  `type: "graphos.code-knowledge-graph"`, `nodes` (object keyed by id),
  `edges` (array), and `metadata`.
  - Node `id`/`label` stay top-level; `file_type`, `source_file`,
    `community_id`, `line_start`/`line_end`, `signature`, `kind`, `degree`,
    `is_bridge` and `extra` moved under node `metadata`.
  - Edge `source`/`relation`/`target` stay top-level; `id`, `weight`,
    `confidence` and `extra` moved under edge `metadata`.
  - Graph-level `communities`, `cohesion`, `god_nodes`, `community_labels`,
    `community_aggregates`, `compositions`, `embeddings_path`, `null_model`,
    `graph_hash` and a new `schemaVersion` ("1.0") live under
    `graph.metadata.graphos`.
  - **Compatibility**: the reader still loads legacy top-level `nodes`/`edges`
    files during a deprecation window (detected by the absence of the
    top-level `graph` key). JGF documents whose major `schemaVersion` is
    unsupported are rejected with a clear error.
  - **Migration**: `graphos migrate-graph <file>` rewrites a legacy graph to
    the JGF envelope (in place, or via `--output`); the next full run also
    rewrites files automatically.
  - The checkpoint file (`graph.checkpoint.json`) carries the same envelope.
  - Files are now readable by any standard JGF tooling.
- **`--embed` peak memory is now bounded to a single live copy of the vector set**
  instead of scaling as a multiple of it (drops ~15-20 GB → under ~2 GB at
  100k nodes × 768 dims): embedding vectors switched from boxed `[Double]` to
  compact unboxed `Vector Double` (~8 B/dim vs ~40-48 B), the node-to-vector
  assignment is folded incrementally per batch via the streaming sidecar path
  (no full fresh-table/union-table copy), and `gEmbeddings` is released after
  semantic-edge inference so clustering, analysis, and export never hold the
  table live (vectors remain in the `embeddings.json` sidecar and are re-loaded
  on demand). Semantic code↔doc inference streams doc vectors one at a time.
  Wire formats (sidecar, cache files, `graph.json`) are unchanged; the legacy
  `embedding.streaming` config key is ignored (streaming is now the only mode).

### Fixed
- **`--embed` no longer sends arbitrary-length documents to `/v1/embeddings`.**
  Each input is now truncated to `embedding.maxTokens` (default 512) before the
  request, so a long document can no longer overflow a small encoder's context
  window and be rejected (e.g. a 512-token model served by llama-server
  answering HTTP 500 on oversized inputs). Set `embedding.maxTokens: 0` to
  restore the previous unbounded behavior.

## 0.1.0.0

### Initial release
- LSP-based code extraction (universal language support)
- Knowledge graph construction
- Leiden community detection
- God nodes, surprising connections, suggested questions
- Export: JSON, HTML, Obsidian, Neo4j Cypher, GraphML, SVG
- MCP server (placeholder)
- File watching (placeholder)
- Incremental updates

### Changed
- **Tree-sitter extraction granularity is now configurable and defaults to `function` level.**
  Statement-level nodes (assignments, returns, conditionals, parameters, local
  variables, JSON key-value pairs) are no longer extracted by default. This
  reduces node counts ~5-10x on statement-dense codebases and proportionally
  speeds up clustering, export, and queries.
  - New levels: `fine` (previous behavior), `function` (default), `file` (one node per file).
  - Resolution order: CLI `--granularity` flag → per-extension `granularity:` in
    `extractors:` config → global `granularity:` in `graphos.yaml` → built-in default.
  - `.json` files default to `file` granularity (one node per file; lock files
    no longer inflate the graph).
  - **Rollback**: add `granularity: fine` to `graphos.yaml` to restore the previous output.
- Leiden community detection now scales to 100k+ node graphs (16x faster at
  100k nodes: 169s → 10.5s, compiled): in-place assignment updates, batched
  refinement, incremental merge indexing.
- **MCP query path now caches `GraphIndex` and `CachedFGL` at load time** (was
  rebuilt per request). `query_graph` and `shortest_path` latency drops from
  O(N) to O(k) on the second and subsequent calls. `handleQueryGraph` now
  makes a single query invocation (was 3). `bridge_nodes` uses the cached FGL
  (was rebuilt per call).
- **MCP `query_graph` response gains fields**: `verdict`, `best_score`, `hash`,
  `suggestions`. `traverse` field kept as `mode` echo for one release.

### Fixed
- **Go, Rust and Ruby emit `imports` edges in tree-sitter mode** (#83). Each
  edge has the TypeScript shape: it goes from the file's module node to a
  placeholder whose `source_file` is the imported repo file, or
  `external:<name>`. A Go internal package import becomes one edge per
  non-test file of the package, with weight `1/n` and the alias kept in
  `extra.alias`. Rust resolves `crate::`/`self::`/`super::`, workspace crates,
  groups and globs over the module files. Ruby resolves `require_relative` and
  in-repo `require`. Each Rust `use` now gets its own `Import` node per
  occurrence (the id gains `#L<line>`), and a `use` inside a function body is
  no longer dropped.
- **`--embed` no longer sends arbitrary-length documents to `/v1/embeddings`.**
  Each input is now truncated to `embedding.maxTokens` (default 512) before the
  request, so a long document can no longer overflow a small encoder's context
  window and be rejected (e.g. a 512-token model served by llama-server
  answering HTTP 500 on oversized inputs). Set `embedding.maxTokens: 0` to
  restore the previous unbounded behavior.
- `mergeSmallCommunities` no longer silently drops nodes when a community that
  received members from an earlier merge is itself merged.
- Haskell stub extraction: cross-file `imports` edges now resolve via canonical
  module IDs; no more truncated 20-char junk labels; declarations carry kinds.
- `GRAPH_REPORT.md` and `graph.json` are now generated from the same enriched
  graph state (totals always match); duplicate surprising connections removed.
- `span_build`/`span_cluster` debug-trace durations now measure forced work
  instead of thunk creation.
- The debug-trace `traces/` directory is only created when tracing is enabled
  and events were emitted.
- **FGL node indexing is now bijective** (sequential `0..N-1` indices, was
  hash-based `nidToInt`). Two distinct `NodeId`s that collided under the old
  hash no longer silently lose one node — `shortestPath`/`articulationPoints`/
  `biconnectedComponents`/`dominators` now find paths/bridges through
  collision-prone node pairs.
