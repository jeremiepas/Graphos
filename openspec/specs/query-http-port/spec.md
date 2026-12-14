# query-http-port

HTTP API port for the query family, exposing the same JSON contract as `graphos ... --json` (PRD §13.1 commands, §13.2 `--json`/`--budget`, spec `query-cli-contract`) over Warp so the HTML navigator and other HTTP clients can call the real scored query path against a pre-loaded `graph.json`.

## Purpose

Expose the full query family as a zero-IO HTTP port so the HTML navigator and external clients can query the graph without forking or duplicating logic.

## Requirements

### Requirement: Query HTTP endpoint returns the CLI JSON contract
The `graphos serve` HTTP server SHALL expose `GET /api/query?q=<question>&mode=bfs|dfs&budget=<n>` that loads `graph.json` once at startup, runs `queryGraphWithIndexScored`, refines with `defaultRefineConfig`, and returns a single JSON document that is byte-for-byte field-equivalent to `graphos query "<question>" --dfs --budget <n> --json` for the same `graph.json`: the same `verdict`, `bestScore`, `hash`, `nodes` (id/label/score/source_file/community), `edges`, and `suggestions` (PRD §13.1 `graphos query`, §13.2 `--json`, §16.1 query < 500ms). No log lines or other text SHALL be interleaved in the response body.

#### Scenario: HTTP query equals CLI JSON for strong match
- **WHEN** the server is started against a `graph.json` and `GET /api/query?q=auth&mode=bfs&budget=2000` is called while `graphos query "auth" --budget 2000 --json` produces verdict `strong`
- **THEN** the HTTP response body parses as JSON with the same `verdict`, `bestScore`, `hash`, and the same set of `nodes[*].id` as the CLI `--json` output

#### Scenario: NoMatch returns suggestions and empty nodes
- **WHEN** `GET /api/query?q=zzzznonexistent` is called against a graph where the CLI reports verdict `none`
- **THEN** the response JSON has `verdict` equal to `"none"`, an empty `nodes` array, an empty `edges` array, and a non-empty `suggestions` array matching the CLI `--json` output

#### Scenario: DFS mode honored
- **WHEN** `GET /api/query?q=auth&mode=dfs` is called
- **THEN** the returned `nodes` set equals the set produced by `graphos query "auth" --dfs --json` against the same graph

#### Scenario: Budget defaults applied
- **WHEN** `GET /api/query?q=auth` is called with no `budget` query parameter
- **THEN** the server uses the default budget `2000` (matching `graphos query` default, PRD §13.2)

### Requirement: Query-family HTTP endpoints
The `graphos serve` HTTP server SHALL expose the full query family over HTTP with the same JSON contract as the corresponding CLI `--json` output (PRD §13.1 `path`/`explain`/`symbols`/`neighbors`, spec `query-cli-contract`): `GET /api/path?from=<a>&to=<b>` (returns `{"path": [...nodeIds], "hops": <n>}` or `{"path": null}`), `GET /api/explain?node=<id>` (returns the node detail JSON), `GET /api/symbols?name=<n>&json=true` (returns the `SymbolResult` JSON), and `GET /api/neighbors?id=<id>&depth=<n>&json=true` (returns the `NeighborsResult` JSON). Each endpoint SHALL share the single in-memory graph + index loaded at startup.

#### Scenario: Path endpoint matches CLI
- **WHEN** `GET /api/path?from=AuthModule&to=Database` is called
- **THEN** the response JSON `path` array equals the node-id sequence printed by `graphos path AuthModule Database` against the same graph, and `hops` equals `length(path) - 1`

#### Scenario: Path endpoint reports no path
- **WHEN** `GET /api/path?from=X&to=Y` is called for two nodes with no connecting path
- **THEN** the response JSON is `{"path": null}` with HTTP status 200

#### Scenario: Symbols endpoint returns SymbolResult JSON
- **WHEN** `GET /api/symbols?name=RequestHandler&json=true` is called
- **THEN** the response body parses as JSON with `found`, `not_found`, and `suggestions` fields matching `graphos symbols RequestHandler --json`

#### Scenario: Neighbors endpoint returns NeighborsResult JSON
- **WHEN** `GET /api/neighbors?id=<id>&depth=2&json=true` is called
- **THEN** the response body parses as JSON with `center_node`, `nodes`, `edges`, and `max_depth` fields matching `graphos neighbors <id> --depth 2 --json`

### Requirement: In-memory graph loaded once at startup
The `graphos serve` HTTP server SHALL load `graph.json` and build the `GraphIndex` exactly once at startup, hold them in memory for the lifetime of the server, and serve all `/api/*` requests that read the graph from that single loaded state without per-request file reads (PRD §16.1 query < 500ms). The view routes `/api/views` and `/api/view` (capability `view-catalog-api`) are the only `/api/*` routes that read files per request: they read only the regular files directly inside the served directory's `views/` sub-directory, each bounded to 8 MiB, and never read or reload `graph.json`. If the configured `graph.json` cannot be loaded, the server SHALL exit with a non-zero status and a clear error message before binding the port; the absence of a `views/` directory SHALL NOT prevent startup.

#### Scenario: Repeated requests do not reload the file
- **WHEN** two consecutive `GET /api/query?q=auth` requests are made to a running server
- **THEN** both responses return the same `hash` for the same query, and the `graph.json` file is not read a second time after startup

#### Scenario: Missing graph.json fails fast
- **WHEN** `graphos serve --graph nonexistent/graph.json --port 8090` is started
- **THEN** the process exits with a non-zero exit code and prints an error mentioning the missing file, and no port is bound

#### Scenario: View routes do not touch graph.json
- **WHEN** `GET /api/views` and `GET /api/view?id=a` are called on a running server
- **THEN** only `views/` entries are read, `graph.json` is not read again, and the in-memory graph served by `/api/query` is unchanged

#### Scenario: Missing views directory does not block startup
- **WHEN** `graphos serve --dir graphos-out` is started with `graphos-out/graph.json` present and no `graphos-out/views/`
- **THEN** the server starts and `GET /api/views` answers an empty catalog

### Requirement: Serve CLI flags control the API port
The `graphos serve` command SHALL accept `--graph <path>` (default `graphos-out/graph.json`) to select the graph the API serves, `--api-only` to serve only `/api/*` (no static files), and `--no-api` to serve only static files with no `/api/*` (reproducing the pre-change behavior) (PRD §13.1 `graphos serve`, §13.2 flags). The default behavior (no flag) SHALL serve both static files and the `/api/*` endpoints on the same port. The view routes `/api/views` and `/api/view` SHALL be part of `/api/*` for these flags: served by default and with `--api-only`, answered 404 with `--no-api`. They SHALL read views from the `views/` sub-directory of `--dir` (default `graphos-out/views/`) in every mode.

#### Scenario: Default serves both static and API
- **WHEN** `graphos serve --dir graphos-out --port 8080` is run with `graphos-out/graph.json` present
- **THEN** `GET /graph.html` returns the HTML, `GET /api/query?q=auth` returns the query JSON and `GET /api/views` returns the view catalog JSON

#### Scenario: No-api disables API
- **WHEN** `graphos serve --dir graphos-out --port 8080 --no-api` is run
- **THEN** `GET /api/query?q=auth` and `GET /api/views` return HTTP 404 and `GET /graph.html` still returns the HTML

#### Scenario: Api-only disables static files
- **WHEN** `graphos serve --api-only --graph graphos-out/graph.json --port 8081` is run
- **THEN** `GET /api/query?q=auth` returns the query JSON, `GET /api/views` returns the view catalog JSON and `GET /graph.html` returns HTTP 404

### Requirement: CORS and content type for API responses
Every `/api/*` response SHALL have `Content-Type: application/json; charset=utf-8`, except the plain-text `OPTIONS`, 404 and 405 answers. The server SHALL NOT answer `Access-Control-Allow-Origin: *` on any response — `/api/*` reads, writes, preflights, or the static files (`graph.json`, `graph.html`, the frontend bundle) of `graphos serve` — unless the operator opts in as described below. An origin is allowed when it is a loopback origin (`http://` or `https://` followed by `localhost`, `127.0.0.1` or `[::1]`, case-insensitive, with an optional numeric port) or when it appears in the comma-separated `GRAPHOS_SERVE_ALLOWED_ORIGINS` environment variable (scheme and host compared case-insensitively, trailing `/` ignored). An entry of that variable that is `null` or lacks `scheme://` SHALL be ignored with a warning at startup, since `null` is the origin of every sandboxed iframe. A response to a request whose `Origin` is allowed SHALL echo that origin in `Access-Control-Allow-Origin` and carry `Vary: Origin`; a response to a request with no `Origin` or a refused `Origin` SHALL carry `Vary: Origin` and no `Access-Control-Allow-Origin`, so a browser withholds it from a page on a refused origin. `OPTIONS` requests to `/api/*` SHALL return HTTP 200 with an empty body, `Access-Control-Allow-Methods: GET, POST, PUT, OPTIONS` and `Access-Control-Allow-Headers: Content-Type, X-API-Key, X-Api-Token, Authorization` when the origin is allowed or absent, and HTTP 403 without any `Access-Control-Allow-*` header when the origin is refused. Requests with a method a route does not accept (other than `OPTIONS`) SHALL return HTTP 405. Without a configured API token, the public `graphos-dev` token SHALL be refused (HTTP 403) on a write whose `Origin` is refused.

A `*` entry in `GRAPHOS_SERVE_ALLOWED_ORIGINS` is an explicit, documented-unsafe opt-in: read responses (every non-write `/api/*` route and every static file) SHALL then carry `Access-Control-Allow-Origin: *` and the `Host` check below SHALL be skipped. The `*` entry SHALL NOT make any origin allowed for preflights or writes.

Every request served by `graphos serve` (static files and `/api/*`) SHALL be refused with HTTP 403 before any handler runs when it carries a `Host` header whose host part (the port removed, case-insensitive, one trailing dot ignored) is none of: `localhost`, an IPv4 literal, a bracketed IPv6 literal, the host the server is bound to (`--host`), or the host of an origin listed in `GRAPHOS_SERVE_ALLOWED_ORIGINS`. A request without a `Host` header SHALL be served. This defeats DNS rebinding, where a hostile name resolves to the loopback address.

#### Scenario: CORS header present
- **WHEN** `GET /api/query?q=auth` is called with header `Origin: http://localhost:3000`
- **THEN** the response includes `Access-Control-Allow-Origin: http://localhost:3000`, `Vary: Origin` and `Content-Type: application/json; charset=utf-8`

#### Scenario: Refused origin gets no allow-origin on a read
- **WHEN** `GET /api/symbols?name=auth` or `GET /api/slice/overview` is called with header `Origin: https://evil.example` and `GRAPHOS_SERVE_ALLOWED_ORIGINS` unset
- **THEN** the response has no `Access-Control-Allow-Origin` header and carries `Vary: Origin`

#### Scenario: Listed origin is echoed on a read
- **WHEN** `GRAPHOS_SERVE_ALLOWED_ORIGINS=https://studio.example` and `GET /api/groups` is called with header `Origin: https://studio.example`
- **THEN** the response includes `Access-Control-Allow-Origin: https://studio.example`

#### Scenario: Read without an Origin carries no wildcard
- **WHEN** `GET /api/query?q=auth` is called with no `Origin` header
- **THEN** the response has status 200, `Content-Type: application/json; charset=utf-8` and no `Access-Control-Allow-Origin` header

#### Scenario: Static graph.json follows the same policy
- **WHEN** `GET /graph.json` is called on `graphos serve` with header `Origin: https://evil.example`
- **THEN** the file is returned without an `Access-Control-Allow-Origin` header, and the same request with `Origin: http://127.0.0.1:8090` echoes `http://127.0.0.1:8090`

#### Scenario: Wildcard opt-in restores * on reads only
- **WHEN** `GRAPHOS_SERVE_ALLOWED_ORIGINS=*` and `GET /api/query?q=auth` is called with header `Origin: https://evil.example`
- **THEN** the response includes `Access-Control-Allow-Origin: *`, while `OPTIONS /api/cypher/mutate` from that origin still returns 403 and a `POST /api/cypher/mutate` with `X-API-Key: graphos-dev` from that origin still returns 403

#### Scenario: OPTIONS preflight succeeds
- **WHEN** `OPTIONS /api/query` is called with header `Origin: http://localhost:5173`
- **THEN** the response has HTTP status 200, an empty body, `Access-Control-Allow-Origin: http://localhost:5173` and the allowed methods and headers

#### Scenario: OPTIONS preflight from a refused origin fails
- **WHEN** `OPTIONS /api/cypher/mutate` is called with header `Origin: https://evil.example`
- **THEN** the response has HTTP status 403 and no `Access-Control-Allow-Origin` header

#### Scenario: Rebinding Host is refused
- **WHEN** a request to `graphos serve` bound to `127.0.0.1` carries `Host: attacker.example:8080`
- **THEN** the response has HTTP status 403 and the request reaches no handler

#### Scenario: Loopback, IP and listed hosts are accepted
- **WHEN** a request carries `Host: localhost:8080`, `Host: 127.0.0.1:8080`, `Host: [::1]:8080`, `Host: 192.168.1.5:8080`, or `Host: studio.example` while `GRAPHOS_SERVE_ALLOWED_ORIGINS=https://studio.example`
- **THEN** the request is served normally

#### Scenario: Bind host name is accepted
- **WHEN** `graphos serve --host myhost.lan` receives a request with `Host: myhost.lan:8080`
- **THEN** the request is served normally

#### Scenario: null is never an allowed origin
- **WHEN** `GRAPHOS_SERVE_ALLOWED_ORIGINS=null,https://studio.example` and `GET /api/query?q=auth` is called with header `Origin: null`
- **THEN** the response has no `Access-Control-Allow-Origin` header, while `Origin: https://studio.example` is echoed

#### Scenario: POST rejected
- **WHEN** `POST /api/query` is called
- **THEN** the response has HTTP status 405

### Requirement: Query endpoint latency target
The `/api/query` endpoint SHALL respond within 500ms for a graph loaded in memory (PRD §16.1 query < 500ms) on a pre-built graph, excluding the one-time startup load. The endpoint SHALL NOT perform any file IO in the request hot path.

#### Scenario: Repeated query under latency target
- **WHEN** 10 consecutive `GET /api/query?q=auth` requests are made to a running server with the graph already loaded
- **THEN** each request completes in under 500ms measured server-side (no reload of graph.json)

### Requirement: Cypher mutation HTTP endpoint

The `graphos serve` HTTP server SHALL expose `POST /api/cypher/mutate` with a JSON
body `{"query": <string>, "persist": <bool, default false>}` that evaluates an
openCypher statement against the single in-memory graph loaded at startup and
returns the mutation summary JSON contract
(`{"summary": {...}, "rows": [...], "columns": [...], "truncated": bool}`, see
capability `cypher-mutation`). A read-only statement submitted to this route SHALL
evaluate as a normal read with an all-zero summary. When `persist` is `true`, the
server SHALL write the mutated graph back to the loaded `graph.json` path with a
timestamped backup, following capability `cypher-mutation`'s persistence rules.

#### Scenario: mutate over HTTP

- **WHEN** `POST /api/cypher/mutate` is called with body `{"query": "MERGE (n:Module {id: 'm9'})"}` against a graph without `m9`
- **THEN** the response body parses as JSON with `summary.nodes_created = 1` and the in-memory graph contains `m9` for subsequent `/api/*` reads

#### Scenario: persist flag writes graph.json with backup

- **WHEN** `POST /api/cypher/mutate` is called with body `{"query": "MERGE (n:Module {id: 'm9'})", "persist": true}`
- **THEN** a `graph.json.bak-<timestamp>` copy of the original exists and `graph.json` contains `m9`

#### Scenario: parse error returns 400 with message

- **WHEN** the route receives a body whose `query` does not parse
- **THEN** the response has HTTP status 400 with a JSON body containing the parse error message

#### Scenario: reads served from the mutated in-memory graph

- **WHEN** after a successful mutation `GET /api/neighbors?id=m9` is called
- **THEN** the response reflects the post-mutation in-memory graph state

### Requirement: Viewer payload endpoint

`graphos serve` SHALL answer `GET /api/payload` with the interned viewer payload of the graph it holds. This is the JSON document an embedded `graph.html` inlines, with keys `nodes`, `edges`, `strings`, `files`, `kinds`, `relations` and `aggregates`.
- The response SHALL carry `Content-Type: application/json` and `Cache-Control: no-store`.
- The route SHALL follow the read policy of the other API routes: allowed-origin echo, Host guard, 405 for other methods.
- Before building, the server SHALL refuse with 403 a request marked `Sec-Fetch-Site: cross-site` and a request whose `Origin` the allow-list refuses, unless reads are opened with `GRAPHOS_SERVE_ALLOWED_ORIGINS=*`.
- When the payload size estimated from the strings it would carry (ids, labels, source files, sources, and a fixed amount per node and per edge) exceeds the serve cap (256 MiB by default), the server SHALL answer 413 with a JSON body carrying `error`, `estimated_bytes`, `cap_bytes` and `hint`, without building the payload.
- The server SHALL build at most one payload at a time. A request arriving while one is being built and sent SHALL get 503 with `Retry-After`.

#### Scenario: Payload of the loaded graph

- **WHEN** a client requests `GET /api/payload` from `graphos serve` holding a 1,220-node graph in two communities
- **THEN** the response is 200 with the seven payload keys, 1,220 nodes and 2 aggregates, and is marked `no-store`

#### Scenario: Graph above the cap

- **WHEN** the estimated payload of the loaded graph exceeds the cap
- **THEN** the response is 413 with the estimate, the cap and a hint naming graphos-studio, and carries no payload

#### Scenario: Read policy

- **WHEN** the endpoint is requested with an allowed `Origin`, with another `Origin`, with `Sec-Fetch-Site: cross-site` and no `Origin`, and with `POST`
- **THEN** the allowed origin is echoed, the other origin and the cross-site request get 403 with no payload built, and `POST` answers 405

#### Scenario: One build at a time

- **WHEN** a second request arrives while a payload is being built and sent
- **THEN** it gets 503 with `Retry-After`, and a request after the first has finished is served

#### Scenario: Same payload as the embedded document

- **WHEN** a build writes an embedded `graph.html`, and `graphos serve` loads the `graph.json` of that build
- **THEN** `GET /api/payload` returns the same JSON value as the payload inlined in that `graph.html`, community compositions included
