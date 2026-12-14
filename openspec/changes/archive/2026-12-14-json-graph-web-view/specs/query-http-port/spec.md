## MODIFIED Requirements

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
