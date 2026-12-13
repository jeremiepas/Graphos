## Why

While `graphos serve` runs, every read response (`/api/query`, `/api/symbols`,
`/api/neighbors`, `/api/research`, `/api/slice/*`, `/api/groups`, and the static
`graph.json` itself) answers `Access-Control-Allow-Origin: *`, so any website the
user visits can read the whole served graph: symbol names, file paths, signatures
and saved group queries of a possibly private codebase (jeremiepas/Graphos#383).
PR #380 already limited preflights and writes to an origin allow-list; reads were
left open. Once the wildcard is gone, DNS rebinding (a hostile name resolving to
`127.0.0.1`) is the remaining way for a page to read the API, so the `Host`
header must be checked too.

## What Changes

- **BREAKING**: read responses (every `/api/*` route and every static file served
  by `graphos serve`) no longer carry `Access-Control-Allow-Origin: *`. They echo
  the request's `Origin` with `Vary: Origin` only when it is allowed: loopback
  (`http(s)://localhost`, `127.0.0.1`, `[::1]`, any port) or listed in
  `GRAPHOS_SERVE_ALLOWED_ORIGINS` — the same allow-list #380 applies to writes.
  A refused origin gets the response without any allow-origin header, so the
  browser withholds it from the page.
- New explicit, documented-unsafe opt-in: a `*` entry in
  `GRAPHOS_SERVE_ALLOWED_ORIGINS` restores `Access-Control-Allow-Origin: *` on
  reads and disables the `Host` check. It does not widen the write policy.
- New `Host` header check on every request served by `graphos serve` (and the
  plain static and query servers): the host must be a loopback name, an IP
  literal, the configured bind host, or the host of an origin listed in
  `GRAPHOS_SERVE_ALLOWED_ORIGINS`; otherwise the request gets a 403 before any
  handler runs.
- Preflight and write behaviour of #380 is unchanged.

## Capabilities

### New Capabilities

(none)

### Modified Capabilities

- `query-http-port`: the "CORS and content type for API responses" requirement
  drops the unconditional `Access-Control-Allow-Origin: *` in favour of the
  origin allow-list (reads, preflights and writes), the `*` opt-in, and the
  `Host` check against DNS rebinding.

## Impact

- Code: `src/Graphos/Infrastructure/Server/QueryAPI.hs` (read responses),
  `src/Graphos/Infrastructure/Server/Static.hs` (static files, Host guard wiring),
  a new `src/Graphos/Infrastructure/Server/OriginPolicy.hs` holding the origin and
  Host checks; tests in `tests/Graphos/Infrastructure/Server/`.
- Clients: graphos-studio's dev stack (Studio on `http://127.0.0.1:8090`,
  API on `http://127.0.0.1:8080`) is loopback on both ends and keeps working
  without configuration. A Studio or `graph.html` opened from another origin or
  from `file://` (Origin `null`) must be listed, served by `graphos serve`
  itself, or use the `*` opt-in.
- Docs: `docs/reference/cli.md` (serve), `CHANGELOG.md` (Unreleased, upgrade note).
- Workflow docs: 04-query, 14-symbols, 15-neighbors, 18-cypher-write describe
  the HTTP port these responses belong to; no workflow step changes.
