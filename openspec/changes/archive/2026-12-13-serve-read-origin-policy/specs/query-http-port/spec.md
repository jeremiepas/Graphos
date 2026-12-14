## MODIFIED Requirements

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
