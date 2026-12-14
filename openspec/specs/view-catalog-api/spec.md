# view-catalog-api Specification

## Purpose
HTTP endpoints of `graphos serve` that enumerate the view files of the served output directory
and return one view, normalized to the canonical nodes/edges shape, so the viewer and other
HTTP clients never scrape the static directory or parse Cytoscape.js themselves.

## Requirements

### Requirement: View catalog endpoint

`GET /api/views` SHALL return HTTP 200 with a JSON object
`{"views": [...], "truncated": <bool>, "limit": 200}` listing the views of the served `views/`
directory (capability `json-view-ingest`), sorted by identifier, at most 200 entries;
`truncated` SHALL be `true` exactly when more views exist. Each entry SHALL carry `id`, `title`,
`source` (the path relative to the served directory, `views/<id>.json`, never an absolute
path), `bytes`, and `valid`. A valid entry SHALL also carry `nodes` and `edges` (the normalized
counts); an invalid entry (malformed, oversize, beyond a bound) SHALL carry `valid: false` and
the `error` message instead of counts, and its `title` SHALL be its identifier. When the
`views/` directory does not exist or holds no view, the response SHALL be `{"views": [],
"truncated": false, "limit": 200}` with status 200. Files that are not views (symbolic links,
invalid names, non-`.json` files, sub-directories) SHALL NOT appear. A view file SHALL be
decoded again only when its size, modification time, status-change time or inode changed since it
was last catalogued.

#### Scenario: Catalog lists views with counts

- **WHEN** `views/a.json` (title `Alpha`, 3 nodes, 2 edges) and `views/b.json` (Cytoscape.js, 2 nodes, 1 edge) exist and `GET /api/views` is called
- **THEN** the response is 200 with `views` = `[{id:"a",title:"Alpha",nodes:3,edges:2,source:"views/a.json",valid:true,…},{id:"b",title:"b",nodes:2,edges:1,source:"views/b.json",valid:true,…}]` and `truncated` = `false`

#### Scenario: Malformed file listed as invalid

- **WHEN** `views/broken.json` holds `{"nodes": [` and `GET /api/views` is called
- **THEN** its entry has `valid: false` and an `error` stating the file is not valid JSON, and no `nodes`/`edges` counts

#### Scenario: No views directory

- **WHEN** the served directory has no `views/` sub-directory and `GET /api/views` is called
- **THEN** the response is 200 with an empty `views` array

#### Scenario: Symbolic links and invalid names are not listed

- **WHEN** `views/` holds `ok.json`, a symbolic link `link.json`, `.hidden.json`, `notes.txt` and a directory `sub/`
- **THEN** the catalog lists exactly `ok`

### Requirement: View fetch endpoint

`GET /api/view?id=<id>` SHALL return HTTP 200 with the normalized view as JSON:
`{"id": <id>, "title": <title>, "nodes": [{"id","label",…}], "edges": [{"from","to","relation",…}]}`,
the optional node fields (`title`, `group`, `kind`, `source_file`) and edge field (`label`)
present only when the file gave them. The endpoint SHALL answer: 400 with
`{"error": …}` when `id` is missing or not a valid view identifier (no file system access is
made for it); 404 with `{"error": …, "id": <id>}` when no view of that identifier exists
(including symbolic links and entries resolving outside `views/`); 413 with `{"error": …,
"id": <id>, "limit_bytes": 8388608}` when the file exceeds 8 MiB; and 422 with
`{"error": <normalization message>, "id": <id>}` when the file is malformed or exceeds a
content bound. A Cytoscape.js file SHALL be returned in the canonical shape. A view file SHALL be opened without following a symbolic link and without blocking, and SHALL be
checked as a regular file within the byte limit on the opened file itself before it is read, so
an entry replaced by a symbolic link or a FIFO between listing and reading is refused (404) and
never read. Error bodies of both routes SHALL carry fixed messages, never an exception text or a
file system path. Every JSON response SHALL carry `X-Content-Type-Options: nosniff`.

#### Scenario: Fetch returns the normalized view

- **WHEN** `views/b.json` holds a Cytoscape.js document and `GET /api/view?id=b` is called
- **THEN** the response is 200 with `nodes` and `edges` arrays in the canonical shape, every node having a `label` and every edge a `relation`

#### Scenario: Traversal attempts are refused

- **WHEN** `GET /api/view?id=../graph`, `GET /api/view?id=%2e%2e%2fgraph`, `GET /api/view?id=/etc/passwd` or `GET /api/view?id=a%2Fb` is called
- **THEN** each response is 400 and no file outside `views/` is read

#### Scenario: Symbolic link escaping the directory is refused

- **WHEN** `views/leak.json` is a symbolic link to a JSON file outside `views/` and `GET /api/view?id=leak` is called
- **THEN** the response is 404 and the link target's content is not returned

#### Scenario: Entry swapped for a symbolic link is never followed

- **WHEN** `views/race.json` is repeatedly replaced, by rename, with either a regular view file or a symbolic link to a JSON file outside `views/` while `GET /api/view?id=race` and `GET /api/views` are called
- **THEN** no response contains the content of the link target

#### Scenario: FIFO does not block

- **WHEN** `views/fifo.json` is a named pipe and `GET /api/view?id=fifo` is called
- **THEN** the response is 404 without waiting for a writer

#### Scenario: Oversize file refused

- **WHEN** `views/big.json` is larger than 8 MiB and `GET /api/view?id=big` is called
- **THEN** the response is 413 naming the limit

#### Scenario: Malformed file refused with its message

- **WHEN** `views/bad.json` has an edge to an unknown node and `GET /api/view?id=bad` is called
- **THEN** the response is 422 and `error` names the edge position and the unknown node id

#### Scenario: Unknown id

- **WHEN** `GET /api/view?id=nope` is called and no `views/nope.json` exists
- **THEN** the response is 404

### Requirement: View endpoints follow the serve access policy

`/api/views` and `/api/view` SHALL be read routes of the `graphos serve` API and SHALL follow
capability `query-http-port`'s "CORS and content type for API responses" requirement unchanged:
`Content-Type: application/json; charset=utf-8`; an allowed `Origin` echoed with
`Vary: Origin`; no `Access-Control-Allow-Origin` for a refused or absent `Origin`; `*` only under
the `GRAPHOS_SERVE_ALLOWED_ORIGINS=*` opt-in; `OPTIONS` answered 200 for an allowed or absent
origin and 403 for a refused one; any method other than `GET` and `OPTIONS` answered 405; and
the `Host` guard applied before either route runs. Error responses SHALL carry the same origin
headers as success responses.

#### Scenario: Refused origin cannot read the catalog

- **WHEN** `GET /api/views` is called with `Origin: https://evil.example` and `GRAPHOS_SERVE_ALLOWED_ORIGINS` unset
- **THEN** the response has no `Access-Control-Allow-Origin` header and carries `Vary: Origin`

#### Scenario: Loopback origin is echoed

- **WHEN** `GET /api/view?id=a` is called with `Origin: http://localhost:5173`
- **THEN** the response carries `Access-Control-Allow-Origin: http://localhost:5173` and `Content-Type: application/json; charset=utf-8`

#### Scenario: Rebinding Host refused before the view routes

- **WHEN** `GET /api/views` is sent with `Host: attacker.example:8080` to a server bound to `127.0.0.1`
- **THEN** the response is 403 and the views directory is not read

#### Scenario: Writes are not accepted

- **WHEN** `POST /api/views` or `PUT /api/view?id=a` is called
- **THEN** the response is 405 and no file is written

#### Scenario: Preflight from a refused origin

- **WHEN** `OPTIONS /api/views` is called with `Origin: https://evil.example`
- **THEN** the response is 403 without `Access-Control-Allow-Origin`
