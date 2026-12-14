## ADDED Requirements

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
