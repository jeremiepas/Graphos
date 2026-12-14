## ADDED Requirements

### Requirement: Viewer payload endpoint

`graphos serve` SHALL answer `GET /api/payload` with the interned viewer payload of the graph it holds. This is the JSON document an embedded `graph.html` inlines, with keys `nodes`, `edges`, `strings`, `files`, `kinds`, `relations` and `aggregates`.
- The response SHALL carry `Content-Type: application/json` and `Cache-Control: no-store`.
- The route SHALL follow the read policy of the other API routes: allowed-origin echo, Host guard, 405 for other methods.
- When the payload estimated from the node and edge counts exceeds the serve cap (256 MiB by default), the server SHALL answer 413 with a JSON body carrying `error`, `estimated_bytes`, `cap_bytes` and `hint`, without building the payload.

#### Scenario: Payload of the loaded graph

- **WHEN** a client requests `GET /api/payload` from `graphos serve` holding a 1,220-node graph in two communities
- **THEN** the response is 200 with the seven payload keys, 1,220 nodes and 2 aggregates, and is marked `no-store`

#### Scenario: Graph above the cap

- **WHEN** the estimated payload of the loaded graph exceeds the cap
- **THEN** the response is 413 with the estimate, the cap and a hint naming graphos-studio, and carries no payload

#### Scenario: Read policy

- **WHEN** the endpoint is requested with an allowed `Origin`, with another `Origin`, and with `POST`
- **THEN** the allowed origin is echoed, the other is not, and `POST` answers 405
