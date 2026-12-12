# mcp-request-limits Specification

## Purpose
Bound every MCP request: a per-message size cap, a per-call deadline with partial results, node caps that callers can only lower, and malformed requests answered with JSON-RPC errors without stopping the server.

## Requirements

### Requirement: Per-request node cap

The system SHALL bound the number of nodes expanded by an MCP request to a
configurable `maxRequestNodes`, returning partial results with truncation
metadata when the cap is reached.

#### Scenario: expansion hits node cap
- **WHEN** `get_neighbors` targets a node whose neighborhood exceeds `maxRequestNodes`
- **THEN** at most `maxRequestNodes` nodes are returned
- **AND** the response includes `truncated: true` and an `omitted` count

#### Scenario: small neighborhood not truncated
- **WHEN** a neighborhood is within the cap
- **THEN** the full result is returned with `truncated: false`

### Requirement: Per-request timeout

The system SHALL bound each MCP request to a configurable wall-clock timeout and
return a well-formed partial result on expiry instead of a transport error.

#### Scenario: request exceeds timeout
- **WHEN** a `select_context` request exceeds the configured timeout
- **THEN** the tool returns the results gathered so far with `truncated: true`
- **AND** does not return a `-32001` timeout error

#### Scenario: fast request unaffected
- **WHEN** a request completes before the timeout
- **THEN** it returns normally with no truncation flag set

### Requirement: Community expansion guard

The system SHALL cap the number of community members returned by
`get_community` and report omissions.

#### Scenario: mega-community query bounded
- **WHEN** `get_community` targets a community of 40,000 members
- **THEN** at most `maxRequestNodes` members are returned with an `omitted` count

### Requirement: Configurable limits

The system SHALL expose `maxRequestNodes` and request timeout via config and MCP
tool parameters.

#### Scenario: caller overrides cap
- **WHEN** a caller passes a smaller `maxRequestNodes` parameter
- **THEN** the request honors the smaller value

### Requirement: Malformed request isolation

The system SHALL answer a malformed, oversized or failing request with a
JSON-RPC error, keep serving the requests that follow, and write nothing but
JSON-RPC messages to its output channel.

#### Scenario: malformed line
- **WHEN** a client sends a line that is not valid JSON or not valid UTF-8
- **THEN** the server replies with a `-32700` error
- **AND** answers the next request

#### Scenario: oversized message
- **WHEN** a client sends a message larger than the message size limit
- **THEN** the server replies with a `-32600` error without holding the whole message in memory
- **AND** answers the next request

#### Scenario: tool failure
- **WHEN** a tool call throws an exception
- **THEN** the server replies with a `-32603` error carrying the request id
- **AND** answers the next request

#### Scenario: notification
- **WHEN** a client sends a message without an `id`
- **THEN** the server sends no response
