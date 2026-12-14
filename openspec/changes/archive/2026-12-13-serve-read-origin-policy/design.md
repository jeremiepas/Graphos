## Context

See proposal.md (Why). After #380, `apiAppRef` in the Infrastructure layer
(`Graphos.Infrastructure.Server.QueryAPI`) computes an origin check per request
and rewrites the origin headers of write responses only; reads keep the
`Access-Control-Allow-Origin: *` that three response helpers hard-code
(`QueryAPI`, `SliceAPI`, `ResearchAPI`), and the static file handler in
`Graphos.Infrastructure.Server.Static` sends `*` on every file, `graph.json`
included. No layer inspects the `Host` header. Domain and UseCase are untouched:
origin policy is transport-level and stays in Infrastructure.

## Goals / Non-Goals

**Goals:**
- One origin policy for reads, writes, preflights and static files.
- A `Host` guard that runs before any handler on every server that serves the graph.
- Zero configuration for the loopback dev stack (graphos-studio on `127.0.0.1:8090`,
  API on `127.0.0.1:8080`).

**Non-Goals:**
- Authentication of reads (no token on GET); the origin policy only controls what a
  browser lets a page read.
- The MCP stdio server and the observability metrics endpoint (not graph readers
  over HTTP from a browser).
- Changing the write policy of #380.

## Decisions

### D1 — A dedicated Infrastructure module owns the policy

| Option | Verdict |
|---|---|
| New `Graphos.Infrastructure.Server.OriginPolicy` holding the origin check, the header rewrite and the Host guard; `QueryAPI` and `Static` import it | **Chosen**: `Static` cannot import from `QueryAPI` the other way round without a cycle-prone dependency, and both need the same check |
| Keep everything in `QueryAPI` and export it | Rejected: `QueryAPI` is a route module; the static server would depend on query routing for a header policy |

### D2 — Headers are rewritten centrally, not per handler

The response helpers stop emitting `Access-Control-Allow-Origin`. `apiAppRef` and
`staticApp` wrap their `respond` callback with one rewrite: remove any
`Access-Control-Allow-Origin`/`Vary`, then add the policy's headers.

| Option | Verdict |
|---|---|
| Central rewrite on the respond callback | **Chosen**: a new route cannot forget the policy; handlers in `SliceAPI`/`ResearchAPI` need no origin parameter |
| Thread the origin into every handler | Rejected: touches every handler signature for a header concern |
| Refuse reads from refused origins with 403 | Rejected: a same-origin POST (`/api/groups/resolve`) from a LAN-bound Studio carries its own `Origin`; omitting the allow header is enough for the browser and keeps same-origin pages working |

### D3 — Read policy table

| `Origin` | `GRAPHOS_SERVE_ALLOWED_ORIGINS` | Read response headers | Preflight / write |
|---|---|---|---|
| absent | any | `Vary: Origin` | as #380 |
| loopback or listed | any | echo origin + `Vary: Origin` | as #380 (allowed) |
| other | without `*` | `Vary: Origin` | 403 (as #380) |
| other | with `*` | `Access-Control-Allow-Origin: *` | 403 (as #380) |

The `*` entry is read from the same variable so there is one knob; it never matches
an origin in the allowed-origin test, so writes cannot be widened by it.

### D4 — Host guard as a WAI middleware on the server entry points

Applied in `startServeServer`, `startStaticServer` and `startQueryServer`, around
the whole application, so a refused Host never reaches static or API handlers.
Accepted hosts: `localhost`, any IPv4 or bracketed IPv6 literal, the bind host,
the hosts of listed origins. Skipped when `*` is listed. Requests without `Host`
pass.

| Option | Verdict |
|---|---|
| Accept any IP literal | **Chosen**: DNS rebinding needs a hostname the attacker controls; an IP literal `Host` means the browser's origin is that IP, so the page is same-origin. It keeps `--host 0.0.0.0` usable over the LAN by IP without configuration |
| Accept only loopback IPs and the bind address | Rejected: `--host 0.0.0.0` would then refuse every LAN client |
| A separate `GRAPHOS_SERVE_ALLOWED_HOSTS` variable | Rejected for now: listing the origin `http://name:port` in `GRAPHOS_SERVE_ALLOWED_ORIGINS` already admits its host, one knob instead of two |
| Status 421 Misdirected Request | Rejected: 403 with a plain-text reason naming the remedy is clearer for an operator reading curl output |

The allow-list is read from the environment per request, like #380's origin check,
so tests can set it with `withEnv` and the cost is one `getenv`.

## Risks / Trade-offs

- [`graph.html` opened from `file://` (Origin `null`) can no longer call the API] →
  documented in the CHANGELOG upgrade note: open it through `graphos serve`, or
  opt in with `*`. `null` is deliberately not allowable by default because
  sandboxed iframes on any site send it.
- [A deployment behind a reverse proxy with its own hostname gets 403] → list the
  public origin in `GRAPHOS_SERVE_ALLOWED_ORIGINS`; the error body says so.
- [`*` re-opens the leak] → named unsafe in the CLI reference and CHANGELOG; it is
  opt-in only.

## Migration Plan

Ship in the next release with an Unreleased CHANGELOG upgrade note. Loopback users
need nothing. Others list their origins, or set `GRAPHOS_SERVE_ALLOWED_ORIGINS=*`
to restore the old behaviour. Rollback is reverting the change.

## Verification

- `devenv shell -- bash -c 'cabal build all'`
- `devenv shell -- bash -c 'cabal test graphos-test'`, including the new WAI request
  specs for allowed/refused/absent origins on reads, static files, the `*` opt-in,
  and accepted/refused `Host` headers.
- `openspec validate serve-read-origin-policy --strict`
