## 1. Origin policy module

- [x] 1.1 Create `Graphos.Infrastructure.Server.OriginPolicy` (origin check moved from `QueryAPI`, `*` opt-in detection, header rewrite, `Host` guard middleware), register it in `graphos.cabal`; check: `cabal build all` succeeds with `-Werror`
- [x] 1.2 Unit specs for the Host predicate and guard (loopback names, IPv4/IPv6 literals, bind host, listed-origin hosts, refused rebinding host, absent Host, `*` skip); check: new `OriginPolicySpec` passes

## 2. Apply the policy to reads

- [x] 2.1 `apiAppRef` rewrites the origin headers of every response (reads and writes); the `QueryAPI`, `SliceAPI` and `ResearchAPI` helpers stop emitting `*`; check: specs for allowed / refused / absent / listed origin on `/api/query`, `/api/symbols`, `/api/slice/overview`, `/api/groups` pass
- [x] 2.2 `*` in `GRAPHOS_SERVE_ALLOWED_ORIGINS` gives `*` on reads only; check: spec asserts `*` on a read and 403 on the preflight and on a `graphos-dev` mutate from a refused origin
- [x] 2.3 `staticApp` follows the same policy; check: `OriginPolicySpec` ("static files (graph.json)") asserts `graph.json` without allow-origin for a refused origin and echoed for a loopback one
- [x] 2.4 Wire the Host guard into `startServeServer` (with the `--host` bind host, through the exported `serveAppGuarded`), `startStaticServer`, `startQueryServer` and the metrics server; check: `OriginPolicySpec` sends `Host: attacker.example` through `serveAppGuarded` and gets 403

## 3. Docs and verification

- [x] 3.1 Update `docs/reference/cli.md` (serve: read policy, `*` opt-in marked unsafe, Host check) and `CHANGELOG.md` Unreleased with an upgrade note; check: both mention `GRAPHOS_SERVE_ALLOWED_ORIGINS=*` and the Host check
- [x] 3.2 Confirm graphos-studio's dev stack origin (`http://127.0.0.1:8090`) and API host (`127.0.0.1:8080`) are allowed by default; check: covered by a spec request with that Origin and Host
- [x] 3.3 Full suite: `devenv shell -- bash -c 'cabal test graphos-test'` passes; `openspec validate serve-read-origin-policy --strict` passes
