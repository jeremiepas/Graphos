## Context

`release.yml` runs on `v*` tags, builds in devenv and publishes one binary with
`softprops/action-gh-release`. `portable-release-binary` replaces the build with a
`ubuntu:22.04` container job and a gate (ELF checks, runs on Debian 12 and Ubuntu 22.04). The
repository has no Dockerfile for Graphos itself (`docker-compose.yml` runs Neo4j, Memgraph and
the observability stack). Workflows pin actions by SHA with least-privilege permissions
(AVI-1521).

## Goals / Non-Goals

**Goals:** `apt install ./graphos_<v>_amd64.deb` and `docker run ghcr.io/…/graphos:<v>` work on
release day, with the same bytes as the raw binary.

**Non-Goals:**

- An apt repository (signed `Release` files, hosting). The `.deb` is a release asset; a repository
  can follow if users ask for `apt upgrade`.
- arm64 images and packages.
- An image with language servers (Node + `typescript-language-server`, SuperBOL). It doubles the
  image size and the update surface; a separate `-lsp` image can be proposed once
  `lsp-unusable-server` lands.

## Decisions

### D1. Package the gated binary, never rebuild

The `package-deb` job downloads the gated `graphos-linux-x86_64` artifact and wraps it with
`dpkg-deb --build --root-owner-group`; the image installs that `.deb`. One build, three shapes,
one hash (checked by the "Same binary" scenario). Rejected: a multi-stage Dockerfile that
compiles Graphos. It is a second build path with its own drift and a 40-minute image build.

### D2. `dpkg-deb`, not `fpm` or `debhelper`

Shipping one prebuilt file needs a `control` file and a directory tree; `dpkg-deb` is in every
Ubuntu runner. Rejected: `debhelper`, which wants a source package; `fpm`, which adds a Ruby
toolchain for no gain.

### D3. `debian:bookworm-slim` base

It matches the glibc floor tested by the gate, is small (~75 MB), and is the distribution the
feedback came from. Rejected: `distroless/cc`. No shell or `apt` for the users who extend the
image with language servers. Rejected: `scratch`. The binary is dynamically linked.

### D4. Publish after every test, in one job

Jobs: `build` → `gate` → `package-deb` → `image` (build, load, smoke test, no push) → `publish`
(push the image by digest, tag `<version>` and maybe `latest`, attest the three artifacts, create
the release with the assets). Only `publish` gets `packages`, `id-token` and `attestations`
write permissions. Rejected: pushing the image before the release. A failed release would leave
an orphan image tag.

### D5. Attestations with `actions/attest-build-provenance`

Built into GitHub, verifiable with `gh attestation verify`, no key management. Rejected: cosign
with keys, which means secrets to rotate for a single-maintainer project.

## Risks / Trade-offs

- [GHCR package visibility defaults to private] → a one-time manual step, made public; task 3.3
  records it.
- [Base image CVEs between releases] → the image is rebuilt only per release; the install doc
  says to prefer the newest tag, and a scheduled rebuild is a possible follow-up.
- [Release job longer] → package and image jobs take minutes against a build of tens of minutes.

## Migration Plan

Lands after `portable-release-binary`. First exercised on an `-rc` tag; `:latest` appears with the
next stable tag.
