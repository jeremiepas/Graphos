# release-container-and-deb

## Why

A release publishes one file, `graphos-linux-x86_64`. Field feedback (2026-12-16) shows the cost
of that. To try Graphos on a Debian host, the reporter built a `debian:trixie-slim` container by
hand: five libraries, a symlink at the Nix loader path, and `LANG=C.UTF-8`.
`portable-release-binary` makes the binary itself run on glibc 2.35+. Users still have to fetch,
`chmod` and place it by hand, and teams that run tools in CI or in containers have no image to
pull. A Debian package and a container image, built from the same checked binary, make
installation one command on the two paths people actually use.

## What Changes

- Every release tag also publishes `graphos_<version>_amd64.deb`, with its `.sha256`, as a GitHub
  release asset. It installs `/usr/bin/graphos`, the license and the README, depends on
  `libc6 (>= 2.35)`, and holds the binary checked by `portable-release-binary`'s gate,
  byte-identical.
- Every release tag publishes a container image `ghcr.io/jeremiepas/graphos:<version>`. It is
  based on `debian:bookworm-slim`, installs that `.deb`, runs as a non-root user with `/work` as
  working directory, uses `graphos` as entrypoint and sets `LANG=C.UTF-8`. Stable tags also move
  `:latest`; `-rc.` tags never do.
- Both are smoke-tested before publication: `apt install ./graphos_<v>_amd64.deb` in
  `debian:bookworm-slim` and `ubuntu:22.04`, and `docker run` of the image on
  `test-corpus/cobol-sample` mounted at `/work`.
- The `.deb`, the raw binary and the image carry GitHub build-provenance attestations; the image
  is referenced by digest in the release notes.
- Release notes and the install doc give the `apt install` and `docker run` commands.

## Capabilities

### New Capabilities

- `release-packages`: the Debian package and the container image published with each release.

### Modified Capabilities

None. This change builds on `release-binary`, introduced by `portable-release-binary`, which must
be applied first.

## Impact

- `.github/workflows/release.yml`: `package-deb`, `image` and `publish` jobs after the binary
  gate. Permissions grow by `packages: write`, `id-token: write` and `attestations: write`, scoped
  to those jobs. New actions are pinned by SHA (`scripts/check-workflow-pinning.sh`).
- New files: `packaging/deb/` (control template, build script) and `packaging/container/Dockerfile`.
- GHCR package `graphos` under the repository owner, public.
- Docs: install page, CHANGELOG.
