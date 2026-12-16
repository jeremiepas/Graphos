# release-container-and-deb — implementation notes

Stacked on `portable-release-binary` (#414): the jobs below consume its gated
`graphos-linux-x86_64` workflow artifact.

## Where things are

| Piece | File |
|---|---|
| Control template | `packaging/deb/control.in` |
| Package build (`dpkg-deb --root-owner-group`, `.sha256`) | `packaging/deb/build.sh <binary> <version> <outdir>` |
| Install tests (Debian 12, Ubuntu 22.04, no network, SHA-256 vs raw binary) | `packaging/deb/install-test.sh <deb> <raw-binary> [image ...]` |
| Image | `packaging/container/Dockerfile` |
| Image run test (cobol-sample at `/work`, exit 0, `out/graph.json`, non-root owner) | `packaging/container/smoke-test.sh <image>` |
| Jobs `package-deb` → `image` → (`release`) → `publish` | `.github/workflows/release.yml` |
| Install page | `docs/install.md` |

## Workflow shape

`build-release` → `gate` → `package-deb` → `image` → `release` → `publish`.

- `package-deb` and `image` run on pull requests (the `pull_request` paths now include
  `packaging/**`) and on `workflow_dispatch`, like `build-release` and `gate`; they publish
  nothing. Outside a tag the package version is the cabal version.
- `release` (#414's job, unchanged except `needs: [gate, package-deb, image]`) creates the
  GitHub release only after the package and image tests passed.
- `publish` is tag-guarded with the owner check, and is the only job with `packages: write`,
  `id-token: write` and `attestations: write` (plus `contents: write` to attach assets).

## Deviations from design.md

- **Two publishing jobs instead of one (D4).** #414 owns the `release` job that creates the
  release with the raw binary; this change keeps it and adds `publish` after it, which pushes
  the image, attests the three artifacts, attaches the `.deb` and its `.sha256`, and appends
  the image digest and the install commands to the release notes (`append_body`). Every smoke
  test still runs before anything is published. A failure inside `publish` (e.g. a GHCR outage)
  leaves a release with the raw binary only; rerun the `publish` job. Merging the two jobs
  into one is a follow-up once #414 has landed.
- **The tested image is pushed, not rebuilt.** `image` saves the image it tested
  (`docker save`) as the `graphos-image` artifact; `publish` loads, tags and pushes it with the
  docker CLI. No buildx action is needed; the only new actions are
  `actions/attest-build-provenance` v4.2.2 and `docker/login-action` v4.8.0, pinned by SHA.
- **Base image from the public ECR mirror.** As in #414, `debian:bookworm-slim` and
  `ubuntu:22.04` are the Docker official images pinned by digest and pulled from
  `public.ecr.aws/docker/library/` (the Dockerfile's `BASE_IMAGE` build argument).
- **The license is installed as `/usr/share/doc/graphos/copyright`**, the Debian name for it;
  the README is `/usr/share/doc/graphos/README.md`.
- **Release candidates sort before their stable version.** `-rc.N` becomes `~rc.N` in the
  package's `Version` field (`v0.3.6-rc.1` → `0.3.6~rc.1`); the file name keeps the tag's
  spelling, `graphos_0.3.6-rc.1_amd64.deb`, as the spec names it.
- **The README is checked inside the package.** `debian:bookworm-slim` and `ubuntu:22.04`
  drop `/usr/share/doc/*` except copyright files at install (dpkg `path-exclude`), so the
  install test checks the README in the `dpkg-deb -x` tree and the installed `copyright`.
- **Install tests run with `--network none`**, which is how "without fetching other packages"
  is checked. `apt-get install --no-download ./x.deb` is not usable (apt rejects the relative
  path with it).
- **Outputs written by the image are 0600, owned by UID 10001.** The spec scenario (no
  `--user`) holds; the install page and the release notes recommend
  `--user "$(id -u):$(id -g)"` so the outputs belong to the caller on the host.
- **No CHANGELOG entry yet.** `CHANGELOG.md` is edited by #414, which is still open; to avoid
  a conflict on the stacked branch the entry is left for after #414 merges. Proposed text,
  under `## Unreleased` / `### Added`:
  > **Debian package and container image (release-container-and-deb).** Each release also
  > publishes `graphos_<version>_amd64.deb` (Debian 12+, Ubuntu 22.04+) and
  > `ghcr.io/jeremiepas/graphos:<version>` (`latest` for stable releases), both holding the
  > gated binary byte for byte and smoke-tested before publication, with GitHub
  > build-provenance attestations. See `docs/install.md`.

## Owner-only steps (not done)

- 3.3: after the first push, make the `graphos` GHCR package public (package settings →
  visibility) and record it here; check with an anonymous `docker pull`.
- 3.1 / 3.2 / 3.4: exercise a real `-rc` tag (and a test tag with a forced `image` failure),
  then `gh attestation verify` the three artifacts.
