## 1. Debian package

- [x] 1.1 Add `packaging/deb/control.in` and `packaging/deb/build.sh <binary> <version> <outdir>` (tree, `control`, `dpkg-deb --build --root-owner-group`, `.sha256`). Verify: `dpkg-deb -I` and `-c` on a local build show the fields and paths of the spec.
  - Done: `dpkg-deb -I`/`-c` on a local build of the CI asset show `Package: graphos`, `Version`, `Architecture: amd64`, `Depends: libc6 (>= 2.35)`, `./usr/bin/graphos` (0755 root/root), `./usr/share/doc/graphos/{copyright,README.md}`.
- [x] 1.2 Add a `package-deb` job after the binary gate, using the gated artifact. Verify: run on an `-rc` tag uploads the `.deb` as a workflow artifact.
  - Done in PR mode: the job runs on the pull request with the gated artifact and uploads `graphos-deb` (same job on a tag; the `-rc` run is the owner's, see 3.x).
- [x] 1.3 Install tests in `debian:bookworm-slim` and `ubuntu:22.04` (install, `--help`, `cobol-sample` build), plus the hash comparison with the raw binary. Verify: job green; a package with a wrong `Depends` fails it.
  - Done: `packaging/deb/install-test.sh` passes locally (docker) in both images, network off, installed and extracted `/usr/bin/graphos` = raw binary SHA-256; a package built with `Depends: libc6 (>= 2.99)` fails it in `ubuntu:22.04` (unmet dependency). Green on the PR run.

## 2. Container image

- [x] 2.1 Add `packaging/container/Dockerfile` (bookworm-slim, install the `.deb`, non-root user, `/work`, entrypoint, `LANG=C.UTF-8`, OCI labels with version and source). Verify: `docker build` locally with a test `.deb`.
  - Done: `docker build` and `podman build` with a local `.deb` of the CI asset (image 209 MB).
- [x] 2.2 Add an `image` job that builds and loads the image and runs it on `test-corpus/cobol-sample`, checking exit 0, `out/graph.json` and a non-root owner. Verify: job green on an `-rc` tag.
  - Done: `packaging/container/smoke-test.sh` passes locally under docker (owner UID 10001) and rootless podman (sub-UID 110000), and in the PR run (no push).

## 3. Publish

- [ ] 3.1 Add a `publish` job with `packages: write`, `id-token: write`, `attestations: write`: push the image by digest, tag `<version>`, move `latest` only for stable tags, attest the binary, the package and the image, and create the release with all assets and the image digest in the notes. Verify: `scripts/check-workflow-pinning.sh` passes; `-rc` run leaves `latest` unchanged.
  - Implemented (pinning check passes); the `-rc` run is the owner's: not ticked.
- [ ] 3.2 Make `publish` depend on `gate`, `package-deb` and `image`. Verify: a forced failure in `image` on a test tag creates no release and no image tag.
  - Wired (`release` needs `package-deb` and `image`; `publish` needs `release`); the forced-failure test tag is the owner's: not ticked.
- [ ] 3.3 Make the GHCR package public after the first push and record it in the change README. Verify: anonymous `docker pull` works.
  - Needs a person (GHCR visibility).
- [ ] 3.4 `gh attestation verify` on the three artifacts of the `-rc` release. Verify: all succeed.
  - Needs a real `-rc` release.

## 4. Docs

- [ ] 4.1 Install page: `.deb` and `docker run` instructions, supported distributions, how to verify the attestation. CHANGELOG entry. Verify: docs reviewed.
  - `docs/install.md` written and linked from `docs/README.md`; CHANGELOG entry deferred until #414 merges (proposed text in README.md); review pending.
