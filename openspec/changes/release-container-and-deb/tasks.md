## 1. Debian package

- [ ] 1.1 Add `packaging/deb/control.in` and `packaging/deb/build.sh <binary> <version> <outdir>` (tree, `control`, `dpkg-deb --build --root-owner-group`, `.sha256`). Verify: `dpkg-deb -I` and `-c` on a local build show the fields and paths of the spec.
- [ ] 1.2 Add a `package-deb` job after the binary gate, using the gated artifact. Verify: run on an `-rc` tag uploads the `.deb` as a workflow artifact.
- [ ] 1.3 Install tests in `debian:bookworm-slim` and `ubuntu:22.04` (install, `--help`, `cobol-sample` build), plus the hash comparison with the raw binary. Verify: job green; a package with a wrong `Depends` fails it.

## 2. Container image

- [ ] 2.1 Add `packaging/container/Dockerfile` (bookworm-slim, install the `.deb`, non-root user, `/work`, entrypoint, `LANG=C.UTF-8`, OCI labels with version and source). Verify: `docker build` locally with a test `.deb`.
- [ ] 2.2 Add an `image` job that builds and loads the image and runs it on `test-corpus/cobol-sample`, checking exit 0, `out/graph.json` and a non-root owner. Verify: job green on an `-rc` tag.

## 3. Publish

- [ ] 3.1 Add a `publish` job with `packages: write`, `id-token: write`, `attestations: write`: push the image by digest, tag `<version>`, move `latest` only for stable tags, attest the binary, the package and the image, and create the release with all assets and the image digest in the notes. Verify: `scripts/check-workflow-pinning.sh` passes; `-rc` run leaves `latest` unchanged.
- [ ] 3.2 Make `publish` depend on `gate`, `package-deb` and `image`. Verify: a forced failure in `image` on a test tag creates no release and no image tag.
- [ ] 3.3 Make the GHCR package public after the first push and record it in the change README. Verify: anonymous `docker pull` works.
- [ ] 3.4 `gh attestation verify` on the three artifacts of the `-rc` release. Verify: all succeed.

## 4. Docs

- [ ] 4.1 Install page: `.deb` and `docker run` instructions, supported distributions, how to verify the attestation. CHANGELOG entry. Verify: docs reviewed.
