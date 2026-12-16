## ADDED Requirements

### Requirement: Each release publishes a Debian package

For every `v*` tag, the release workflow SHALL attach `graphos_<version>_amd64.deb` and
`graphos_<version>_amd64.deb.sha256` to the GitHub release, where `<version>` is the tag without
its leading `v`. The package SHALL be named `graphos`, have architecture `amd64`, declare
`Depends: libc6 (>= 2.35)`, install the executable at `/usr/bin/graphos`, and install the license
and README under `/usr/share/doc/graphos/`. The installed executable SHALL be byte-identical to
the `graphos-linux-x86_64` asset of the same release.

#### Scenario: Installs and runs on Debian 12
- **GIVEN** a `debian:bookworm-slim` container with no package added
- **WHEN** `apt-get install -y ./graphos_<version>_amd64.deb` runs, then `graphos --help` and `graphos /fixture/cobol-sample -o /tmp/out --no-viz`
- **THEN** the install SHALL succeed without fetching other packages, and both commands SHALL exit 0

#### Scenario: Installs on Ubuntu 22.04
- **GIVEN** an `ubuntu:22.04` container
- **WHEN** the package is installed with `apt-get install -y ./graphos_<version>_amd64.deb`
- **THEN** `graphos --help` SHALL exit 0

#### Scenario: Same binary as the raw asset
- **WHEN** the package of a release is extracted with `dpkg-deb -x`
- **THEN** the SHA-256 of `usr/bin/graphos` SHALL equal the SHA-256 recorded in `graphos-linux-x86_64.sha256` of that release

### Requirement: Each release publishes a container image

For every `v*` tag, the release workflow SHALL push `ghcr.io/<owner>/graphos:<version>` built from
`debian:bookworm-slim` with the release's Debian package installed. The image SHALL run as a
non-root user, use `/work` as working directory, have `graphos` as entrypoint and set
`LANG=C.UTF-8`. A tag without `-rc.` SHALL also move `:latest` to that image; a tag with `-rc.`
SHALL NOT. The release notes SHALL give the image reference by digest.

#### Scenario: Image builds a mounted project
- **GIVEN** `test-corpus/cobol-sample` mounted at `/work`
- **WHEN** `docker run --rm -v "$PWD/test-corpus/cobol-sample:/work" ghcr.io/<owner>/graphos:<version> . -o out --no-viz` runs
- **THEN** it SHALL exit 0 and `out/graph.json` SHALL exist on the host, owned by a non-root UID

#### Scenario: Release candidate keeps latest
- **WHEN** tag `v0.3.6-rc.1` is released
- **THEN** `ghcr.io/<owner>/graphos:0.3.6-rc.1` SHALL exist and `:latest` SHALL still point to the previous stable image

### Requirement: Packages are published only after their smoke tests

The workflow SHALL run the Debian install tests and the image run test before attaching the
package, pushing any image tag, or creating the release. When one of them fails, no asset and no
image tag of that version SHALL be published. The raw binary, the package and the image SHALL
each carry a GitHub build-provenance attestation.

#### Scenario: Broken package blocks everything
- **WHEN** the package's install test fails in `ubuntu:22.04`
- **THEN** the workflow SHALL fail, no release SHALL be created for the tag, and no image tag SHALL be pushed

#### Scenario: Provenance can be verified
- **WHEN** `gh attestation verify graphos_<version>_amd64.deb --repo <owner>/Graphos` runs on a published package
- **THEN** the verification SHALL succeed
