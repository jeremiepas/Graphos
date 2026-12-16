# Install Graphos

Four ways to get the `graphos` command. The prebuilt ones (binary, Debian
package, container image) hold the same executable, byte for byte, built once
per release and checked before anything is published.

| Way | Platforms |
|---|---|
| Debian package `graphos_<version>_amd64.deb` | Debian 12+, Ubuntu 22.04+ (x86_64) |
| Container image `ghcr.io/jeremiepas/graphos:<version>` | any x86_64 host with Docker or Podman |
| Raw binary `graphos-linux-x86_64` | Linux x86_64 with glibc 2.35+ |
| From source (`cabal install graphos`) | anywhere GHC 9.10 runs |

RHEL 9 and its rebuilds (glibc 2.34), older distributions, Alpine (musl), arm64
and macOS have no prebuilt artifact: build from source there.

## Debian and Ubuntu: the `.deb`

Download `graphos_<version>_amd64.deb` and its `.sha256` from the
[GitHub releases](https://github.com/jeremiepas/Graphos/releases), then:

```bash
sha256sum -c graphos_0.3.6_amd64.deb.sha256
sudo apt install ./graphos_0.3.6_amd64.deb
graphos --help
```

The package installs `/usr/bin/graphos`, the license and the README under
`/usr/share/doc/graphos/`, and depends only on `libc6 (>= 2.35)`, which every
supported system already has: the install fetches nothing else. Remove it with
`sudo apt remove graphos`. There is no apt repository: upgrade by installing
the next release's `.deb`.

Release candidates (`v0.3.6-rc.1`) are packaged as version `0.3.6~rc.1`, so the
stable `0.3.6` upgrades them.

## Containers: `ghcr.io/jeremiepas/graphos`

```bash
docker run --rm --user "$(id -u):$(id -g)" -v "$PWD:/work" \
  ghcr.io/jeremiepas/graphos:0.3.6 . -o graphos-out --no-viz
```

The image is `debian:bookworm-slim` with the release's `.deb` installed. It runs
as a non-root user (UID 10001), works in `/work`, has `graphos` as entrypoint
and sets `LANG=C.UTF-8`. Mount the project at `/work` and pass `graphos`
arguments after the image name.

- `--user "$(id -u):$(id -g)"` makes the outputs yours on the host. Without it
  they belong to UID 10001 and are readable by that UID only; rootless Podman
  maps that UID to one of your sub-UIDs (use `--userns=keep-id` there instead).
- Tags: `<version>` for every release, `latest` for the newest stable release
  only (release candidates never move it). For a reproducible run, use the
  digest given in the release notes: `ghcr.io/jeremiepas/graphos@sha256:…`.
- The image is rebuilt only at each release: prefer the newest tag to pick up
  base-image security fixes.
- It holds no language server. Extraction is tree-sitter-first, so most
  languages need none; to add one, build `FROM ghcr.io/jeremiepas/graphos:<version>`
  and install it with `apt` (switch to `USER root` for the install, then back
  to `USER 10001:10001`).

## The raw binary

```bash
sha256sum -c graphos-linux-x86_64.sha256
chmod +x graphos-linux-x86_64
sudo install graphos-linux-x86_64 /usr/local/bin/graphos
```

It needs no other package, no Nix and no locale setting.

## Verify the provenance

The binary, the `.deb` and the image carry GitHub build-provenance attestations
made by the release workflow. With the [GitHub CLI](https://cli.github.com/):

```bash
gh attestation verify graphos_0.3.6_amd64.deb --repo jeremiepas/Graphos
gh attestation verify graphos-linux-x86_64 --repo jeremiepas/Graphos
gh attestation verify oci://ghcr.io/jeremiepas/graphos:0.3.6 --repo jeremiepas/Graphos
```

Each must print that the attestation was verified.

## From source

```bash
cabal install graphos
```

Requires GHC 9.10 and Cabal; see the [getting-started tutorial](tutorials/getting-started.md).
