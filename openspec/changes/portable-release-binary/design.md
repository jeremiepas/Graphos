## Context

`release.yml` builds with `devenv tasks run ci:release-build` (Nix GHC 9.10.3, Nix glibc 2.42)
and copies `cabal list-bin graphos` to the release. The result links Nix's loader and needs glibc
2.38 symbols plus Nix-provided `libdw`/`libelf` (the Nix GHC RTS is built with DWARF unwinding).
`app/Main.hs` re-executes itself with `+RTS -M` for the memory budget, using `getExecutablePath`
(`/proc/self/exe`). Graphos loads runtime tree-sitter grammars with `dlopen`
(`Infrastructure/Extract/TreeSitter/RuntimeGrammar.hs`).

## Goals / Non-Goals

**Goals:** one Linux asset that runs on current Debian and Ubuntu LTS with no setup; proof in
CI before publishing.

**Non-Goals:** macOS, arm64, Alpine/musl; packaging (deb, Homebrew, Nix flake output already
exists for Nix users).

## Decisions

### D1. Old-glibc container build, not a fully static binary

A musl static binary (Alpine GHC) runs everywhere but cannot `dlopen` a glibc-built grammar, and
runtime grammars are a shipped feature. Rejected: `patchelf --set-interpreter` on the Nix build.
It fixes the loader but not the `GLIBC_2.38` floor or the Nix-only libraries. Rejected: Nix
`pkgsStatic`/cross builds, which are musl again, with a long first build.

`ubuntu:22.04` (glibc 2.35) is the floor: it covers Debian 12 (2.36), Ubuntu 22.04/24.04 and
RHEL 9 (2.34 fails; noted as unsupported). GHC 9.10.3 and cabal come from ghcup at pinned
versions with checksums.

### D2. Static C libraries via a cabal flag

A `release` flag in `graphos.cabal` adds `-optl-static-libgcc -optl-static-libstdc++` and links
`libgmp.a`, `libffi.a` and `libnuma.a` from the container. The ghcup bindist RTS does not need
`libdw`. Rejected: shipping a tarball with `.so` files and a wrapper script. That adds a second
artifact shape and an `LD_LIBRARY_PATH` failure mode.

### D3. Re-exec through the loader

On Linux, when `/proc/self/exe` is a loader, the program path is `argv[0]` of the loader's
command line (`/proc/self/cmdline`, second field), made absolute. Rejected: never re-exec under a
loader. The budget would silently disappear; the WARN is kept only for the case the path is
unknown.

### D4. Encoding at startup

`setLocaleEncoding utf8` plus `hSetEncoding` on the standard handles when `LANG`/`LC_ALL`/
`LC_CTYPE` are unset or `C`/`POSIX`. A user-set UTF-8 or other locale is left alone.

## Risks / Trade-offs

- [Two build paths (devenv for CI, container for release) drift] → the release job runs the same
  test suite (`cabal test`) in the container before the gate.
- [Static `libstdc++` and license] → GCC runtime library exception permits it; noted in the
  release notes' third-party section.
- [glibc floor rises when the container image is bumped] → the gate's `GLIBC_` check fails first.

## Migration Plan

Next tag uses the new job. The Nix build stays for CI and for Nix users. The install docs replace
the container workaround with the supported-distribution list.
