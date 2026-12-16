# portable-release-binary

## Why

Field feedback (2026-12-16): the v0.3.5 release asset `graphos-linux-x86_64` does not start on
Debian 12. The release notes call it a "Static Linux binary"; it is the Nix-built dynamic
executable copied out of `dist-newstyle`. Checked on a local build of the same derivation:

| Property | Value |
|---|---|
| Interpreter | `/nix/store/…-glibc-2.42-84/lib/ld-linux-x86-64.so.2` |
| Highest glibc symbol | `GLIBC_2.38` (Debian 12 has 2.36, Ubuntu 22.04 has 2.35) |
| Needed libraries | `libgmp`, `libffi`, `libelf`, `libdw`, `libnuma`, `libstdc++`, plus glibc |

Starting it through the system loader (`/lib64/ld-linux-x86-64.so.2 ./graphos`) gets past the
interpreter, but the memory-budget re-exec then runs `getExecutablePath`, which is the loader,
with `+RTS -M… -- <args>`, and fails. The reporter needed a `debian:trixie-slim` container, five
extra libraries, a symlink at the Nix loader path and `LANG=C.UTF-8` to run it.

## What Changes

- The release workflow builds the asset in a `ubuntu:22.04` container with GHC 9.10 from ghcup,
  not in the devenv shell. That gives the standard interpreter `/lib64/ld-linux-x86-64.so.2` and
  a glibc floor of 2.35.
- `libgmp`, `libffi`, `libnuma` and `libstdc++` are linked statically; the RTS is built without
  `libdw`/`libelf`. The asset needs only glibc, `libm`, `libpthread`, `libdl` and `librt`.
- A release gate checks the interpreter, the highest `GLIBC_` version (≤ 2.35) and the `NEEDED`
  list. It then runs `graphos --help` and a build of `test-corpus/cobol-sample` in
  `debian:bookworm-slim` and `ubuntu:22.04` containers with no extra package and no locale set.
- The binary sets its own text encoding to UTF-8 when the locale is `C`/`POSIX` or unset, so
  `LANG=C.UTF-8` is no longer needed.
- The memory-budget re-exec detects that it was started through a dynamic loader and re-executes
  through that loader with the program path. If the path cannot be found, it runs in-process,
  uncapped, with a WARN.
- Release notes say "Linux x86_64, glibc ≥ 2.35", not "Static".

## Capabilities

### New Capabilities

- `release-binary`: what the published Linux asset runs on and how a release proves it.

### Modified Capabilities

- `memory-budget-guard`: the RTS re-exec works when the binary is started through a dynamic
  loader.

## Impact

- `.github/workflows/release.yml`: new build job in a container, gate job, notes text.
- `graphos.cabal`: a `release` flag that adds the static-link options (`-optl-static-libgcc`,
  `-optl-static-libstdc++`, `extra-lib-dirs` for the `.a` files). Dev builds are unchanged.
- `app/Main.hs`: `reexecWithRTS` loader detection; encoding set at startup.
- Runtime tree-sitter grammars (`dlopen`) keep working: the binary stays dynamically linked
  against glibc.
- Docs: install page lists the supported distributions.
