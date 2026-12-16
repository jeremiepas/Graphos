# portable-release-binary — implementation notes

## Where things are

| Piece | File |
|---|---|
| Container build (ghcup 0.2.7.1 with SHA-256, GHC 9.10.3, cabal 3.16.1.0) | `scripts/release/build-portable.sh` |
| Release project file (`+release`, `with-compiler`) | `cabal.project.release` |
| `release` flag | `graphos.cabal`, `executable graphos` |
| ELF gate | `scripts/release/check-elf.sh` |
| Container runs (`env -i`) | `scripts/release/smoke-test.sh` |
| Workflow (`build-release` → `gate` → `release`) | `.github/workflows/release.yml` |
| Loader re-exec (D3) | `src/Graphos/Infrastructure/System/Reexec.hs`, `app/Main.hs` |
| UTF-8 at startup (D4) | `src/Graphos/Infrastructure/System/Encoding.hs`, `app/Main.hs` |

## Deviations from design.md

- **`zlib` is also linked statically.** The container build resolves the Haskell `zlib`
  package against the system `libz`; `libz.a` joins `libgmp.a`, `libffi.a`, `libnuma.a`
  and `libstdc++.a` in `/opt/graphos-static/lib`. The release notes name it in the
  third-party section.
- **Static archives are picked by directory, not by name.** The `release` flag adds
  `extra-lib-dirs: /opt/graphos-static/lib` (a directory holding only the `.a` files, so
  `-lgmp` etc. resolve to them first) plus `-optl-static-libgcc -optl-static-libstdc++`.
  The path is absolute: the flag is meant for the release container only.
- **The child keeps the existing argument shape.** The spec scenario writes
  `… graphos +RTS -M<bytes> -RTS ./src`; the re-exec keeps today's
  `+RTS -M<bytes> -- ./src`, which `main` already strips. Only the executable changes
  (the loader, then the program path).
- **Loader options are carried over.** `ld.so --library-path X ./graphos` re-execs as
  `ld.so --library-path X /abs/graphos +RTS …`. An option the glibc loader does not
  document (or a missing program) counts as "path unknown": WARN, uncapped, in-process.
- **The gate also runs on pull requests.** Release tags cannot be pushed from a PR, so
  `release.yml` runs `build-release` and `gate` on pull requests touching the release
  build, the cabal files or `app/Main.hs`, and on `workflow_dispatch`; the `release` job
  runs only on a `v*` tag push by the owner. The gated asset is the
  `graphos-linux-x86_64` workflow artifact, which later jobs download.
- **The smoke test also checks D3 and D4 end to end:** a Python file with the identifier
  `café_total` is built under `env -i`, and a cobol-sample build is started through
  `/lib64/ld-linux-x86-64.so.2` and must re-exec with `-M` through the loader.
- **The Nix build left `release.yml`.** CI (`haskell.yml`) still builds and tests in
  devenv; the release asset now comes only from the container.
- **The container test run is unprivileged.** The `build-release` job runs `graphos-test`
  as `nobody` in a copy of the checkout, under `LANG=C.UTF-8`: as root, four existing
  tests that expect permission failures (chmod, a staged swap that must fail, an
  embedding call that must fail on an unreadable file) fail, and the suite reads its
  UTF-8 fixtures through the locale encoding like in the devenv shell. The asset itself
  is checked without any locale by `smoke-test.sh`.
- **Container images come from the public ECR mirror.** The build container and the gate
  images are the Docker official `ubuntu:22.04` and `debian:bookworm-slim`, pinned by digest
  and pulled from `public.ecr.aws/docker/library/` (same digests): anonymous Docker Hub
  pulls from the GitHub runners failed authorization. `smoke-test.sh` given a Docker Hub
  reference retries and falls back to the mirror.
- **A missing home directory no longer aborts a run.** The gate on GitHub runs the asset
  as the runner's uid, which has no passwd entry in the stock images; with `env -i` there
  is no `HOME` either, and `globalConfigPath` (`Graphos.Infrastructure.Config`) threw
  `getHomeDirectory: no such user`. It now returns `Nothing` and the global config layer
  is skipped. (Found by the gate on the PR; not in the original task list.)
