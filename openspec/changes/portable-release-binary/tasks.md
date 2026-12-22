## 1. Build

- [x] 1.1 Add a `release` flag to `graphos.cabal` with the static C-library link options. Verify: in `ubuntu:22.04` with ghcup GHC 9.10.3, `cabal build -f release` links and `readelf -d` shows only the allowed `NEEDED` libraries. Done: `scripts/release/build-portable.sh` in a local `ubuntu:22.04` container; `check-elf.sh` reports NEEDED `libm`, `libc`, `ld-linux-x86-64.so.2` only, highest `GLIBC_2.34`.
- [ ] 1.2 Add a `build-release` job to `release.yml` that runs in `ubuntu:22.04`, installs ghcup at a pinned version with checksum, builds with `-f release` and runs `cabal test`. Verify: a run on a `-rc` tag. (Job implemented and run on the PR; the `-rc` tag run is pending owner.)

## 2. Runtime fixes

- [x] 2.1 `reexecWithRTS`: detect a loader executable and re-exec through it with the program path from `/proc/self/cmdline`; WARN and stay in-process when unknown. Verify: unit test of the argument builder; manual run through `/lib64/ld-linux-x86-64.so.2`. Done: `ReexecSpec`; `smoke-test.sh` builds cobol-sample through `/lib64/ld-linux-x86-64.so.2` in Debian 12 and Ubuntu 22.04 containers with the `-M` re-exec.
- [x] 2.2 Set UTF-8 encoding at startup under an unset or `C`/`POSIX` locale. Verify: test running a fixture with `é` under `env -i`. Done: `EncodingSpec`; `smoke-test.sh` builds a file with `café_total` and runs `--help` (which prints `→`) under `env -i`.

## 3. Gate and publish

- [ ] 3.1 Add a `gate` job: ELF interpreter, highest `GLIBC_` ≤ 2.35, `NEEDED` allow-list, then `--help` and the `cobol-sample` build in `debian:bookworm-slim` and `ubuntu:22.04` with `env -i`. Make the release job depend on it. Verify: a deliberately broken run (asset built in devenv) fails the gate on an `-rc` tag. (Gate implemented and green on the PR; the Nix devenv binary fails `check-elf.sh` locally on interpreter, `GLIBC_2.38` and 8 NEEDED libraries. The broken run on an `-rc` tag is pending owner.)
- [ ] 3.2 Release notes text "Linux x86_64, glibc 2.35 or newer" and third-party notice for static `libstdc++`/`libgmp`. Verify: notes of the `-rc` release. (Text written in `release.yml`; checking it on the `-rc` release is pending owner.)
- [x] 3.3 Install doc: supported distributions, removal of the container workaround. CHANGELOG entry. Verify: docs reviewed. Done: README, getting-started, release-policy, CHANGELOG. No container workaround was documented in the repository, so none was removed.
- [ ] 3.4 Ask the reporter to run the `-rc` asset on Debian 12. Verify: confirmation recorded in the change README. (Needs the reporter.)
