## ADDED Requirements

### Requirement: The Linux release asset runs on glibc 2.35 or newer without Nix

The `graphos-linux-x86_64` asset of every release SHALL request the program interpreter
`/lib64/ld-linux-x86-64.so.2`, SHALL require no `GLIBC_` symbol version above `2.35`, and SHALL
list among its `NEEDED` libraries only `libc.so.6`, `libm.so.6`, `libpthread.so.0`, `libdl.so.2`,
`librt.so.1` and `ld-linux-x86-64.so.2`. It SHALL remain dynamically linked against glibc so that
runtime grammars can be loaded with `dlopen`.

#### Scenario: ELF checks
- **WHEN** the release workflow has built the asset
- **THEN** `readelf -l` SHALL show the interpreter `/lib64/ld-linux-x86-64.so.2`, `objdump -T` SHALL show no `GLIBC_` version above 2.35, and `readelf -d` SHALL list only the allowed `NEEDED` libraries

#### Scenario: Runs on Debian 12 without extra packages
- **GIVEN** a `debian:bookworm-slim` container with no package installed and no `LANG` set
- **WHEN** the asset runs `graphos --help` and then `graphos test-corpus/cobol-sample -o /tmp/out --no-viz`
- **THEN** both SHALL exit 0, and `/tmp/out/graph.json` SHALL contain the fixture's programs

#### Scenario: Runs on Ubuntu 22.04
- **GIVEN** an `ubuntu:22.04` container with no package installed
- **WHEN** the asset runs the same two commands
- **THEN** both SHALL exit 0

### Requirement: A release is published only after the asset checks pass

The release workflow SHALL run the ELF checks and the container runs of the previous requirement
before creating the GitHub release, and SHALL NOT publish the asset when any of them fails. The
release notes SHALL describe the asset as "Linux x86_64, glibc 2.35 or newer".

#### Scenario: A failing check blocks the release
- **WHEN** the built asset requires `GLIBC_2.38`
- **THEN** the workflow SHALL fail before the release step and no release SHALL be created for the tag

### Requirement: Text encoding does not depend on the locale

At startup the binary SHALL use UTF-8 for its file and standard handles when the locale is
unset, `C` or `POSIX`.

#### Scenario: Non-ASCII source under the C locale
- **GIVEN** `LANG` and `LC_ALL` unset and a source file containing `é` in an identifier
- **WHEN** the asset builds the directory
- **THEN** the build SHALL exit 0 and the identifier SHALL appear unchanged in `graph.json`
