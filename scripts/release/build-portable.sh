#!/usr/bin/env bash
# portable-release-binary (design D1, D2): build the Linux release asset in an
# ubuntu:22.04 container (glibc 2.35) with GHC from ghcup, linking the C
# runtime libraries statically, so the asset runs on any glibc >= 2.35 system
# without Nix.
#
# Runs as root inside `ubuntu:22.04`, from the repository root:
#   scripts/release/build-portable.sh [--skip-tests]
# Locally:
#   docker run --rm -v "$PWD:/src" -w /src ubuntu:22.04 scripts/release/build-portable.sh
#
# Output: dist/release/graphos-linux-x86_64
set -euo pipefail

GHCUP_VERSION=0.2.7.1
GHCUP_SHA256=d083ff040b5113d65189f2ee1e86d71ce6561c12d270cddb225a4d788a79d0cc
GHC_VERSION=9.10.3
CABAL_VERSION=3.16.1.0
# Directory holding only the static archives of the C libraries the binary
# links. The `release` flag of graphos.cabal puts it first on the linker path,
# so `-lgmp`, `-lffi`, `-lnuma` and `-lstdc++` resolve to the `.a` files.
STATIC_DIR=/opt/graphos-static/lib

run_tests=1
case "${1:-}" in
  --skip-tests) run_tests=0 ;;
  "") ;;
  *) echo "usage: $0 [--skip-tests]" >&2; exit 2 ;;
esac

jobs=${GRAPHOS_BUILD_JOBS:-$(nproc)}

echo "=== system packages ==="
export DEBIAN_FRONTEND=noninteractive
# Ubuntu mirrors are sometimes caught mid-sync ("File has unexpected size"):
# retry the index download instead of failing the release.
for i in 1 2 3 4 5; do
  if apt-get update -qq; then break; fi
  if [ "$i" -eq 5 ]; then exit 1; fi
  echo "apt-get update attempt $i failed, retrying in $((i * 20))s"
  sleep $((i * 20))
done
apt-get install -y -qq --no-install-recommends \
  build-essential curl ca-certificates git xz-utils pkg-config \
  libgmp-dev libffi-dev libnuma-dev zlib1g-dev libtinfo-dev \
  binutils file >/dev/null

echo "=== static C libraries in $STATIC_DIR ==="
mkdir -p "$STATIC_DIR"
multiarch=/usr/lib/x86_64-linux-gnu
gcc_dir=$(dirname "$(gcc -print-file-name=libstdc++.a)")
for lib in "$multiarch/libgmp.a" "$multiarch/libffi.a" "$multiarch/libnuma.a" \
           "$multiarch/libz.a" "$gcc_dir/libstdc++.a"; do
  if [ ! -f "$lib" ]; then
    echo "missing static archive: $lib" >&2
    exit 1
  fi
  ln -sf "$lib" "$STATIC_DIR/"
done
ls -l "$STATIC_DIR"

echo "=== ghcup $GHCUP_VERSION ==="
export GHCUP_INSTALL_BASE_PREFIX=${GHCUP_INSTALL_BASE_PREFIX:-$HOME}
ghcup_bin=$GHCUP_INSTALL_BASE_PREFIX/.ghcup/bin
mkdir -p "$ghcup_bin"
if [ ! -x "$ghcup_bin/ghcup" ] || ! "$ghcup_bin/ghcup" --numeric-version | grep -qx "$GHCUP_VERSION"; then
  curl -fsSL --retry 3 -o /tmp/ghcup \
    "https://downloads.haskell.org/~ghcup/$GHCUP_VERSION/x86_64-linux-ghcup-$GHCUP_VERSION"
  echo "$GHCUP_SHA256  /tmp/ghcup" | sha256sum -c -
  install -m 0755 /tmp/ghcup "$ghcup_bin/ghcup"
fi
export PATH=$ghcup_bin:$PATH
# ghcup verifies each tool download against the checksums of its metadata.
ghcup --no-verbose install ghc "$GHC_VERSION" --set
ghcup --no-verbose install cabal "$CABAL_VERSION" --set
ghc --version
cabal --version

echo "=== cabal build -f release ==="
for i in 1 2 3; do
  if cabal update; then break; fi
  echo "cabal update attempt $i failed, retrying in $((i * 10))s"
  sleep $((i * 10))
done
# cabal.project.release imports cabal.project and turns on the `release` flag.
cabal --project-file=cabal.project.release build -j"$jobs" exe:graphos

if [ "$run_tests" -eq 1 ]; then
  echo "=== graphos-test (unprivileged, in a copy of the checkout) ==="
  cabal --project-file=cabal.project.release build -j"$jobs" test:graphos-test
  test_bin=$(cabal --project-file=cabal.project.release list-bin test:graphos-test)
  # Several tests check permission failures (chmod, a swap that must fail),
  # which root bypasses, and others write into the working directory: run the
  # suite as `nobody` in a private copy. The suite reads UTF-8 fixtures through
  # the locale encoding, as in the devenv shell; the asset itself needs no
  # locale (smoke-test.sh checks that).
  testdir=$(mktemp -d /tmp/graphos-test.XXXXXX)
  tar -C . --exclude=./dist-newstyle --exclude=./dist -cf - . | tar -C "$testdir" -xf -
  cp "$test_bin" "$testdir/graphos-test"
  # Some tests create scratch directories under dist-newstyle/ and run the
  # built graphos executable from its dist-newstyle path.
  exe_bin=$(cabal --project-file=cabal.project.release list-bin exe:graphos)
  exe_rel=${exe_bin#"$PWD/"}
  mkdir -p "$testdir/$(dirname "$exe_rel")"
  cp "$exe_bin" "$testdir/$exe_rel"
  chown -R 65534:65534 "$testdir"
  (cd "$testdir" && setpriv --reuid=65534 --regid=65534 --clear-groups \
    env -i PATH=/usr/local/bin:/usr/bin:/bin LANG=C.UTF-8 HOME="$testdir" \
      graphos_datadir="$testdir" ./graphos-test)
  rm -rf "$testdir"
fi

mkdir -p dist/release
bin=$(cabal --project-file=cabal.project.release list-bin exe:graphos)
cp "$bin" dist/release/graphos-linux-x86_64
strip dist/release/graphos-linux-x86_64
file dist/release/graphos-linux-x86_64
echo "built dist/release/graphos-linux-x86_64"
