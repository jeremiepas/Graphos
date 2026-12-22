#!/usr/bin/env bash
# release-container-and-deb, task 1.3: install the Debian package in stock
# containers, with the network off (so apt cannot fetch anything else), and
# check:
#   1. `apt-get install ./graphos_<v>_amd64.deb` succeeds;
#   2. `graphos --help` exits 0;
#   3. a build of test-corpus/cobol-sample exits 0 and writes graph.json;
#   4. /usr/bin/graphos, installed and as extracted by `dpkg-deb -x`, has the
#      SHA-256 of the raw binary.
#
#   packaging/deb/install-test.sh <deb> <raw-binary> [image ...]
#
# CONTAINER_RUNTIME selects docker (default) or podman.
set -euo pipefail

deb=$(realpath "${1:?usage: $0 <deb> <raw-binary> [image ...]}")
raw=$(realpath "${2:?usage: $0 <deb> <raw-binary> [image ...]}")
shift 2
images=("$@")
if [ "${#images[@]}" -eq 0 ]; then
  images=(debian:bookworm-slim ubuntu:22.04)
fi
rt=${CONTAINER_RUNTIME:-docker}
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
expected=$(sha256sum "$raw" | cut -d' ' -f1)
name=$(basename "$deb")

# Pull with retries; a Docker Hub official image that cannot be pulled is
# taken from its public ECR mirror (same digest). Prints the reference to run.
pull_image() {
  local image=$1 ref attempt
  local refs=("$image")
  case "$image" in
    public.ecr.aws/*) ;;
    *) refs+=("public.ecr.aws/docker/library/${image#docker.io/library/}") ;;
  esac
  for ref in "${refs[@]}"; do
    for attempt in 1 2 3; do
      if "$rt" pull -q "$ref" >/dev/null; then
        printf '%s\n' "$ref"
        return 0
      fi
      echo "pull of $ref failed (attempt $attempt)" >&2
      sleep $((attempt * 5))
    done
  done
  return 1
}

# Runs inside the container, as root, with no network.
# shellcheck disable=SC2016 # expanded by the container's shell
inner='
set -eu
fail=0
check() { what=$1; shift; if "$@"; then echo "ok   $what"; else echo "FAIL $what"; fail=1; fi; }
export DEBIAN_FRONTEND=noninteractive
if ! (cd /pkg && apt-get install -y "./$DEB") > /tmp/apt.log 2>&1; then
  echo "FAIL apt-get install ./$DEB"; cat /tmp/apt.log; exit 1
fi
echo "ok   apt-get install ./$DEB (no network, nothing fetched)"
check "graphos on PATH is /usr/bin/graphos" test "$(command -v graphos)" = /usr/bin/graphos
check "graphos --help" sh -c "graphos --help > /dev/null"
check "build cobol-sample" sh -c "graphos /fixture/cobol-sample -o /tmp/out --no-viz > /tmp/build.log 2>&1 || { cat /tmp/build.log; exit 1; }"
check "cobol-sample graph.json written" test -s /tmp/out/graph.json
check "installed /usr/bin/graphos has the raw binary SHA-256" \
  sh -c "echo \"$SHA  /usr/bin/graphos\" | sha256sum -c --quiet"
mkdir /tmp/x && dpkg-deb -x "/pkg/$DEB" /tmp/x
check "dpkg-deb -x usr/bin/graphos has the raw binary SHA-256" \
  sh -c "echo \"$SHA  /tmp/x/usr/bin/graphos\" | sha256sum -c --quiet"
# The slim images drop /usr/share/doc/* except copyright files at install
# (dpkg path-exclude), so the README is checked in the package itself.
check "package holds the license and README under usr/share/doc/graphos" \
  test -s /tmp/x/usr/share/doc/graphos/copyright -a -s /tmp/x/usr/share/doc/graphos/README.md
check "license installed at /usr/share/doc/graphos/copyright" \
  test -s /usr/share/doc/graphos/copyright
exit $fail
'

fail=0
for image in "${images[@]}"; do
  echo "=== $image ==="
  if ! ref=$(pull_image "$image"); then
    echo "FAIL $image: cannot pull the image"
    fail=1
    continue
  fi
  if ! "$rt" run --rm --network none \
      -e DEB="$name" -e SHA="$expected" \
      -v "$deb:/pkg/$name:ro" \
      -v "$root/test-corpus/cobol-sample:/fixture/cobol-sample:ro" \
      "$ref" sh -c "$inner"; then
    echo "FAIL $image"
    fail=1
  fi
done

exit "$fail"
