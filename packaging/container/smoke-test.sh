#!/usr/bin/env bash
# release-container-and-deb, task 2.2: run the release image on
# test-corpus/cobol-sample mounted at /work and check that it exits 0, that
# out/graph.json exists on the host, and that the image's user is not root.
#
#   packaging/container/smoke-test.sh <image>
#
# CONTAINER_RUNTIME selects docker (default) or podman.
set -euo pipefail

image=${1:?usage: $0 <image>}
rt=${CONTAINER_RUNTIME:-docker}
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)

# A copy of the fixture, writable by the image's non-root user.
work=$(mktemp -d)
# The outputs belong to the image's user: remove them from inside a container.
# shellcheck disable=SC2329 # invoked by the EXIT trap
cleanup() {
  "$rt" run --rm -v "$work/cobol-sample:/work" --user 0 --entrypoint rm "$image" \
    -rf /work/out >/dev/null 2>&1 || true
  rm -rf "$work" 2>/dev/null || true
}
trap cleanup EXIT
cp -r "$root/test-corpus/cobol-sample" "$work/cobol-sample"
chmod -R a+rwX "$work/cobol-sample"

fail=0
check() {
  local what=$1; shift
  if "$@"; then echo "ok   $what"; else echo "FAIL $what"; fail=1; fi
}

user=$("$rt" image inspect --format '{{.Config.User}}' "$image")
uid=${user%%:*}
check "image user is set and not root ($user)" \
  test -n "$uid" -a "$uid" != 0 -a "$uid" != root
check "image working directory is /work" \
  test "$("$rt" image inspect --format '{{.Config.WorkingDir}}' "$image")" = /work
check "image sets LANG=C.UTF-8" \
  bash -c "'$rt' image inspect --format '{{range .Config.Env}}{{println .}}{{end}}' '$image' | grep -qx LANG=C.UTF-8"
check "docker run <image> --help" bash -c "'$rt' run --rm '$image' --help >/dev/null"
# shellcheck disable=SC2329 # invoked through check
build() {
  if ! "$rt" run --rm -v "$work/cobol-sample:/work" "$image" . -o out --no-viz \
      > "$work/build.log" 2>&1; then
    cat "$work/build.log"
    return 1
  fi
}
check "docker run <image> . -o out --no-viz on cobol-sample" build
check "out/graph.json exists on the host" test -s "$work/cobol-sample/out/graph.json"
# graph.json is written 0600 by the image's user: read it from a container.
for prog in Main Util-Run LEGACY; do
  check "graph.json has program $prog" \
    "$rt" run --rm -v "$work/cobol-sample:/work" --entrypoint grep "$image" \
      -q "\"$prog\"" out/graph.json
done
# Under docker the host sees the container's UID. Rootless podman maps it to a
# sub-UID of the calling user, which is not root either.
owner=$(stat -c %u "$work/cobol-sample/out/graph.json" 2>/dev/null || echo 0)
check "out/graph.json is owned by a non-root UID ($owner)" test "$owner" != 0

exit "$fail"
