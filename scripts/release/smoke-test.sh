#!/usr/bin/env bash
# portable-release-binary gate, run part: start the Linux asset in stock
# debian:bookworm-slim and ubuntu:22.04 containers, with no extra package and
# an empty environment (`env -i`: no LANG, no PATH, no HOME), and check:
#   1. `graphos --help` exits 0;
#   2. a build of test-corpus/cobol-sample exits 0 and graph.json holds the
#      fixture's programs;
#   3. a source file with a non-ASCII identifier comes out unchanged (D4);
#   4. started through the system loader, the memory-budget re-exec goes
#      through the loader and the build exits 0 (D3).
#
#   scripts/release/smoke-test.sh dist/release/graphos-linux-x86_64 [image ...]
#
# CONTAINER_RUNTIME selects docker (default) or podman.
set -euo pipefail

asset=$(realpath "${1:?usage: $0 <binary> [image ...]}")
shift
images=("$@")
if [ "${#images[@]}" -eq 0 ]; then
  images=(debian:bookworm-slim ubuntu:22.04)
fi
rt=${CONTAINER_RUNTIME:-docker}
userns=()
# Rootless podman maps --user to a sub-uid; keep-id makes the outputs readable.
[ "$rt" = podman ] && userns=(--userns=keep-id)
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)

work=$(mktemp -d)
mkdir -p "$work/utf8" "$work/out"
chmod 0777 "$work/out"
printf 'def caf\xc3\xa9_total(x):\n    return x\n\n\ndef main():\n    return caf\xc3\xa9_total(1)\n' \
  > "$work/utf8/accents.py"

fail=0
check() {
  local what=$1; shift
  if "$@"; then echo "ok   $what"; else echo "FAIL $what"; fail=1; fi
}

# Pull an image with retries. A Docker Hub official image that cannot be
# pulled is taken from its public ECR mirror instead: pinned by digest, it is
# the same image. Prints the reference to run.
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

# shellcheck disable=SC2329 # invoked through check
quiet() { "$@" >/dev/null; }

for image in "${images[@]}"; do
  tag=$(printf '%s' "$image" | tr -c 'a-zA-Z0-9' '_')
  echo "=== $image ==="
  if ! ref=$(pull_image "$image"); then
    echo "FAIL $image: cannot pull the image"
    fail=1
    continue
  fi
  # shellcheck disable=SC2329 # invoked through check
  run() {
    "$rt" run --rm "${userns[@]}" --user "$(id -u):$(id -g)" \
      -v "$asset:/opt/graphos/graphos:ro" \
      -v "$root/test-corpus/cobol-sample:/corpus/cobol-sample:ro" \
      -v "$work/utf8:/corpus/utf8:ro" \
      -v "$work/out:/out" \
      "$ref" env -i "$@"
  }
  check "$image: graphos --help" quiet run /opt/graphos/graphos --help

  check "$image: build cobol-sample" \
    run /opt/graphos/graphos /corpus/cobol-sample -o "/out/$tag-cobol" --no-viz
  for prog in Main Main-Callback Util-Run Util-Helper LEGACY; do
    check "$image: cobol-sample graph.json has program $prog" \
      grep -q "\"$prog\"" "$work/out/$tag-cobol/graph.json"
  done

  check "$image: build a non-ASCII identifier under env -i" \
    run /opt/graphos/graphos /corpus/utf8 -o "/out/$tag-utf8" --no-viz
  check "$image: graph.json keeps the identifier café_total" \
    grep -q 'café_total' "$work/out/$tag-utf8/graph.json"

  check "$image: build started through /lib64/ld-linux-x86-64.so.2" \
    run /lib64/ld-linux-x86-64.so.2 /opt/graphos/graphos /corpus/cobol-sample \
      -o "/out/$tag-loader" --no-viz 2> "$work/$tag-loader.err"
  check "$image: the memory-budget re-exec ran with -M (the build above then succeeded through the loader)" \
    grep -q 'Re-executing with RTS flags: +RTS .*-M' "$work/$tag-loader.err"
  check "$image: no uncapped-loader warning" \
    bash -c "! grep -q 'graphos binary path is unknown' '$work/$tag-loader.err'"
  check "$image: loader build wrote graph.json" test -s "$work/out/$tag-loader/graph.json"
  if [ "$fail" -ne 0 ]; then
    echo "--- stderr of the loader run ---"
    cat "$work/$tag-loader.err"
  fi
done

exit "$fail"
