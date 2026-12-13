#!/usr/bin/env bash
# Download the pinned graphos-lean-critique release, verify it against
# scripts/lean-critique/pin.env, and stage it for a `-flean-critique` build.
#
# Usage: scripts/lean-critique/fetch.sh [DEST]
#   DEST defaults to $LEAN_CRITIQUE_DIR or .lean-critique (git-ignored).
#   LEAN_CRITIQUE_ASSET_FILE=<path> uses an already downloaded asset (offline).
#
# Prints the staged prefix on stdout. Layout:
#   <prefix>/include/graphos_lean_critique.h
#   <prefix>/static/libgraphoslean.a   (only the archive: the linker cannot
#                                       pick the .so, so the build links
#                                       statically per the contract inventory)
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
# shellcheck source=scripts/lean-critique/pin.env
source "$here/pin.env"

dest=${1:-${LEAN_CRITIQUE_DIR:-.lean-critique}}
prefix="$dest/$LEAN_CRITIQUE_VERSION"
asset="$prefix/$LEAN_CRITIQUE_ASSET"
url="https://github.com/$LEAN_CRITIQUE_REPO/releases/download/$LEAN_CRITIQUE_TAG/$LEAN_CRITIQUE_ASSET"

check_sha() { # file expected
  local got
  got=$(sha256sum "$1" | cut -d' ' -f1)
  if [[ "$got" != "$2" ]]; then
    echo "lean-critique: checksum mismatch for $1" >&2
    echo "  expected $2" >&2
    echo "  got      $got" >&2
    return 1
  fi
}

mkdir -p "$prefix"
if [[ -n "${LEAN_CRITIQUE_ASSET_FILE:-}" ]]; then
  cp "$LEAN_CRITIQUE_ASSET_FILE" "$asset"
elif [[ ! -f "$asset" ]] || ! check_sha "$asset" "$LEAN_CRITIQUE_ASSET_SHA256" 2>/dev/null; then
  echo "lean-critique: downloading $url" >&2
  curl --fail --location --silent --show-error --proto '=https' --tlsv1.2 \
    --output "$asset.part" "$url"
  mv "$asset.part" "$asset"
fi
check_sha "$asset" "$LEAN_CRITIQUE_ASSET_SHA256"

work="$prefix/extract"
rm -rf "$work" "$prefix/include" "$prefix/static"
mkdir -p "$work"
tar -xzf "$asset" -C "$work"
root="$work/graphos-lean-critique-$LEAN_CRITIQUE_VERSION"
[[ -d "$root" ]] || { echo "lean-critique: unexpected archive layout" >&2; exit 1; }
[[ "$(cat "$root/VERSION")" == "$LEAN_CRITIQUE_VERSION" ]] \
  || { echo "lean-critique: VERSION in the archive is not $LEAN_CRITIQUE_VERSION" >&2; exit 1; }
check_sha "$root/lib/libgraphoslean.a" "$LEAN_CRITIQUE_LIBA_SHA256"
check_sha "$root/include/graphos_lean_critique.h" "$LEAN_CRITIQUE_HEADER_SHA256"

mkdir -p "$prefix/include" "$prefix/static"
cp "$root/include/graphos_lean_critique.h" "$prefix/include/"
cp "$root/lib/libgraphoslean.a" "$prefix/static/"
echo "lean-critique: graphos-lean-critique $LEAN_CRITIQUE_VERSION verified (sha256 $LEAN_CRITIQUE_ASSET_SHA256)" >&2
cd "$prefix" && pwd
