#!/usr/bin/env bash
# Download the pinned graphos-lean-critique release, verify it against
# scripts/lean-critique/pin.env, and stage it for a `-flean-critique` build.
#
# Usage: scripts/lean-critique/fetch.sh [DEST]
#   DEST defaults to $LEAN_CRITIQUE_DIR or .lean-critique (git-ignored).
#   Offline: LEAN_CRITIQUE_ASSET_FILE=<asset> and LEAN_CRITIQUE_SUMS_FILE=<SHA256SUMS>
#   use already downloaded files; the tag-commit check (network) is then
#   skipped with a warning.
#
# Checks, all against pin.env: the tag resolves to LEAN_CRITIQUE_TAG_COMMIT
# (git ls-remote, peeled tag); SHA256SUMS has LEAN_CRITIQUE_SHA256SUMS_SHA256
# and lists the asset with LEAN_CRITIQUE_ASSET_SHA256; the asset has that
# hash; the archive and header inside it have their pinned hashes.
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

base="https://github.com/$LEAN_CRITIQUE_REPO/releases/download/$LEAN_CRITIQUE_TAG"
sums="$prefix/SHA256SUMS"

download() { # url dest
  echo "lean-critique: downloading $1" >&2
  curl --fail --location --silent --show-error --proto '=https' --tlsv1.2 \
    --output "$2.part" "$1"
  mv "$2.part" "$2"
}

mkdir -p "$prefix"
if [[ -n "${LEAN_CRITIQUE_ASSET_FILE:-}" || -n "${LEAN_CRITIQUE_SUMS_FILE:-}" ]]; then
  [[ -n "${LEAN_CRITIQUE_ASSET_FILE:-}" && -n "${LEAN_CRITIQUE_SUMS_FILE:-}" ]] \
    || { echo "lean-critique: offline mode needs both LEAN_CRITIQUE_ASSET_FILE and LEAN_CRITIQUE_SUMS_FILE" >&2; exit 1; }
  cp "$LEAN_CRITIQUE_ASSET_FILE" "$asset"
  cp "$LEAN_CRITIQUE_SUMS_FILE" "$sums"
  echo "lean-critique: warning: offline mode, tag commit not checked" >&2
  checked="SHA256SUMS, asset, archive, header; tag commit NOT checked (offline)"
else
  checked="tag commit, SHA256SUMS, asset, archive, header"
  # The release tag must still name the pinned commit (annotated tag, peeled).
  remote_commit=$(git ls-remote "https://github.com/$LEAN_CRITIQUE_REPO" \
    "refs/tags/$LEAN_CRITIQUE_TAG^{}" | cut -f1)
  if [[ "$remote_commit" != "$LEAN_CRITIQUE_TAG_COMMIT" ]]; then
    echo "lean-critique: tag $LEAN_CRITIQUE_TAG resolves to '${remote_commit:-nothing}', pinned $LEAN_CRITIQUE_TAG_COMMIT" >&2
    exit 1
  fi
  if [[ ! -f "$sums" ]] || ! check_sha "$sums" "$LEAN_CRITIQUE_SHA256SUMS_SHA256" 2>/dev/null; then
    download "$base/SHA256SUMS" "$sums"
  fi
  if [[ ! -f "$asset" ]] || ! check_sha "$asset" "$LEAN_CRITIQUE_ASSET_SHA256" 2>/dev/null; then
    download "$url" "$asset"
  fi
fi
check_sha "$sums" "$LEAN_CRITIQUE_SHA256SUMS_SHA256"
# SHA256SUMS must list the asset with the pinned hash.
listed=$(awk -v f="$LEAN_CRITIQUE_ASSET" '{ n = $2; sub(/^\*?(\.\/)?/, "", n); if (n == f) print $1 }' "$sums")
if [[ "$listed" != "$LEAN_CRITIQUE_ASSET_SHA256" ]]; then
  echo "lean-critique: SHA256SUMS lists '${listed:-no entry}' for $LEAN_CRITIQUE_ASSET, pinned $LEAN_CRITIQUE_ASSET_SHA256" >&2
  exit 1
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
echo "lean-critique: graphos-lean-critique $LEAN_CRITIQUE_VERSION verified ($checked)" >&2
cd "$prefix" && pwd
