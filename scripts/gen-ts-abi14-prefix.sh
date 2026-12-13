#!/usr/bin/env bash
# Regenerate cbits/ts_abi14_prefix.h: one `#define sym graphos_ts14_sym` per
# global symbol the vendored ABI-14 tree-sitter runtime (vendor/tree-sitter-abi14)
# defines, so it links beside the ABI 9-11 runtime of the Haskell tree-sitter
# package without a clash (cobol-tree-sitter-grammar, design D1 route 3).
#
# Usage: scripts/gen-ts-abi14-prefix.sh   (from the repository root; needs cc, nm)
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
lib="$root/vendor/tree-sitter-abi14/lib"
out="$root/cbits/ts_abi14_prefix.h"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

cc -O0 -c -I"$lib/include" -I"$lib/src" "$lib/src/lib.c" -o "$tmp/lib.o"
nm --defined-only -g "$tmp/lib.o" | awk '{print $3}' | LC_ALL=C sort > "$tmp/syms.txt"

{
  echo '/* Generated: every global symbol the tree-sitter v0.24.7 runtime of'
  echo ' * vendor/tree-sitter-abi14 defines, renamed with the prefix graphos_ts14_ so'
  echo ' * that it cannot clash with the ABI 9-11 runtime of the Haskell tree-sitter'
  echo ' * package linked into the same binary (cobol-tree-sitter-grammar, design D1'
  echo ' * route 3). Regenerate with scripts/gen-ts-abi14-prefix.sh after updating'
  echo ' * the vendored runtime. */'
  echo '#ifndef GRAPHOS_TS_ABI14_PREFIX_H_'
  echo '#define GRAPHOS_TS_ABI14_PREFIX_H_'
  while read -r s; do echo "#define $s graphos_ts14_$s"; done < "$tmp/syms.txt"
  echo '#endif'
} > "$out"
echo "wrote $out ($(wc -l < "$tmp/syms.txt") symbols)"
