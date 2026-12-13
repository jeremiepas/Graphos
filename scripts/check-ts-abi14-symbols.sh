#!/usr/bin/env bash
# Check that the second tree-sitter runtime (cbits/cobol_grammar.c, ABI 14)
# cannot clash with the ABI 9-11 runtime of the Haskell tree-sitter package:
# every global symbol its object defines must be graphos_ts14_* or
# graphos_cobol_*, and it must reference no ts_* symbol from outside
# (cobol-tree-sitter-grammar, design D1 route 3).
#
# Usage: scripts/check-ts-abi14-symbols.sh [object]
#   Without an argument, checks the newest cobol_grammar.o of the cabal build
#   in dist-newstyle, or compiles cbits/cobol_grammar.c when there is none.
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
obj=${1:-}
if [ -z "$obj" ]; then
  # the newest object: with several build directories (other GHC versions,
  # flags or package versions) the first hit may be a stale one
  obj=$(find "$root/dist-newstyle" -path '*/build/cbits/cobol_grammar.o' -printf '%T@ %p\n' 2>/dev/null \
          | sort -rn | head -n 1 | cut -d' ' -f2- || true)
fi
if [ -z "$obj" ]; then
  tmp=$(mktemp -d)
  trap 'rm -rf "$tmp"' EXIT
  obj="$tmp/cobol_grammar.o"
  cc -O1 -c -I"$root/vendor/tree-sitter-abi14/lib/include" -I"$root/vendor/tree-sitter-abi14/lib/src" "$root/cbits/cobol_grammar.c" -o "$obj"
fi

if [ ! -f "$obj" ]; then
  echo "no object file: $obj" >&2
  exit 1
fi

stray=$(nm --defined-only -g "$obj" | awk '{print $3}' | grep -Ev '^(graphos_ts14_|graphos_cobol_)' || true)
foreign=$(nm -u "$obj" | awk '{print $2}' | grep -E '^_?ts_' || true)
if [ -n "$stray" ] || [ -n "$foreign" ]; then
  echo "cobol_grammar.o ($obj) is not isolated:" >&2
  [ -n "$stray" ] && printf '  defines %s\n' $stray >&2
  [ -n "$foreign" ] && printf '  references %s\n' $foreign >&2
  exit 1
fi
echo "ok: $obj defines only graphos_ts14_* / graphos_cobol_* globals and references no ts_* symbol"
