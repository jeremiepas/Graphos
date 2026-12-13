#!/usr/bin/env bash
# Tree-equality check of cobol-tree-sitter-grammar task 1.2 (route 3).
# Usage: run.sh <tree-sitter v0.24.7 checkout> <CobolCraft checkout>   (from the repository root)
set -euo pipefail
rt=$1; corpus=$2; out=$(mktemp -d); here=$(dirname "$0")
g=vendor/tree-sitter-cobol/src
inc=$(find ~/.cabal/packages ~/.cache/cabal/packages -name 'tree-sitter-0.9.0.3.tar.gz' 2>/dev/null | head -1 || true)
mkdir -p "$out/hs" && tar xzf "$inc" -C "$out/hs"
hsinc="$out/hs/tree-sitter-0.9.0.3/vendor/tree-sitter/lib/include"   # the ABI-11 header that must lose
for f in "$g/parser.c" "$g/scanner.c" "$g/free_format.c"; do cc -O2 -c "$f" -o "$out/$(basename "$f" .c).o"; done
cc -O2 -c -I"$hsinc" -Ivendor/tree-sitter-abi14/lib/src cbits/cobol_grammar.c -o "$out/cobol_grammar.o"
cc -O2 -c -I"$rt/lib/include" -I"$rt/lib/src" "$rt/lib/src/lib.c" -o "$out/reflib.o"
objs="$out/parser.o $out/scanner.o $out/free_format.o"
cc -O2 "$here/graphos_side.c" "$out/cobol_grammar.o" $objs -o "$out/graphos_side"
cc -O2 -I"$rt/lib/include" "$here/reference_side.c" "$out/reflib.o" $objs -o "$out/reference_side"
fx=test-corpus/cobol-sample
free=$(find "$corpus" -name '*.cob' -o -name '*.cpy' | sort; echo $fx/util.cob $fx/main.cob $fx/copybooks/ASSERT.cpy $fx/copybooks/DD-SAMPLE.cpy)
SEXP=1 "$out/graphos_side" free $free | awk 'NR%2==1{print $1; next}{print}' > "$out/mine.free"
"$out/reference_side" free $free > "$out/ref.free"
SEXP=1 "$out/graphos_side" fixed $fx/legacy.cbl | awk 'NR%2==1{print $1; next}{print}' > "$out/mine.fixed"
"$out/reference_side" fixed $fx/legacy.cbl > "$out/ref.fixed"
python3 -I "$here/compare.py" "$out/mine.free" "$out/ref.free" "$out/mine.fixed" "$out/ref.fixed"
