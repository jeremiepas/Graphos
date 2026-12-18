#!/usr/bin/env bash
# portable-release-binary gate, ELF part: the Linux asset must request the
# standard x86_64 loader, need no glibc symbol newer than 2.35 and link only
# glibc's own libraries dynamically.
#
#   scripts/release/check-elf.sh dist/release/graphos-linux-x86_64
#
# Needs binutils (readelf, objdump). Exits 1 on the first failed check class
# after printing every failure.
set -euo pipefail

bin=${1:?usage: $0 <binary>}
max_glibc=${GRAPHOS_MAX_GLIBC:-2.35}
expected_interp=/lib64/ld-linux-x86-64.so.2
allowed_needed=(libc.so.6 libm.so.6 libpthread.so.0 libdl.so.2 librt.so.1 ld-linux-x86-64.so.2)

fail=0

interp=$(readelf -l "$bin" | sed -n 's/.*Requesting program interpreter: \(.*\)\]/\1/p')
if [ "$interp" = "$expected_interp" ]; then
  echo "ok   interpreter: $interp"
else
  echo "FAIL interpreter: '${interp:-<none>}' (expected $expected_interp)"
  fail=1
fi

highest=$(objdump -T "$bin" | grep -o 'GLIBC_[0-9][0-9.]*' | sed 's/GLIBC_//' | sort -uV | tail -n 1)
if [ -z "$highest" ]; then
  echo "FAIL glibc: no GLIBC_ symbol versions found (not a dynamic glibc binary?)"
  fail=1
elif [ "$(printf '%s\n%s\n' "$highest" "$max_glibc" | sort -V | tail -n 1)" = "$max_glibc" ]; then
  echo "ok   highest glibc symbol version: GLIBC_$highest (<= $max_glibc)"
else
  echo "FAIL highest glibc symbol version: GLIBC_$highest (> $max_glibc)"
  objdump -T "$bin" | grep "GLIBC_$highest" | head -n 10 | sed 's/^/       /'
  fail=1
fi

mapfile -t needed < <(readelf -d "$bin" | sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p')
if [ "${#needed[@]}" -eq 0 ]; then
  echo "FAIL needed: no NEEDED entries (a static binary cannot dlopen runtime grammars)"
  fail=1
fi
for lib in "${needed[@]}"; do
  ok=0
  for allowed in "${allowed_needed[@]}"; do
    [ "$lib" = "$allowed" ] && ok=1
  done
  if [ "$ok" -eq 1 ]; then
    echo "ok   needed: $lib"
  else
    echo "FAIL needed: $lib is not in the allow-list (${allowed_needed[*]})"
    fail=1
  fi
done

exit "$fail"
