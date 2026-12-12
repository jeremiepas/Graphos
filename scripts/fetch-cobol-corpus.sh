#!/usr/bin/env bash
# Fetch the COBOL reference corpus at the commit recorded in
# examples/cobol/corpus.lock (cobol-language-support, cobol-corpus-validation
# "Pinned reference corpus"), into DEST.
#
#   scripts/fetch-cobol-corpus.sh DEST
#
# The commit is fetched by SHA (shallow), retried three times, and the
# checkout's HEAD is verified: a mismatch exits 1 naming both SHAs.
set -euo pipefail

if [[ $# -ne 1 ]]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
dest=$1
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
lock="${root}/examples/cobol/corpus.lock"

url=$(sed -n 's/^url=//p' "${lock}")
commit=$(sed -n 's/^commit=//p' "${lock}")
if [[ -z "${url}" || ! "${commit}" =~ ^[0-9a-f]{40}$ ]]; then
  echo "${lock}: needs url= and a 40-character commit=" >&2
  exit 2
fi

mkdir -p "${dest}"
if [[ ! -d "${dest}/.git" ]]; then
  git -C "${dest}" init -q
  git -C "${dest}" remote add origin "${url}"
fi

attempt=1
until git -C "${dest}" fetch -q --depth 1 origin "${commit}"; do
  if (( attempt >= 3 )); then
    echo "fetch of ${url} ${commit} failed ${attempt} times" >&2
    exit 1
  fi
  attempt=$((attempt + 1))
  sleep $((attempt * 5))
done
git -C "${dest}" -c advice.detachedHead=false checkout -q FETCH_HEAD

head=$(git -C "${dest}" rev-parse HEAD)
if [[ "${head}" != "${commit}" ]]; then
  echo "corpus HEAD is ${head}, corpus.lock records ${commit}" >&2
  exit 1
fi
echo "${dest} at ${commit}"
