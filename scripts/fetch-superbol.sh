#!/usr/bin/env bash
# Fetch the SuperBOL COBOL language server recorded in
# examples/cobol/superbol.lock (cobol-language-support, design D6) into DEST.
#
#   scripts/fetch-superbol.sh DEST
#
# Downloads the linux-x64 VSIX from Open VSX, verifies its SHA-256 before
# unpacking anything, and leaves:
#   DEST/bin/superbol-free     the server (`superbol-free lsp`)
#   DEST/gnucobol-config/      the dialect files SuperBOL needs
# The last line printed is `COB_CONFIG_DIR=<path>`, for $GITHUB_ENV or eval.
# SuperBOL is AGPL: it is run as an external process, never shipped.
set -euo pipefail

if [[ $# -ne 1 ]]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
dest=$(mkdir -p "$1" && cd "$1" && pwd)
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
lock="${root}/examples/cobol/superbol.lock"

url=$(sed -n 's/^url=//p' "${lock}")
sha=$(sed -n 's/^sha256=//p' "${lock}")
if [[ -z "${url}" || ! "${sha}" =~ ^[0-9a-f]{64}$ ]]; then
  echo "${lock}: needs url= and a 64-character sha256=" >&2
  exit 2
fi

vsix="${dest}/superbol.vsix"
curl -fsSL --retry 3 -o "${vsix}" "${url}"
actual=$(sha256sum "${vsix}" | cut -d' ' -f1)
if [[ "${actual}" != "${sha}" ]]; then
  echo "SuperBOL VSIX sha256 is ${actual}, superbol.lock records ${sha}" >&2
  rm -f "${vsix}"
  exit 1
fi

unpack="${dest}/unpacked"
rm -rf "${unpack}"
mkdir -p "${unpack}" "${dest}/bin"
unzip -q "${vsix}" 'extension/_dist/superbol-linux-x64' 'extension/gnucobol-config/*' -d "${unpack}"
install -m 0755 "${unpack}/extension/_dist/superbol-linux-x64" "${dest}/bin/superbol-free"
rm -rf "${dest}/gnucobol-config"
mv "${unpack}/extension/gnucobol-config" "${dest}/gnucobol-config"
rm -rf "${unpack}"

"${dest}/bin/superbol-free" --version >&2
echo "COB_CONFIG_DIR=${dest}/gnucobol-config"
