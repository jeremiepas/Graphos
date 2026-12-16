#!/usr/bin/env bash
# release-container-and-deb, D1/D2: wrap a prebuilt graphos binary in a
# Debian package with dpkg-deb. Never rebuilds: /usr/bin/graphos is the given
# file, byte for byte.
#
#   packaging/deb/build.sh <binary> <version> <outdir>
#
# Writes <outdir>/graphos_<version>_amd64.deb and its .sha256 (sha256sum
# format, file name only). <version> is the tag without its leading `v`
# (a leading `v` is stripped). `-rc.N` becomes `~rc.N`, so that a release
# candidate sorts before its stable version for dpkg; the file name keeps the
# tag's spelling.
set -euo pipefail

usage() { echo "usage: $0 <binary> <version> <outdir>" >&2; exit 2; }
[ "$#" -eq 3 ] || usage

binary=$(realpath "$1")
version=${2#v}
outdir=$3
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
root=$(cd "$here/../.." && pwd)

[ -f "$binary" ] || { echo "build.sh: no such binary: $1" >&2; exit 1; }
[[ "$version" =~ ^[0-9][0-9A-Za-z.+~-]*$ ]] \
  || { echo "build.sh: bad version: $2" >&2; exit 1; }
deb_version=${version//-rc./~rc.}

mkdir -p "$outdir"
outdir=$(realpath "$outdir")
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
pkg=$stage/graphos

install -D -m 0755 "$binary" "$pkg/usr/bin/graphos"
install -D -m 0644 "$root/LICENSE" "$pkg/usr/share/doc/graphos/copyright"
install -D -m 0644 "$root/README.md" "$pkg/usr/share/doc/graphos/README.md"

installed_size=$(du -sk --apparent-size "$pkg/usr" | cut -f1)
mkdir -p "$pkg/DEBIAN"
sed -e "s/@VERSION@/$deb_version/" -e "s/@INSTALLED_SIZE@/$installed_size/" \
  "$here/control.in" > "$pkg/DEBIAN/control"
chmod 0644 "$pkg/DEBIAN/control"

# Directories 0755 whatever the umask; files keep the modes set above.
find "$pkg" -type d -exec chmod 0755 {} +

name="graphos_${version}_amd64.deb"
dpkg-deb --root-owner-group -Zxz --build "$pkg" "$outdir/$name" >/dev/null
(cd "$outdir" && sha256sum "$name" > "$name.sha256")
echo "$outdir/$name"
