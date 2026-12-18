#!/bin/sh
# Builds the Debian and Ubuntu package: deb.sh <version> <amd64|arm64> <binary> <output>
set -eu

root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
chmod 755 "$root"
install -D -m 755 "$3" "$root/usr/bin/cobblr"
mkdir "$root/DEBIAN"
cat > "$root/DEBIAN/control" <<CONTROL
Package: cobblr
Version: $1
Architecture: $2
Maintainer: Cobblr <https://github.com/SaffronG/Cobblr>
Depends: clang (>= 1:15~) | clang-15 | clang-16 | clang-17 | clang-18 | clang-19 | clang-20 | clang-21 | clang-22
Section: devel
Priority: optional
Homepage: https://github.com/SaffronG/Cobblr
Description: Compiler for the Cobblr programming language
CONTROL
dpkg-deb --root-owner-group --build "$root" "$4"
