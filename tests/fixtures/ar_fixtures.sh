#!/bin/sh
# Reference ar archives for tests/ar-test.lisp, written next to this script.
# Needs dpkg-deb and GNU ar (Debian / Ubuntu: dpkg, binutils).
#
#   dpkg-hello.deb  dpkg-deb --build: three members, ar mtime SOURCE_DATE_EPOCH
#   gnu-names.a     ar rcD: names ending in `/', the `//' long-name table, odd sizes
set -eu
here=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export SOURCE_DATE_EPOCH=1767225600 # 2026-01-01 00:00:00 UTC

mkdir -p "$work/hello/DEBIAN" "$work/hello/usr/share/hello"
cat > "$work/hello/DEBIAN/control" <<'EOF'
Package: hello-ar
Version: 1.0
Architecture: all
Maintainer: Nobody <nobody@example.invalid>
Description: fixture for compression-protocol
EOF
printf 'hello\n' > "$work/hello/usr/share/hello/greeting"
find "$work/hello" -type d -exec chmod 755 {} +
find "$work/hello" -type f -exec chmod 644 {} +
dpkg-deb --root-owner-group -Zgzip --build "$work/hello" "$here/dpkg-hello.deb"

cd "$work"
printf 'odd' > a.txt
printf 'even' > sixteen-bytes-ab
printf 'long\n' > a-name-of-more-than-sixteen-bytes.txt
: > empty
rm -f "$here/gnu-names.a"
ar rcD "$here/gnu-names.a" a.txt sixteen-bytes-ab a-name-of-more-than-sixteen-bytes.txt empty
