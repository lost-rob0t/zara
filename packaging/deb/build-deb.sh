#!/usr/bin/env bash
# Build the Debian/Ubuntu package (dpkg-deb, inside debian:12).
#
# Layout: the shared payload at /opt/zara, symlinks for every console
# script in /usr/bin, and a dependency on the distro swi-prolog package
# (pyswip needs the system libswipl). Install with
# `apt-get install /path/zara_<version>_amd64.deb` or `dpkg -i` after
# installing swi-prolog.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    enter_container debian:12 deb/build-deb.sh
    exit $?
fi

VERSION=$(zara_version)
DIST=/src/packaging/dist
PAYLOAD="$DIST/payload"
STAGE="$DIST/deb-stage/zara_${VERSION}_amd64"

if [ ! -d "$PAYLOAD" ]; then
    echo "error: payload missing; run packaging/payload/build-payload.sh first" >&2
    exit 1
fi

rm -rf "$DIST/deb-stage"
mkdir -p "$STAGE/DEBIAN" "$STAGE/opt" "$STAGE/usr/bin" "$STAGE/usr/share/doc/zara"

cp -a "$PAYLOAD" "$STAGE/opt/zara"
for launcher in "$STAGE/opt/zara/bin/"*; do
    ln -s "/opt/zara/bin/$(basename "$launcher")" "$STAGE/usr/bin/$(basename "$launcher")"
done

cp /src/LICENSE "$STAGE/usr/share/doc/zara/copyright"
cp /src/CHANGELOG.md "$STAGE/usr/share/doc/zara/changelog"

sed -e "s/@VERSION@/${VERSION}/g" \
    -e "s/@INSTALLED_SIZE@/$(du -sk "$STAGE/opt" | cut -f1)/" \
    /src/packaging/deb/control > "$STAGE/DEBIAN/control"

dpkg-deb --root-owner-group --build "$STAGE" "$DIST/zara_${VERSION}_amd64.deb"

echo "== package sanity"
dpkg-deb -I "$DIST/zara_${VERSION}_amd64.deb" | sed -n '1,12p'

hand_back_dist
log_artifact "$DIST/zara_${VERSION}_amd64.deb"
