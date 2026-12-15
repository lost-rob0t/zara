#!/usr/bin/env bash
# Build the RPM package (rpmbuild, inside fedora:41).
#
# Same payload layout as the deb: /opt/zara plus /usr/bin symlinks, with
# `Requires: (swi-prolog or pl)` so dnf pulls the distro SWI-Prolog.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    enter_container fedora:41 rpm/build-rpm.sh
    exit $?
fi

VERSION=$(zara_version)
DIST=/src/packaging/dist
PAYLOAD="$DIST/payload"

if [ ! -d "$PAYLOAD" ]; then
    echo "error: payload missing; run packaging/payload/build-payload.sh first" >&2
    exit 1
fi

dnf install -y -q rpm-build >/dev/null

rm -rf "$DIST/rpmbuild"
TOPDIR="$DIST/rpmbuild"
mkdir -p "$TOPDIR"/{BUILD,RPMS,SOURCES,SPECS,SRPMS}

rpmbuild -bb \
    --define "_topdir $TOPDIR" \
    --define "zara_version $VERSION" \
    --define "zara_payload $PAYLOAD" \
    /src/packaging/rpm/zara.spec

RPM=$(ls "$TOPDIR"/RPMS/x86_64/zara-*.rpm)
mv "$RPM" "$DIST/"

echo "== package sanity"
rpm -qip "$DIST"/zara-*.rpm

hand_back_dist
log_artifact "$DIST"/zara-*.rpm
