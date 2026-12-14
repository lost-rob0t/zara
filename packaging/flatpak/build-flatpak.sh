#!/usr/bin/env bash
# Build the Flatpak bundle (inside ubuntu:24.04 with flatpak-builder).
#
# The shared payload plus the relocatable SWI-Prolog bundle are staged
# under packaging/flatpak/staging/ (gitignored) so the manifest's
# relative sources resolve. flatpak-builder builds against
# org.freedesktop 24.08 and produces a single-file bundle
# zara-<version>.flatpak installable with `flatpak install --user`.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    # flatpak-builder's build steps run through bubblewrap, which needs
    # user namespaces and fresh /proc mounts: sandbox-in-sandbox requires
    # a privileged container (documented in scripts/test-package-flatpak.sh).
    enter_container ubuntu:24.04 flatpak/build-flatpak.sh "--privileged"
    exit $?
fi

VERSION=$(zara_version)
SRC=/src/packaging
DIST=/src/packaging/dist
MANIFEST_DIR=/src/packaging/flatpak
STAGING="$MANIFEST_DIR/staging"

PAYLOAD="$DIST/payload"
SWIPL="$DIST/swipl-bundle"

if [ ! -d "$PAYLOAD" ] || [ ! -d "$SWIPL" ]; then
    echo "error: payload and swipl-bundle required first" >&2
    exit 1
fi

export DEBIAN_FRONTEND=noninteractive
apt-get update -qq
apt-get install -y -qq --no-install-recommends ca-certificates flatpak flatpak-builder elfutils >/dev/null

rm -rf "$STAGING" "$MANIFEST_DIR/repo" "$MANIFEST_DIR/build"
mkdir -p "$STAGING"
cp -a "$PAYLOAD" "$STAGING/payload"
mkdir -p "$STAGING/payload/swipl"
cp -a "$SWIPL/." "$STAGING/payload/swipl/"
chown -R root:root "$STAGING"

flatpak remote-add --user --if-not-exists flathub \
    https://flathub.org/repo/flathub.flatpakrepo

echo "== fetching org.freedesktop 24.08 sdk+runtime"
flatpak install --user -y --or-update \
    flathub org.freedesktop.Platform//24.08 org.freedesktop.Sdk//24.08

echo "== building the flatpak"
# --disable-rofiles-fuse: containers have no /dev/fuse; this is the
# standard CI mode for flatpak-builder.
flatpak-builder --user --force-clean --disable-rofiles-fuse \
    --repo="$MANIFEST_DIR/repo" \
    --jobs="$(nproc)" \
    "$MANIFEST_DIR/build" \
    "$MANIFEST_DIR/actor.starintel.zara.json"

flatpak build-bundle "$MANIFEST_DIR/repo" \
    "$DIST/zara-${VERSION}.flatpak" actor.starintel.zara

rm -rf "$STAGING" "$MANIFEST_DIR/build"

hand_back_dist
log_artifact "$DIST/zara-${VERSION}.flatpak"
