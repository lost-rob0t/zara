#!/usr/bin/env bash
# Build the AppImage (inside debian:12, using the AppImageKit tool itself
# with --appimage-extract-and-run since containers have no FUSE).
#
# Layout: the shared payload becomes the AppDir's usr/ tree (relocatable
# Python + zara wheel + dependency tree + Prolog KB), the relocatable
# SWI-Prolog bundle merges in at usr/swipl, and a shell AppRun execs
# usr/bin/zara so `zara --help` works via --appimage-extract-and-run on
# any glibc distro.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    enter_container debian:12 appimage/build-appimage.sh
    exit $?
fi

VERSION=$(zara_version)
SRC=/src
DIST=/src/packaging/dist
PAYLOAD="$DIST/payload"
SWIPL="$DIST/swipl-bundle"
APPDIR="$DIST/appimage/AppDir"

if [ ! -d "$PAYLOAD" ] || [ ! -d "$SWIPL" ]; then
    echo "error: payload and swipl-bundle required first" >&2
    exit 1
fi

apt-get update -qq
apt-get install -y -qq --no-install-recommends ca-certificates curl file squashfs-tools >/dev/null

APPIMAGETOOL="$DIST/appimage/appimagetool"
if [ ! -x "$APPIMAGETOOL" ]; then
    echo "== fetching appimagetool"
    mkdir -p "$(dirname "$APPIMAGETOOL")"
    curl -fsSL -o "$APPIMAGETOOL" \
        https://github.com/AppImage/AppImageKit/releases/download/continuous/appimagetool-x86_64.AppImage
    # Pin: council finding F3 — the tool that assembles the distributable
    # artifact is hashed like every other fetched input; a silently replaced
    # upstream file fails the build instead of shipping.
    echo "b90f4a8b18967545fda78a445b27680a1642f1ef9488ced28b65398f2be7add2  $APPIMAGETOOL" | sha256sum -c - || exit 1
    chmod +x "$APPIMAGETOOL"
fi

rm -rf "$DIST/appimage/AppDir"
mkdir -p "$APPDIR/usr"

cp -a "$PAYLOAD/." "$APPDIR/usr/"
mkdir -p "$APPDIR/usr/swipl"
cp -a "$SWIPL/." "$APPDIR/usr/swipl/"

install -Dm0644 "$SRC/packaging/appimage/zara.desktop" \
    "$APPDIR/usr/share/applications/actor.starintel.zara.desktop"
install -Dm0644 "$SRC/packaging/appimage/zara.desktop" "$APPDIR/zara.desktop"
install -Dm0644 "$SRC/packaging/appimage/actor.starintel.zara.metainfo.xml" \
    "$APPDIR/usr/share/metainfo/actor.starintel.zara.metainfo.xml"
install -Dm0644 "$SRC/packaging/appimage/zara.svg" \
    "$APPDIR/usr/share/icons/hicolor/scalable/apps/actor.starintel.zara.svg"
install -Dm0644 "$SRC/packaging/appimage/zara-128.png" \
    "$APPDIR/usr/share/icons/hicolor/128x128/apps/actor.starintel.zara.png"
install -Dm0644 "$SRC/LICENSE" \
    "$APPDIR/usr/share/licenses/zara/LICENSE"
ln -sf usr/share/icons/hicolor/scalable/apps/actor.starintel.zara.svg \
    "$APPDIR/.DirIcon"
ln -sf usr/share/icons/hicolor/scalable/apps/actor.starintel.zara.svg \
    "$APPDIR/actor.starintel.zara.svg"

cat > "$APPDIR/AppRun" <<'EOF'
#!/bin/sh
HERE="$(cd "$(dirname "$0")" && pwd -P)"
exec "$HERE/usr/bin/zara" "$@"
EOF
chmod +x "$APPDIR/AppRun"

echo "== assembling the AppImage"
"$APPIMAGETOOL" --appimage-extract-and-run \
    "$APPDIR" "$DIST/zara-${VERSION}-x86_64.AppImage"

hand_back_dist
log_artifact "$DIST/zara-${VERSION}-x86_64.AppImage"
