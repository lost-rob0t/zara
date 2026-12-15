#!/usr/bin/env bash
# AppImage install test: fresh ubuntu:24.04 container, run the real
# AppImage bundle with --appimage-extract-and-run, gate on the bundled
# `zara --help` (the AppRun entry point resolves to zara) exiting 0 with
# usage output.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DIST="$ROOT/packaging/dist"

if [ -z "$(find "$DIST" -maxdepth 1 -name 'zara-*.AppImage' -print -quit)" ]; then
    bash "$ROOT/packaging/appimage/build-appimage.sh"
fi
test -n "$(find "$DIST" -maxdepth 1 -name 'zara-*.AppImage' -print -quit)"

docker run --rm -v "$DIST":/pkg:ro ubuntu:24.04 bash -ec '
    set -e
    appimage=$(ls /pkg/zara-*.AppImage)
    test -x "$appimage"
    out=$("$appimage" --appimage-extract-and-run --help) || exit 2
    case "$out" in
        *usage*) echo "appimage install gate: OK" ;;
        *) echo "unexpected zara --help output" >&2; exit 3 ;;
    esac
'
