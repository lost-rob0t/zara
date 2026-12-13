#!/usr/bin/env bash
# Fedora install test: fresh fedora:41 container, install the real .rpm
# via dnf, gate on `zara --help` exiting 0 with usage output.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DIST="$ROOT/packaging/dist"

if [ -z "$(find "$DIST" -maxdepth 1 -name 'zara-*.rpm' -print -quit)" ]; then
    bash "$ROOT/packaging/rpm/build-rpm.sh"
fi
test -n "$(find "$DIST" -maxdepth 1 -name 'zara-*.rpm' -print -quit)"

docker run --rm -v "$DIST":/pkg:ro fedora:41 bash -ec '
    set -e
    dnf install -y -q /pkg/zara-*.rpm
    command -v zara
    out=$(zara --help) || exit 2
    case "$out" in
        *usage*) echo "rpm install gate: OK" ;;
        *) echo "unexpected zara --help output" >&2; exit 3 ;;
    esac
'
