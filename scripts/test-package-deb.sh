#!/usr/bin/env bash
# Debian/Ubuntu install test: fresh debian:12 container, install the real
# .deb via dpkg -i, gate on `zara --help` exiting 0 with usage output.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DIST="$ROOT/packaging/dist"

if [ -z "$(find "$DIST" -maxdepth 1 -name 'zara_*.deb' -print -quit)" ]; then
    bash "$ROOT/packaging/deb/build-deb.sh"
fi
test -n "$(find "$DIST" -maxdepth 1 -name 'zara_*.deb' -print -quit)"

docker run --rm -v "$DIST":/pkg:ro debian:12 bash -ec '
    set -e
    apt-get update -qq
    apt-get install -y -qq --no-install-recommends swi-prolog >/dev/null
    dpkg -i /pkg/zara_*.deb
    command -v zara
    out=$(zara --help) || exit 2
    case "$out" in
        *usage*) echo "deb install gate: OK" ;;
        *) echo "unexpected zara --help output" >&2; exit 3 ;;
    esac
'
