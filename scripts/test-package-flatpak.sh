#!/usr/bin/env bash
# Flatpak install test: fresh ubuntu:24.04 container, install the runtime
# from flathub plus the real bundle with `flatpak install --user`, then
# gate on `flatpak run actor.starintel.zara --help` exiting 0.
#
# --privileged is required because the container must be able to create
# the user namespaces and /proc mounts Flatpak's bubblewrap sandbox needs
# (sandbox-inside-sandbox).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DIST="$ROOT/packaging/dist"

if [ -z "$(find "$DIST" -maxdepth 1 -name 'zara-*.flatpak' -print -quit)" ]; then
    bash "$ROOT/packaging/flatpak/build-flatpak.sh"
fi
test -n "$(find "$DIST" -maxdepth 1 -name 'zara-*.flatpak' -print -quit)"

docker run --rm \
    --privileged \
    -v "$DIST":/pkg:ro \
    ubuntu:24.04 \
    bash -ec '
        set -e
        export DEBIAN_FRONTEND=noninteractive
        apt-get update -qq
        apt-get install -y -qq --no-install-recommends ca-certificates flatpak dbus dbus-user-session >/dev/null
        flatpak remote-add --user --if-not-exists flathub \
            https://flathub.org/repo/flathub.flatpakrepo
        flatpak install --user -y flathub org.freedesktop.Platform//24.08
        flatpak install --user -y /pkg/zara-*.flatpak
        # flatpak run (1.14) needs: the system bus socket at
        # /run/dbus/system_bus_socket, a session bus for the
        # flatpak-session-helper behind --filesystem=home, and
        # XDG_RUNTIME_DIR. Desktops have all three; containers need them
        # provisioned manually.
        mkdir -p /run/dbus
        dbus-daemon --system --fork
        export XDG_RUNTIME_DIR=/tmp/xdg-runtime
        mkdir -m 700 -p "$XDG_RUNTIME_DIR"
        out=$(dbus-run-session -- flatpak run actor.starintel.zara --help) || exit 2
        case "$out" in
            *usage*) echo "flatpak install gate: OK" ;;
            *) echo "unexpected flatpak zara --help output" >&2; exit 3 ;;
        esac
    '
