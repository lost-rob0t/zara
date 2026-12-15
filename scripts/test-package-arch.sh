#!/usr/bin/env bash
# Arch install test: fresh archlinux:base-devel container, stage the
# PKGBUILD + payload, makepkg -i, pacman -Qi, then gate on `zara --help`.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DIST="$ROOT/packaging/dist"
ARCH_STAGE="$DIST/arch"

if [ ! -f "$ARCH_STAGE/PKGBUILD" ] || [ ! -f "$ARCH_STAGE/payload.tgz" ]; then
    bash "$ROOT/packaging/arch/build-arch.sh"
fi

docker run --rm \
    -v "$ARCH_STAGE":/build \
    -w /build \
    archlinux:base-devel \
    bash -ec '
        set -e
        pacman -Sy --noconfirm >/dev/null
        useradd -m builder
        echo "builder ALL=(ALL) NOPASSWD: /usr/bin/pacman" > /etc/sudoers.d/builder
        chown -R builder:builder /build
        su builder -c "cd /build && makepkg -i --noconfirm --skipinteg"
        test -e zara-[0-9]*.pkg.tar.zst
        pacman -Qi zara
        test -x /opt/zara/bin/zara
        test -L /usr/bin/zara
        out=$(zara --help) || exit 2
        case "$out" in
            *usage*) echo "arch install gate: OK" ;;
            *) echo "unexpected zara --help output" >&2; exit 3 ;;
        esac
    '
