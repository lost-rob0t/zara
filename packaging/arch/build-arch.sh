#!/usr/bin/env bash
# Stage the payload for makepkg (host side), then makepkg runs inside an
# archlinux:base-devel container. The staged tree lands in
# packaging/dist/arch/ with PKGBUILD + payload.tgz; makepkg builds
# zara-<version>-1-x86_64.pkg.tar.zst there.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

VERSION=$(zara_version)
DIST=$(dist_dir)
PAYLOAD="$DIST/payload"
ARCH_STAGE="$DIST/arch"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    if [ ! -d "$PAYLOAD" ]; then
        bash "$(dirname "$0")/../payload/build-payload.sh"
    fi
    require_docker
    rm -rf "$ARCH_STAGE"
    mkdir -p "$ARCH_STAGE"

    tar -C "$DIST" -czf "$ARCH_STAGE/payload.tgz" payload
    sed -e "s/^pkgver=.*/pkgver=$VERSION/" \
        "$(dirname "$0")/PKGBUILD" > "$ARCH_STAGE/PKGBUILD"
    chown "$(id -u):$(id -g)" "$ARCH_STAGE/payload.tgz" "$ARCH_STAGE/PKGBUILD"

    docker run --rm \
        -e ZARA_IN_CONTAINER=1 \
        -e ZARA_UID="$(id -u)" \
        -e ZARA_GID="$(id -g)" \
        -v "$(repo_root)":/src \
        -v "$ARCH_STAGE":/staging \
        -w /staging \
        archlinux:base-devel \
        bash /src/packaging/arch/build-arch.sh
    exit $?
fi

echo "== makepkg (archlinux)"
# pacman 7 forbids running makepkg as root; use a builder user whose
# pacman access is scoped to NOPASSWD via sudo (needed by -i only, but
# harmless for a plain build).
pacman -Sy --noconfirm swi-prolog >/dev/null
useradd -m builder
echo "builder ALL=(ALL) NOPASSWD: /usr/bin/pacman" > /etc/sudoers.d/builder
chown -R builder:builder /staging
su builder -c "cd /staging && makepkg --force --noconfirm --skipinteg"

hand_back_dist
log_artifact /staging/zara-*.pkg.tar.zst
