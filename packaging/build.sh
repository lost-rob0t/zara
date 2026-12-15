#!/usr/bin/env bash
# Build every Linux package format for issue #585. Each format builds in
# its native distro container (docker required); artifacts land in
# packaging/dist/. Callable from `nix develop` — the builds never depend
# on the Nix environment beyond bash and docker.
set -euo pipefail

PACK="$(cd "$(dirname "$0")" && pwd)"

bash "$PACK/payload/build-payload.sh"
bash "$PACK/swipl-bundle/build-swipl-bundle.sh"
bash "$PACK/deb/build-deb.sh"
bash "$PACK/rpm/build-rpm.sh"
bash "$PACK/arch/build-arch.sh"
bash "$PACK/appimage/build-appimage.sh"
bash "$PACK/flatpak/build-flatpak.sh"

echo
echo "== artifacts"
ls -lh "$PACK/dist" | grep -Ei 'zara.*\.(deb|rpm|pkg\.tar\.zst|AppImage|flatpak)$'
