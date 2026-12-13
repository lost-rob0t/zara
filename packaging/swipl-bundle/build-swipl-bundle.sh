#!/usr/bin/env bash
# Build a relocatable SWI-Prolog bundle used by the self-contained formats
# (AppImage, Flatpak), where no system swi-prolog is reachable. Extracted
# from Debian's swi-prolog package into a self-carrying tree with its
# non-glibc shared libraries, so pyswip can load it through the
# LIBSWIPL_PATH/SWI_HOME_DIR environment the Zara launcher exports.
# deb/rpm/pacman packages do NOT use this: they depend on the distro
# swi-prolog package instead.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    enter_container debian:12 swipl-bundle/build-swipl-bundle.sh
    exit $?
fi

DIST=/src/packaging/dist
BUNDLE="$DIST/swipl-bundle"

apt-get update -qq
apt-get install -y -qq --no-install-recommends swi-prolog >/dev/null

rm -rf "$BUNDLE"
mkdir -p "$BUNDLE/bin" "$BUNDLE/lib" "$BUNDLE/home"

cp -a "$(command -v swipl)" "$BUNDLE/bin/swipl.bin"
cp -a "$(swipl --home)/." "$BUNDLE/home/"

for lib in $(ldd "$BUNDLE/bin/swipl.bin" | awk '$3 ~ /^\// {print $3}'); do
    case "$lib" in
        *libc.so* | *ld-linux*) continue ;;
        *) cp -aL "$lib" "$BUNDLE/lib/" ;;
    esac
done

cat > "$BUNDLE/bin/swipl" <<'EOF'
#!/bin/sh
HERE="$(cd "$(dirname "$0")/.." && pwd -P)"
export LD_LIBRARY_PATH="$HERE/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export SWI_HOME_DIR="$HERE/home"
exec "$HERE/bin/swipl.bin" "$@"
EOF
chmod +x "$BUNDLE/bin/swipl"

echo "== bundle smoke test"
LD_LIBRARY_PATH="$BUNDLE/lib" SWI_HOME_DIR="$BUNDLE/home" \
    "$BUNDLE/bin/swipl.bin" -q -t halt -g 'writeln(swi-bundle-ok)'

hand_back_dist
log_artifact "$BUNDLE"
