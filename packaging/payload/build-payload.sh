#!/usr/bin/env bash
# Build the self-contained Zara runtime payload shared by every Linux
# package format: a relocatable python-build-standalone CPython, the zara
# wheel with its full install_requires dependency tree, the Prolog KB and
# runtime resources, and one launcher per console script. Runs inside
# debian:12 so the vendored manylinux wheels and toolchain are
# distro-neutral and never depend on the Nix host environment.
set -euo pipefail

. "$(cd "$(dirname "$0")/../lib" && pwd)/common.sh"

if [ -z "${ZARA_IN_CONTAINER:-}" ]; then
    enter_container debian:12 payload/build-payload.sh
    exit $?
fi

SRC=/src
DIST=/src/packaging/dist
PAYLOAD="$DIST/payload"

PBP_RELEASE=20261211
PBP_VERSION=3.13.18
PBP_ARCH=x86_64-unknown-linux-gnu
PBP_URL="https://github.com/astral-sh/python-build-standalone/releases/download/${PBP_RELEASE}/cpython-${PBP_VERSION}%2B${PBP_RELEASE}-${PBP_ARCH}-install_only_stripped.tar.gz"
PBP_SHA256=611aa9224aa2888f72cb561e68938a16fd6fdfef92a2bbdaee439adf54b61dca

RESOURCES="kb modules contracts assets browser-addon skills"

rm -rf "$PAYLOAD"
mkdir -p "$PAYLOAD"

apt-get update -qq
# build-essential + linux-headers: pynput's Linux dependency `evdev` is
# sdist-only on PyPI and compiles ecodes against kernel headers.
apt-get install -y -qq --no-install-recommends \
    ca-certificates curl build-essential linux-headers-amd64 >/dev/null

echo "== fetching python-build-standalone ${PBP_VERSION} (${PBP_RELEASE})"
curl -fsSL -o /tmp/cpython.tgz "$PBP_URL"
echo "${PBP_SHA256}  /tmp/cpython.tgz" | sha256sum -c -
tar -xzf /tmp/cpython.tgz -C "$PAYLOAD"
PYTHON="$PAYLOAD/python/bin/python3"

echo "== building the zara wheel"
"$PYTHON" -m pip wheel --no-deps --wheel-dir "$DIST/wheelhouse" "$SRC" \
    > "$DIST/wheel-build.log" 2>&1 || {
    tail -40 "$DIST/wheel-build.log"
    exit 1
}
WHEEL=$(ls "$DIST"/wheelhouse/zara-*.whl)
echo "== wheel: $(basename "$WHEEL")"

echo "== vendoring the dependency tree into payload/lib (this downloads ~2 GB)"
# python-build-standalone's sysconfig defaults to clang; the container has
# gcc from build-essential.
CC=gcc CXX=g++ "$PYTHON" -m pip install --no-compile --target "$PAYLOAD/lib" "$WHEEL" \
    > "$DIST/payload-pip.log" 2>&1 || {
    tail -40 "$DIST/payload-pip.log"
    exit 1
}

echo "== freezing the resolved dependency set (drift gate against the committed lock)"
PAYLOAD_LIB="$PAYLOAD/lib" "$PYTHON" - <<'PYFREEZE' > "$DIST/requirements-frozen.txt"
import os, sys
from importlib.metadata import distributions
sys.path.insert(0, os.environ["PAYLOAD_LIB"])
seen = {}
for d in distributions(path=[os.environ["PAYLOAD_LIB"]]):
    seen[d.metadata["Name"]] = d.version
for name in sorted(seen, key=str.lower):
    print(f"{name}=={seen[name]}")
PYFREEZE
LOCK="$SRC/packaging/payload/requirements.lock"
if ! diff -u "$LOCK" "$DIST/requirements-frozen.txt" > "$DIST/lock-drift.log"; then
    echo "dependency drift: the freshly resolved tree differs from packaging/payload/requirements.lock" >&2
    head -40 "$DIST/lock-drift.log" >&2
    exit 1
fi

echo "== installing the Prolog KB and runtime resources"
cp "$SRC"/main.pl "$SRC"/version.properties "$SRC"/CHANGELOG.md "$PAYLOAD/lib/"
for res in $RESOURCES; do
    cp -r "$SRC/$res" "$PAYLOAD/lib/$res"
done
mkdir -p "$PAYLOAD/python/share/zarathushtra"
cp "$SRC"/main.pl "$SRC"/version.properties "$PAYLOAD/python/share/zarathushtra/"
for res in $RESOURCES; do
    cp -r "$SRC/$res" "$PAYLOAD/python/share/zarathushtra/$res"
done

echo "== generating console-script launchers"
"$PYTHON" "$SRC/packaging/payload/gen-wrappers.py" \
    "$PAYLOAD" "$SRC/packaging/payload/zara-wrapper.sh"

find "$PAYLOAD" -type d -name '__pycache__' -exec rm -rf {} + 2>/dev/null || true

{
    echo "payload manifest $(date -u +%Y-%m-%dT%H:%M:%SZ)"
    echo "python: python-build-standalone ${PBP_VERSION}+${PBP_RELEASE} (${PBP_ARCH})"
    echo "wheel: $(basename "$WHEEL")"
    echo "sha256(python tarball): ${PBP_SHA256}"
    echo "dependency lock: $(wc -l < "$DIST/requirements-frozen.txt") distributions (packaging/payload/requirements.lock)"
    echo "sha256(dependency lock): $(sha256sum "$DIST/requirements-frozen.txt" | cut -d' ' -f1)"
    echo
    du -sh "$PAYLOAD"
} > "$DIST/payload-manifest.txt"

hand_back_dist
log_artifact "$PAYLOAD"
