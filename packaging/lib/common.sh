#!/usr/bin/env bash
# Shared helpers for the Zara Linux packaging harness.
#
# Every format build sources this. Nothing here needs host tooling beyond
# bash and docker: each format builds inside its native distro container
# (debian:12, fedora:41, archlinux:base-devel, ubuntu:24.04) so the
# packaging toolchain always matches the target distro.

packaging_root() {
    cd "$(dirname "${BASH_SOURCE[1]}")/.." && pwd
}

repo_root() {
    cd "$(packaging_root)/.." && pwd
}

# Canonical product version (setup.py consumes the same file).
zara_version() {
    sed -n 's/^zara.version=//p' "$(repo_root)/version.properties" | head -1
}

dist_dir() {
    echo "$(packaging_root)/dist"
}

require_docker() {
    if ! command -v docker >/dev/null 2>&1; then
        echo "error: docker is required to build and test Linux packages" >&2
        exit 1
    fi
}

# Self-re-exec pattern: when a build script runs outside a container it
# relaunches itself inside its native distro image with the repository
# mounted at /src. Inside (ZARA_IN_CONTAINER=1) it runs the real build and
# hands the dist tree back to the invoking user's uid/gid.
enter_container() {
    local image="$1"
    local script="$2"
    local extra_docker_args="${3:-}"
    if [ -n "${ZARA_IN_CONTAINER:-}" ]; then
        return 1
    fi
    require_docker
    mkdir -p "$(dist_dir)"
    # shellcheck disable=SC2086
    docker run --rm $extra_docker_args \
        -e ZARA_IN_CONTAINER=1 \
        -e ZARA_UID="$(id -u)" \
        -e ZARA_GID="$(id -g)" \
        -v zara-packaging-pip-cache:/root/.cache/pip \
        -v "$(repo_root)":/src \
        -w /src \
        "$image" \
        bash "/src/packaging/$2"
}

hand_back_dist() {
    if [ -n "${ZARA_UID:-}" ] && [ -n "${ZARA_GID:-}" ]; then
        chown -R "$ZARA_UID:$ZARA_GID" "$(dist_dir)" 2>/dev/null || true
    fi
}

log_artifact() {
    local artifact="$1"
    echo "== built: $(basename "$artifact")"
    if [ -d "$artifact" ]; then
        du -sh "$artifact"
    else
        sha256sum "$artifact"
    fi
}
