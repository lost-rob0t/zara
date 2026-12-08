#!/usr/bin/env bash
# Runner-neutral Nix installation for the dual-host CI gate.
#
# Port of cachix/install-nix-action@v31 semantics (its install-nix.sh is
# GPL-3.0 and is not mirrored on data.forgejo.org, while GitHub's runner
# cannot resolve the https:// pin at all). Both hosts therefore run this
# plain script instead of the action:
#   - daemon install when systemd is present (GitHub VM runners);
#   - single-user install otherwise (Forgejo containers), matching the
#     action's build-users-group workaround;
#   - identical nix.conf defaults, retry loop, and PATH exports, so
#     downstream `nix develop` steps see the same environment the action
#     provided.
set -euo pipefail

if nix_path="$(type -p nix)"; then
  echo "Nix is already installed at ${nix_path}"
  exit 0
fi

workdir="$(mktemp -d)"
trap 'rm -rf "$workdir"' EXIT

add_config() {
  echo "$1" >> "$workdir/nix.conf"
}

add_config "show-trace = true"
add_config "max-jobs = auto"
add_config "experimental-features = nix-command flakes"
add_config "always-allow-substitutes = true"
if [[ -n "${GITHUB_TOKEN:-}" && "${GITHUB_SERVER_URL:-}" == "https://github.com" ]]; then
  add_config "access-tokens = github.com=${GITHUB_TOKEN}"
fi

if [[ -e /run/systemd/system ]]; then
  use_daemon=true
else
  use_daemon=false
  add_config "build-users-group ="
  privileged() {
    if command -v sudo >/dev/null 2>&1; then
      sudo "$@"
    else
      "$@"
    fi
  }
  privileged mkdir -p /etc/nix
  privileged chmod 0755 /etc/nix
  privileged cp "$workdir/nix.conf" /etc/nix/nix.conf
  # Hardened runner images need the standard build group to exist with
  # the invoking user as a member even for a single-user install
  # (verified container recipe); harmless when it is already provisioned.
  run_user="${USER:-$(id -un)}"
  if command -v groupadd >/dev/null 2>&1; then
    privileged groupadd --system nixbld 2>/dev/null || true
  fi
  if command -v gpasswd >/dev/null 2>&1; then
    privileged gpasswd -a "$run_user" nixbld 2>/dev/null || true
  fi
fi

installer_options=(--no-channel-add --nix-extra-conf-file "$workdir/nix.conf")
if [[ "$use_daemon" == true ]]; then
  installer_options+=(--daemon --daemon-user-count "$(( $(nproc) * 2 ))")
fi

curl_retries=5
nix_version=2.35.6
base_url="https://releases.nixos.org/nix/nix-${nix_version}"

fetch_with_retries() {
  local url="$1" output="$2" retries=$curl_retries
  while ! curl -sS --fail -L "$url" --output "$output"; do
    sleep 1
    retries=$((retries - 1))
    if [[ $retries -le 0 ]]; then
      echo "download failed after retries: $url" >&2
      exit 1
    fi
  done
}

fetch_with_retries "${base_url}/install" "$workdir/install"
fetch_with_retries "${base_url}/install.sha256" "$workdir/install.sha256"

# releases.nixos.org publishes a bare digest; rebuild the standard
# checksum line and verify before the first execution.
expected_digest="$(cut -d' ' -f1 < "$workdir/install.sha256")"
if ! (cd "$workdir" && printf '%s  install\n' "$expected_digest" | sha256sum -c -); then
  echo "nix installer checksum verification failed for ${nix_version}" >&2
  exit 1
fi

sh "$workdir/install" "${installer_options[@]}"

if [[ -z "${TMPDIR:-}" && -n "${RUNNER_TEMP:-}" ]]; then
  echo "TMPDIR=${RUNNER_TEMP}" >> "$GITHUB_ENV"
fi

nix_link="${HOME}/.nix-profile"
echo "NIX_PROFILES=/nix/var/nix/profiles/default ${nix_link}" >> "$GITHUB_ENV"
if [[ -z "${NIX_SSL_CERT_FILE:-}" ]]; then
  if [[ -e "/etc/ssl/certs/ca-certificates.crt" ]]; then
    echo "NIX_SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt" >> "$GITHUB_ENV"
  fi
fi
if [[ "$use_daemon" == true ]]; then
  echo "/nix/var/nix/profiles/default/bin" >> "$GITHUB_PATH"
fi
echo "${nix_link}/bin" >> "$GITHUB_PATH"
