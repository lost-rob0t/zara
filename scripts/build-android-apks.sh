#!/usr/bin/env bash
# Assemble the hydra-built Android APK fleet into the mirror dist layout.
#
# Runs after scripts/test-android.sh (the full gate) inside the
# zara-android-apks derivation. DIST_OUT selects the destination root;
# the layout is the channel contract consumed by the pkgs.starintel.actor
# mirror publisher: versioned APK names, one SHA-256 sidecar and one
# provenance manifest per APK. Signing and installability are re-verified
# here so the dist tree can never contain an unverified artifact.
#
# Run via: DIST_OUT=$out bash scripts/build-android-apks.sh (inside the
# android nix dev shell, after scripts/test-android.sh succeeded)
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$repo_root/android"

: "${DIST_OUT:?DIST_OUT must name the dist destination root}"
: "${ANDROID_HOME:?ANDROID_HOME must be set by the pinned Android Nix toolchain}"
: "${ZARA_SOURCE_SHA:?ZARA_SOURCE_SHA must be the exact 40-character source SHA}"

case "${ZARA_SOURCE_SHA}" in
  [0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]) ;;
  *) echo "ZARA_SOURCE_SHA must be an immutable 40-character lowercase git SHA" >&2; exit 1 ;;
esac

version="$(sed -n 's/^zara.version=//p' "$repo_root/version.properties")"
version_code="$(sed -n 's/^android.versionCode=//p' "$repo_root/version.properties")"
[[ -n "$version" && -n "$version_code" ]] || {
  echo "version.properties is missing zara.version or android.versionCode" >&2
  exit 1
}

apksigner="$ANDROID_HOME/build-tools/36.0.0/apksigner"
zipalign="$ANDROID_HOME/build-tools/36.0.0/zipalign"
aapt2="$ANDROID_HOME/build-tools/36.0.0/aapt2"

dist="$DIST_OUT/dist"
mkdir -p "$dist"

# module name -> (build output APK, published name, applicationId).
# The adversary build product is a test fixture and never ships.
entries=(
  "app|app/build/outputs/apk/debug/app-debug.apk|zara-android-${version}.apk|ai.zara.app"
  "code-editor|code-editor/build/outputs/apk/debug/code-editor-debug.apk|zara-code-editor-${version}.apk|ai.zara.code.editor"
  "llm-serve|llm-serve/build/outputs/apk/debug/llm-serve-debug.apk|zara-llm-serve-${version}.apk|ai.zara.llmserve"
  "termux-bridge|termux-bridge/build/outputs/apk/debug/termux-bridge-debug.apk|zara-termux-bridge-${version}.apk|ai.zara.termux.bridge"
  "wear-app|wear-app/build/outputs/apk/debug/wear-app-debug.apk|zara-wear-${version}.apk|ai.zara.app"
  "wear-voice|wear-voice/build/outputs/apk/debug/wear-voice-debug.apk|zara-wear-voice-${version}.apk|ai.zara.wear.voice"
  "org-app|org-app/build/outputs/apk/debug/org-app-debug.apk|zara-org-app-${version}.apk|ai.zara.org.app"
  "org-editor|org-editor/build/outputs/apk/debug/org-editor-debug.apk|zara-org-editor-${version}.apk|ai.zara.org.editor"
  "org-todo|org-todo/build/outputs/apk/debug/org-todo-debug.apk|zara-org-todo-${version}.apk|ai.zara.org.todo"
  "org-reminder|org-reminder/build/outputs/apk/debug/org-reminder-debug.apk|zara-org-reminder-${version}.apk|ai.zara.org.reminder"
  "org-timer|org-timer/build/outputs/apk/debug/org-timer-debug.apk|zara-org-timer-${version}.apk|ai.zara.org.timer"
  "org-roam|org-roam/build/outputs/apk/debug/org-roam-debug.apk|zara-org-roam-${version}.apk|ai.zara.org.roam"
  "org-graph|org-graph/build/outputs/apk/debug/org-graph-debug.apk|zara-org-graph-${version}.apk|ai.zara.org.graph"
  "org-home|org-home/build/outputs/apk/debug/org-home-debug.apk|zara-org-home-${version}.apk|ai.zara.org.home"
)

asset_list=""
for entry in "${entries[@]}"; do
  IFS='|' read -r module source apk_name application_id <<<"$entry"
  apk_path="$repo_root/android/$source"
  test -f "$apk_path" || { echo "missing gate APK for $module: $source" >&2; exit 1; }

  published="$dist/$apk_name"
  cp "$apk_path" "$published"

  signer="$("$apksigner" verify --print-certs "$published" | sed -nE 's/^Signer #1 certificate SHA-256 digest: ([0-9a-f]+)$/\1/p')"
  if [[ "$signer" != "4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9" ]]; then
    echo "$apk_name signer does not match the update-compatible Zara key" >&2
    exit 1
  fi

  badging_package="$("$aapt2" dump badging "$published" | sed -nE "s/^package: name='([^']+)'.*/\1/p")"
  if [[ "$badging_package" != "$application_id" ]]; then
    echo "$apk_name badging package $badging_package does not match $application_id" >&2
    exit 1
  fi

  if ! "$zipalign" -c -P 16 4 "$published" >/dev/null; then
    echo "$apk_name is not 16 KiB-page zipaligned" >&2
    exit 1
  fi

  sha256="$(sha256sum "$published" | awk '{print $1}')"
  printf '%s  %s\n' "$sha256" "$apk_name" > "${published}.sha256"
  {
    echo "schema=1"
    echo "channel=versioned"
    echo "source_sha=${ZARA_SOURCE_SHA}"
    echo "version_name=${version}"
    echo "version_code=${version_code}"
    echo "module=${module}"
    echo "application_id=${application_id}"
    echo "apk=${apk_name}"
    echo "apk_sha256=${sha256}"
  } > "${published}.manifest.txt"

  asset_list+="${apk_name} "
done

printf '%s' "${asset_list% }" > "$dist/ASSETS"
{
  echo "schema=1"
  echo "channel=versioned"
  echo "source_sha=${ZARA_SOURCE_SHA}"
  echo "version_name=${version}"
  echo "version_code=${version_code}"
  echo "assets=${asset_list% }"
} > "$dist/bundle.manifest.txt"

# Hydra build products for the web UI: every dist file surfaces as a
# downloadable product on the build page.
mkdir -p "$DIST_OUT/nix-support"
: > "$DIST_OUT/nix-support/hydra-build-products"
find "$dist" -type f -print | while read -r file; do
  echo "file binary-dist ${file#"$DIST_OUT"}" >> "$DIST_OUT/nix-support/hydra-build-products"
done

echo "zara-android-apks dist ready: $dist (${asset_list% })."
