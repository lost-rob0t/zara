#!/usr/bin/env bash
# Assemble the hydra-built Android APK fleet into the mirror dist layout.
#
# Runs after scripts/test-android.sh (the full gate) inside the
# zara-android-apks derivation. DIST_OUT selects the destination root;
# the layout is the channel contract consumed by the pkgs.starintel.actor
# mirror publisher:
#
#   dist/release/  the release build type signed with the dedicated Zara
#                  release key — the stable channel and the F-Droid
#                  repository (canonical application ids, label "Zara").
#   dist/rolling/  the debug build type signed with the update-compatible
#                  debug key, built with the .debug fleet suffix — the
#                  rolling android-latest channel, installing side-by-side
#                  as "Zara Debug".
#
# Signing and installability are re-verified here against the per-channel
# certificate pins so neither dist tree can ever contain an unverified or
# cross-signed artifact.
#
# Run via: DIST_OUT=$out bash scripts/build-android-apks.sh (inside the
# android nix dev shell, after scripts/test-android.sh succeeded)
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$repo_root/android"

: "${DIST_OUT:?DIST_OUT must name the dist destination root}"
: "${ANDROID_HOME:?ANDROID_HOME must be set by the pinned Android Nix toolchain}"
: "${ZARA_SOURCE_SHA:?ZARA_SOURCE_SHA must be the exact 40-character source SHA}"
: "${ZARA_FLEET_ID_SUFFIX:?ZARA_FLEET_ID_SUFFIX must be the rolling fleet application-id suffix (e.g. .debug)}"

case "${ZARA_SOURCE_SHA}" in
  [0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]\
[0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f][0-9a-f]) ;;
  *) echo "ZARA_SOURCE_SHA must be an immutable 40-character lowercase git SHA" >&2; exit 1 ;;
esac
case "${ZARA_FLEET_ID_SUFFIX}" in
  .[a-z][a-z0-9_]*) ;;
  *) echo "ZARA_FLEET_ID_SUFFIX must be a single lowercase DNS label like .debug" >&2; exit 1 ;;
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

# Channel certificate pins (rage/566). The release key is the product
# identity; the debug key is the update-compatible rolling-channel key.
# The lost pre-mint GitHub-era key (a4d8d02c...) never ships again.
release_cert="154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8"
debug_cert="4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9"

dist="$DIST_OUT/dist"
release_dir="$dist/release"
rolling_dir="$dist/rolling"
mkdir -p "$release_dir" "$rolling_dir"

# module name -> (release APK, debug APK, published versioned name, applicationId).
# The adversary build product is a test fixture and never ships.
entries=(
  "app|app/build/outputs/apk/release/app-release.apk|app/build/outputs/apk/debug/app-debug.apk|zara-android-${version}.apk|ai.zara.app"
  "code-editor|code-editor/build/outputs/apk/release/code-editor-release.apk|code-editor/build/outputs/apk/debug/code-editor-debug.apk|zara-code-editor-${version}.apk|ai.zara.code.editor"
  "llm-serve|llm-serve/build/outputs/apk/release/llm-serve-release.apk|llm-serve/build/outputs/apk/debug/llm-serve-debug.apk|zara-llm-serve-${version}.apk|ai.zara.llmserve"
  "termux-bridge|termux-bridge/build/outputs/apk/release/termux-bridge-release.apk|termux-bridge/build/outputs/apk/debug/termux-bridge-debug.apk|zara-termux-bridge-${version}.apk|ai.zara.termux.bridge"
  "wear-app|wear-app/build/outputs/apk/release/wear-app-release.apk|wear-app/build/outputs/apk/debug/wear-app-debug.apk|zara-wear-${version}.apk|ai.zara.app"
  "wear-voice|wear-voice/build/outputs/apk/release/wear-voice-release.apk|wear-voice/build/outputs/apk/debug/wear-voice-debug.apk|zara-wear-voice-${version}.apk|ai.zara.wear.voice"
  "org-app|org-app/build/outputs/apk/release/org-app-release.apk|org-app/build/outputs/apk/debug/org-app-debug.apk|zara-org-app-${version}.apk|ai.zara.org.app"
  "org-editor|org-editor/build/outputs/apk/release/org-editor-release.apk|org-editor/build/outputs/apk/debug/org-editor-debug.apk|zara-org-editor-${version}.apk|ai.zara.org.editor"
  "org-todo|org-todo/build/outputs/apk/release/org-todo-release.apk|org-todo/build/outputs/apk/debug/org-todo-debug.apk|zara-org-todo-${version}.apk|ai.zara.org.todo"
  "org-reminder|org-reminder/build/outputs/apk/release/org-reminder-release.apk|org-reminder/build/outputs/apk/debug/org-reminder-debug.apk|zara-org-reminder-${version}.apk|ai.zara.org.reminder"
  "org-timer|org-timer/build/outputs/apk/release/org-timer-release.apk|org-timer/build/outputs/apk/debug/org-timer-debug.apk|zara-org-timer-${version}.apk|ai.zara.org.timer"
  "org-roam|org-roam/build/outputs/apk/release/org-roam-release.apk|org-roam/build/outputs/apk/debug/org-roam-debug.apk|zara-org-roam-${version}.apk|ai.zara.org.roam"
  "org-graph|org-graph/build/outputs/apk/release/org-graph-release.apk|org-graph/build/outputs/apk/debug/org-graph-debug.apk|zara-org-graph-${version}.apk|ai.zara.org.graph"
  "org-home|org-home/build/outputs/apk/release/org-home-release.apk|org-home/build/outputs/apk/debug/org-home-debug.apk|zara-org-home-${version}.apk|ai.zara.org.home"
)

verify_signer() {
  local apk="$1" expected="$2" channel="$3"
  local actual
  actual="$("$apksigner" verify --print-certs "$apk" | sed -nE 's/^Signer #1 certificate SHA-256 digest: ([0-9a-f]+)$/\1/p')"
  if [[ "$actual" != "$expected" ]]; then
    echo "$(basename "$apk") signer does not match the $channel channel key" >&2
    exit 1
  fi
}

verify_badging() {
  local apk="$1" expected="$2"
  local actual
  actual="$("$aapt2" dump badging "$apk" | sed -nE "s/^package: name='([^']+)'.*/\1/p")"
  if [[ "$actual" != "$expected" ]]; then
    echo "$(basename "$apk") badging package $actual does not match $expected" >&2
    exit 1
  fi
}

verify_zipalign() {
  local apk="$1"
  if ! "$zipalign" -c -P 16 4 "$apk" >/dev/null; then
    echo "$(basename "$apk") is not 16 KiB-page zipaligned" >&2
    exit 1
  fi
}

write_sidecars() {
  local apk="$1" channel="$2" signing="$3" application_id="$4"
  local sha256
  sha256="$(sha256sum "$apk" | awk '{print $1}')"
  printf '%s  %s\n' "$sha256" "$(basename "$apk")" > "${apk}.sha256"
  {
    echo "schema=1"
    echo "channel=$channel"
    echo "signing=$signing"
    echo "source_sha=${ZARA_SOURCE_SHA}"
    echo "version_name=${version}"
    echo "version_code=${version_code}"
    echo "application_id=${application_id}"
    echo "apk=$(basename "$apk")"
    echo "apk_sha256=${sha256}"
  } > "${apk}.manifest.txt"
}

release_assets=""
rolling_assets=""
for entry in "${entries[@]}"; do
  IFS='|' read -r module release_apk debug_apk apk_name application_id <<<"$entry"

  release_source="$repo_root/android/$release_apk"
  test -f "$release_source" || { echo "missing release fleet APK for $module: $release_apk" >&2; exit 1; }
  published="$release_dir/$apk_name"
  cp "$release_source" "$published"
  verify_signer "$published" "$release_cert" "release"
  verify_badging "$published" "$application_id"
  verify_zipalign "$published"
  write_sidecars "$published" "versioned" "release" "$application_id"
  release_assets+="$apk_name "

  rolling_source="$repo_root/android/$debug_apk"
  test -f "$rolling_source" || { echo "missing rolling fleet APK for $module: $debug_apk" >&2; exit 1; }
  if [[ "$apk_name" == zara-android-* ]]; then
    rolling_name="zara-latest.apk"
  else
    rolling_name="${apk_name/-${version}.apk/-latest.apk}"
  fi
  rolling_published="$rolling_dir/$rolling_name"
  cp "$rolling_source" "$rolling_published"
  verify_signer "$rolling_published" "$debug_cert" "debug"
  verify_badging "$rolling_published" "${application_id}${ZARA_FLEET_ID_SUFFIX}"
  verify_zipalign "$rolling_published"
  write_sidecars "$rolling_published" "rolling" "debug" "${application_id}${ZARA_FLEET_ID_SUFFIX}"
  rolling_assets+="$rolling_name "
done

release_assets="${release_assets% }"
rolling_assets="${rolling_assets% }"

{
  echo "schema=1"
  echo "source_sha=${ZARA_SOURCE_SHA}"
  echo "version_name=${version}"
  echo "version_code=${version_code}"
  echo "signer_release=${release_cert}"
  echo "signer_rolling=${debug_cert}"
  echo "assets=${release_assets}"
  echo "rolling_assets=${rolling_assets}"
} > "$dist/bundle.manifest.txt"

# Hydra build products for the web UI: every dist file surfaces as a
# downloadable product on the build page.
mkdir -p "$DIST_OUT/nix-support"
: > "$DIST_OUT/nix-support/hydra-build-products"
find "$dist" -type f -print | while read -r file; do
  echo "file binary-dist ${file#"$DIST_OUT"}" >> "$DIST_OUT/nix-support/hydra-build-products"
done

echo "zara-android-apks dist ready: release(${release_assets}) rolling(${rolling_assets})."
