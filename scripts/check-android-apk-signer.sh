#!/usr/bin/env bash
set -euo pipefail

apk="${1:?APK path is required}"
: "${ANDROID_HOME:?ANDROID_HOME must be set by the Android dev shell}"
signer="$ANDROID_HOME/build-tools/36.0.0/apksigner"
# The update-compatible Zara debug key minted 2026-12-01 (Forgejo Actions
# secret ZARA_ANDROID_DEBUG_KEYSTORE_B64 and the operator copy at
# ~/.config/starinfra/zara/zara-android-debug.keystore agree on this
# certificate). The pre-mint GitHub-era key (a4d8d02c...) is lost.
expected_cert="4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9"
actual_cert="$("$signer" verify --print-certs "$apk" | sed -nE 's/^Signer #1 certificate SHA-256 digest: ([0-9a-f]+)$/\1/p')"

if [[ "$actual_cert" != "$expected_cert" ]]; then
  echo "Android APK signing certificate does not match the update key." >&2
  exit 1
fi

echo "Android APK signer matches the installed Zara debug app."
