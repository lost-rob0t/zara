#!/usr/bin/env bash
set -euo pipefail

channel="${1:?Usage: check-android-apk-signer.sh <release|debug> <apk path>}"
apk="${2:?APK path is required}"
: "${ANDROID_HOME:?ANDROID_HOME must be set by the Android dev shell}"
signer="$ANDROID_HOME/build-tools/36.0.0/apksigner"

# Two distribution identities (rage/566): the release channel is signed with
# the dedicated long-lived Zara release key; the rolling android-latest
# channel is signed with the update-compatible debug key minted 2026-12-01
# (Forgejo secret ZARA_ANDROID_DEBUG_KEYSTORE_B64 and the operator copy at
# ~/.config/starinfra/zara/zara-android-debug.keystore). The pre-mint
# GitHub-era key (a4d8d02c...) is lost and must never come back as a pin.
case "$channel" in
  release) expected_cert="154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8" ;;
  debug)   expected_cert="4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9" ;;
  *)
    echo "Unknown signing channel: $channel (expected release or debug)" >&2
    exit 1
    ;;
esac

actual_cert="$("$signer" verify --print-certs "$apk" | sed -nE 's/^Signer #1 certificate SHA-256 digest: ([0-9a-f]+)$/\1/p')"

if [[ "$actual_cert" != "$expected_cert" ]]; then
  echo "Android APK signing certificate does not match the $channel channel key." >&2
  exit 1
fi

echo "Android APK signer matches the $channel channel key."
