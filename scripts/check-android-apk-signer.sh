#!/usr/bin/env bash
set -euo pipefail

channel="${1:?Usage: check-android-apk-signer.sh <release|debug> <apk path>}"
apk="${2:?APK path is required}"
: "${ANDROID_HOME:?ANDROID_HOME must be set by the Android dev shell}"
signer="$ANDROID_HOME/build-tools/36.0.0/apksigner"

# One distribution identity (rage/566, unified by #639 operator decision
# 2026-12-16): the dedicated long-lived Zara release key signs both the
# stable/F-Droid release fleet and the rolling android-latest debug
# fleet. The retired debug key (4dd2af2a...) and the lost pre-mint
# GitHub-era key (a4d8d02c...) must never come back as a pin.
case "$channel" in
  release|debug) expected_cert="154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8" ;;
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
