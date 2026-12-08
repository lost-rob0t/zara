#!/usr/bin/env bash
# Boot a headless Android emulator for the CI acceptance gates.
#
# Runner-neutral replacement for reactivecircus/android-emulator-runner@v2
# (not mirrored on data.forgejo.org; GitHub's runner cannot resolve the
# https:// pin). Reproduces the action's contract for this repository's
# two usages: api-level 35, google_apis, x86_64, pixel_6 profile, with
# animations disabled and a boot-complete wait before the payload runs.
# The caller runs its payload after this script returns and tears the
# emulator down with `adb -s <serial> emu kill`.
set -euo pipefail

API_LEVEL=35
TARGET=google_apis
ARCH=x86_64
PROFILE=pixel_6
AVD_NAME=zara-ci
SERIAL=emulator-5554
IMAGE="system-images;${API_LEVEL};${TARGET};${ARCH}"

sdk_root="${ANDROID_SDK_ROOT:-${ANDROID_HOME:?ANDROID SDK root is unavailable}}"
sdkmanager="$sdk_root/cmdline-tools/latest/bin/sdkmanager"
avdmanager="$sdk_root/cmdline-tools/latest/bin/avdmanager"
emulator_bin="$sdk_root/emulator/emulator"
for tool in "$sdkmanager" "$avdmanager" "$emulator_bin"; do
  test -x "$tool" || { echo "required Android tool is unavailable: $tool" >&2; exit 1; }
done
export PATH="$sdk_root/platform-tools:$sdk_root/emulator:$PATH"
command -v adb >/dev/null 2>&1 || { echo "adb is unavailable" >&2; exit 1; }

yes | "$sdkmanager" --sdk_root="$sdk_root" --licenses >/dev/null 2>&1 || true
"$sdkmanager" --sdk_root="$sdk_root" --install "$IMAGE" --channel=0

echo no | "$avdmanager" create avd \
  --name "$AVD_NAME" \
  --package "$IMAGE" \
  --device "$PROFILE" \
  --force

"$emulator_bin" \
  -avd "$AVD_NAME" \
  -no-window \
  -no-audio \
  -no-boot-anim \
  -no-snapshot \
  -camera-back none \
  -camera-front none \
  -gpu swiftshader_indirect &
emulator_pid=$!

adb -s "$SERIAL" wait-for-device
# Cold emulator readiness can take minutes on software rendering; the
# bounded loop mirrors the repo's seq-based readiness budgets.
booted=""
for attempt in $(seq 1 720); do
  if [[ "$(adb -s "$SERIAL" shell getprop sys.boot_completed 2>/dev/null | tr -d '\r')" == "1" ]]; then
    booted=yes
    break
  fi
  kill -0 "$emulator_pid" 2>/dev/null || {
    echo "emulator process exited before boot completed" >&2
    exit 1
  }
  sleep 5
done
[[ -n "$booted" ]] || { echo "emulator did not report boot completion in time" >&2; exit 1; }

adb -s "$SERIAL" shell settings put global window_animation_scale 0
adb -s "$SERIAL" shell settings put global transition_animation_scale 0
adb -s "$SERIAL" shell settings put global animator_duration_scale 0

echo "emulator $SERIAL booted (api ${API_LEVEL}, ${TARGET}, ${ARCH}, ${PROFILE})"
