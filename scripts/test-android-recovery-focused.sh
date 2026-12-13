#!/usr/bin/env bash
# Recovery acceptance driver (focused): same-session second turn, faked tool
# calls, and the second chat thread against the recovery fixture on emulator-5554.
set -euo pipefail
repo_root="$(cd "$(dirname "$0")/.." && pwd)"
serial="emulator-5554"
evidence="$repo_root/android/app/build/reports/device"
mkdir -p "$evidence"
rm -f "$evidence"/recovery-*.png "$evidence"/recovery-manifest-focused.json
adb -s "$serial" shell settings put secure autofill_service none
adb -s "$serial" shell svc power stayon true
adb -s "$serial" shell cmd statusbar collapse
adb -s "$serial" shell input keyevent KEYCODE_WAKEUP
adb -s "$serial" shell wm dismiss-keyguard
adb -s "$serial" shell cmd statusbar collapse
adb -s "$serial" uninstall ai.zara.app >/dev/null 2>&1 || true
adb -s "$serial" install -r "$repo_root/android/app/build/outputs/apk/debug/app-debug.apk" >/dev/null

# ---- Phase 4: recovery acceptance
recovery_dir="$(mktemp -d /tmp/opencode/recovery-acc-XXXXXX)"
recovery_fixture="$recovery_dir/fixture.env"
recovery_log="$recovery_dir/server.log"
nix develop -c env PYTHONPATH="$repo_root" python3 "$repo_root/android/integration/remote_recovery_fixture.py" \
  --fixture-file "$recovery_fixture" </dev/null >"$recovery_log" 2>&1 &
recovery_pid=$!
until [[ -f "$recovery_fixture" ]] && grep -qx 'READY' "$recovery_log"; do
  kill -0 "$recovery_pid" 2>/dev/null || { cat "$recovery_log"; exit 1; }
  sleep 0.1
done
chmod 600 "$recovery_fixture"
recovery_endpoint="$(sed -n 's/^endpoint=//p' "$recovery_fixture")"
recovery_port="${recovery_endpoint##*:}"
adb -s "$serial" reverse "tcp:$recovery_port" "tcp:$recovery_port"

cleanup_recovery() {
  status=$?
  [[ -f "$recovery_log" ]] && cp "$recovery_log" "$evidence/remote-recovery-fixture.log" || true
  adb -s "$serial" reverse --remove "tcp:$recovery_port" >/dev/null 2>&1 || true
  kill "${recovery_pid:-0}" 2>/dev/null || true
  rm -rf "$recovery_dir"
  exit "$status"
}
trap cleanup_recovery EXIT

nix develop -c env PYTHONPATH="$repo_root/android/integration:$repo_root" \
  python3 - "$serial" "$recovery_fixture" "$evidence" <<'PY'
import json, sys
from pathlib import Path
sys.path.insert(0, "android/integration")
from device_acceptance import Device
import device_remote_recovery_acceptance as recovery

serial, fixture_file, output = sys.argv[1], sys.argv[2], sys.argv[3]
device = Device(serial, Path(output))
fixture = recovery.read_fixture(Path(fixture_file))

evidence: dict[str, object] = {}
evidence.update(recovery.connect_recovery_fixture(device, fixture))

recovery.send_chat_turn(device, "recovery device ping", "stock server response")
evidence["first_text_turn"] = True
recovery.assert_footer_truth(device, "REMOTE")
recovery.assert_tool_activity_rendered(device)
evidence["tool_calls_rendered"] = True
device.capture("recovery-tool-activity")
try:
    device.reveal("Fork conversation")
except AssertionError as error:
    raise AssertionError("Captured hierarchy predates the fork-button UI (stale evidence)") from error

recovery.send_chat_turn(device, "second ping same session", "stock server response")
evidence["second_text_turn_same_session"] = True
recovery.assert_footer_truth(device, "REMOTE")
device.capture("recovery-text-turn")

recovery.arm_fixture(fixture, "SERVER_FAIL")
recovery.new_chat_from_drawer(device)
recovery.send_chat_turn(device, "trigger server fail", "ASSISTANT ERROR")
recovery.assert_server_fail_typed_failure(device)
evidence["server_fail_typed_failure"] = True
device.capture("recovery-server-fail")

recovery.new_chat_from_drawer(device)
recovery.send_chat_turn(device, "second thread ping", "stock server response")
recovery.assert_user_message_above_assistant(device, "second thread ping")
evidence["second_thread_turn_completed"] = True
evidence["user_message_above_assistant"] = True
device.capture("recovery-second-thread")

recovery.select_conversation_from_drawer(device, "recovery device ping")
recovery.assert_first_thread_history_intact(device)
evidence["first_thread_history_intact"] = True

print("recovery evidence:", evidence)
Path(output, "recovery-manifest-focused.json").write_text(
    json.dumps({"scope": "focused-second-turn-tool-threads", "serial": serial,
                "screenshots": device.screenshots, **evidence}, indent=2) + "\n",
    encoding="utf-8",
)
PY

kill "$recovery_pid" 2>/dev/null || true
wait "$recovery_pid" 2>/dev/null || true
adb -s "$serial" reverse --remove "tcp:$recovery_port" >/dev/null 2>&1 || true
echo "recovery-focused: done"
