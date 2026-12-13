#!/usr/bin/env bash
# Emulator acceptance driver for worktree fix/android-second-turn-terminal.
# Drives the stock-server remote interop turn (the remote section of
# device_remote_acceptance.exercise_remote_connection) against the real stock
# ZaraServer fixture on emulator-5554. The local-symbolic turns upstream of it
# hang on this emulator's runtime (reported separately); everything here is
# real device + real fixture + faked data.
set -euo pipefail
repo_root="$(cd "$(dirname "$0")/.." && pwd)"
serial="emulator-5554"
evidence="$repo_root/android/app/build/reports/device"
mkdir -p "$evidence"
rm -f "$evidence"/*.png "$evidence"/*-manifest.json "$evidence"/screenshot-evidence.json
# Deterministic input: the emulator's autofill overlay can intercept composer
# typing/taps mid-flow on this reserved test device.
adb -s "$serial" shell settings put secure autofill_service none
printf 'source_sha=%s\nserial=%s\nscope=remote-turn-acceptance\n' \
  "$source_sha" "$serial" > "$evidence/run-context.txt"

interop_dir="$(mktemp -d /tmp/opencode/stock-interop-XXXXXX)"
interop_fixture="$interop_dir/fixture.env"
interop_log="$interop_dir/server.log"
fifo="$interop_dir/control.fifo"
mkfifo "$fifo"
exec 9<>"$fifo"
cleanup() {
  status=$?
  [[ -f "$interop_log" ]] && cp "$interop_log" "$evidence/remote-stock-server.log" || true
  [[ -n "${stock_pid:-}" ]] && kill "$stock_pid" 2>/dev/null || true
  exec 9>&- || true
  exec 9<&- || true
  rm -rf "$interop_dir"
  exit "$status"
}
trap cleanup EXIT

nix develop -c env PYTHONPATH="$repo_root" python3 "$repo_root/android/integration/stock_zara_server_fixture.py" \
  --fixture-file "$interop_fixture" <&9 >"$interop_log" 2>&1 &
stock_pid=$!
until [[ -f "$interop_fixture" ]] && grep -qx 'READY' "$interop_log"; do
  kill -0 "$stock_pid" 2>/dev/null || { cat "$interop_log"; exit 1; }
  sleep 0.1
done
endpoint="$(sed -n 's/^endpoint=//p' "$interop_fixture")"
port="${endpoint##*:}"
adb -s "$serial" reverse "tcp:$port" "tcp:$port"

nix develop -c env PYTHONPATH="$repo_root/android/integration:$repo_root" \
  python3 - "$serial" "$interop_fixture" "$evidence" <<'PY'
import sys
from pathlib import Path
sys.path.insert(0, "android/integration")
from device_acceptance import Device
import device_remote_acceptance as remote

serial, fixture_file, output = sys.argv[1], sys.argv[2], sys.argv[3]
device = Device(serial, Path(output))
fixture = remote.read_fixture(Path(fixture_file))
port = remote.endpoint_port(fixture["endpoint"])
android_endpoint = f"tcp://127.0.0.1:{port}"
device.adb("shell", "pm", "clear", remote.APP_PACKAGE)
device.start()
try:
    evidence = remote.exercise_remote_turn(device, fixture, android_endpoint)
except BaseException as error:
    try:
        device.capture("remote-focused-failure")
    except Exception:
        pass
    raise
print("remote evidence:", evidence)
PY

adb -s "$serial" reverse --remove "tcp:$port" >/dev/null 2>&1 || true
printf 'STOP\n' >&9 || true
kill "$stock_pid" 2>/dev/null || true
wait "$stock_pid" 2>/dev/null || true
echo "stock-remote-interop: done"

# ---- Phase 4: recovery acceptance (focused: same-session second turn, faked
# tool calls, second chat thread) against the recovery fixture ---------------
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

recovery.send_chat_turn(device, "second ping same session", "stock server response")
evidence["second_text_turn_same_session"] = True
recovery.assert_footer_truth(device, "REMOTE")
device.capture("recovery-text-turn")

recovery.new_chat_from_drawer(device)
recovery.send_chat_turn(device, "second thread ping", "stock server response")
evidence["second_thread_turn_completed"] = True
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
