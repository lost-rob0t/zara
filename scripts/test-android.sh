#!/usr/bin/env bash
# Zara Android/Wear gate: semantic parity + JVM tests + stock secure-server interop + pinned native build + phone/Code/Termux bridge/Org/Wear debug APKs + secret inspection.
# Run via: nix develop ./android -c bash scripts/test-android.sh
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$repo_root/android"

: "${ANDROID_HOME:?ANDROID_HOME must be set by the nix android dev shell}"
: "${ANDROID_NDK_ROOT:?ANDROID_NDK_ROOT must be set by the pinned Android Nix toolchain}"
: "${ZARA_TREALLA_SOURCE_DIR:?ZARA_TREALLA_SOURCE_DIR must be set by the pinned Android Nix toolchain}"

bash "$repo_root/scripts/test-pair-android-qr.sh"
bash "$repo_root/scripts/test-android-semantic-parity.sh"

export ZARA_TREALLA_LIBRARY_ROOT="$PWD/app/build/trealla"
bash ./build-trealla.sh

# The adversary key is an ephemeral CI fixture, never a product signing secret.
# Its only purpose is to prove Android's signature-level LOCAL_AI boundary rejects
# a differently signed package while the normal app + llm-serve lineage matches.
adversary_key_dir="$(mktemp -d)"
adversary_keystore="$adversary_key_dir/adversary.keystore"
cleanup_adversary_key() {
  rm -rf "$adversary_key_dir"
}
trap cleanup_adversary_key EXIT

# Stock-server fixtures normally run through the root flake devshell
# (``nix develop``). Hydra builds the gate as a derivation and cannot nest
# nix, so callers building under hydra pass the interpreter directly via
# ZARA_ANDROID_PYTHON; the devshell path stays the default.
run_fixture_python() {
  if [[ -n "${ZARA_ANDROID_PYTHON:-}" ]]; then
    env PYTHONPATH="$repo_root${PYTHONPATH:+:$PYTHONPATH}" "$ZARA_ANDROID_PYTHON" "$@"
  else
    nix develop "$repo_root" -c env PYTHONPATH="$repo_root${PYTHONPATH:+:$PYTHONPATH}" python3 "$@"
  fi
}

keytool -genkeypair -noprompt \
  -keystore "$adversary_keystore" \
  -storepass android \
  -keypass android \
  -alias adversary \
  -dname "CN=Zara Local AI Adversary,O=Zara Test,C=US" \
  -keyalg RSA \
  -keysize 2048 \
  -validity 1 >/dev/null 2>&1
chmod 600 "$adversary_keystore"
export ZARA_ANDROID_ADVERSARY_KEYSTORE="$adversary_keystore"

gradle_log="$(mktemp)"
# Phases A0-A7 build every APK before a single fixture exists, one
# single-use daemon each. The runner's job container has a hard 2 GiB
# cgroup (measured by run 479: memory.max 2147483648 with memory.peak
# at the wall) and the failure reports for runs 435-572 share one kill
# signature: the gradle daemon dies at :org-core:compileDebugKotlin with
# memory.peak at the wall, in every daemon-heap era (1536m, 2g, 1g).
# Run 572's full job log shows the exported -Xmx1g reaching the daemon,
# which disproved heap sizing as the binding constraint; a local 2 GiB
# cgroup repro then attributed the real composition: the
# `-Dkotlin.compiler.execution.strategy=in-process` flag in GRADLE_OPTS
# never reaches the Kotlin Gradle plugin (it reads gradle.properties,
# not client system properties), so an UNBOUNDED Kotlin compile daemon
# (gradle.properties kotlin.daemon.jvmargs=-Xmx1536m) spawned beside the
# gradle daemon and crossed the cgroup at the first Kotlin compile.
# Kotlin compiles in-process via gradle.properties ever since. Runs
# 635/638 (#383) then died at :llm-serve:packageDebug — with
# memory.peak 2153619456 against the hard 2147483648 ceiling: the
# single-invocation assemble phase that the footprint milestone had
# measured at 1.5G warm touches the wall when a cold runner executes
# it (a local MemoryMax=2G repro of the honest gate flow peaks at
# 2147495936, at the wall). No heap cap fixes that phase (768m and 1g
# caps both die at the wall; the peak is allocation churn, not
# live-set), so the fleet is cut into one daemon per sub-fleet, each
# sized to its measured peak: resident memory scales with the work
# executed in a daemon, and every daemon exits before the next starts.
# Measured peaks inside the MemoryMax=2G scope, cold caches:
# A0 compile 1656-1797 MiB at 1g (the range across cold passes), A1 :app
# 1547 MiB, A2 code+termux 1149 MiB,
# A3/A4 org fleet halves 1743/1708 MiB, A5 wear 1458 MiB, A6 llm-serve
# debug 1165 MiB, A7 llm-serve adversary 912 MiB. Every daemon runs
# A7 llm-serve adversary 912 MiB. Every assemble daemon runs SerialGC
# with heap-shrink ratios (assemble memory is churn, and the ratios
# release the committed heap between tasks) and one worker so two
# build tasks never run concurrently. A0 keeps the shipped 1g plain
# pin: on CI the ephemeral gradle home recompiles every Kotlin DSL
# build script inside the FIRST daemon (A0), and that compilation
# churn pushes a 768m A0 through the wall (a fresh-GRADLE_USER_HOME
# repro of exactly this gate dies there; 1g is the pin that always
# passed cold CI).
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx1g -XX:+UseSerialGC' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:compileDebugKotlin \
  :shared-ui:compileDebugKotlin \
  :editor-core:compileDebugKotlin \
  :code-editor:compileDebugKotlin \
  :termux-bridge:compileDebugKotlin \
  :llm-serve:compileDebugKotlin \
  :org-core:compileDebugKotlin \
  :org-storage:compileDebugKotlin \
  :org-sync-core:compileDebugKotlin \
  :org-surfaces:compileDebugKotlin \
  :org-app:compileDebugKotlin \
  :org-editor:compileDebugKotlin \
  :org-todo:compileDebugKotlin \
  :org-reminder:compileDebugKotlin \
  :org-timer:compileDebugKotlin \
  :org-roam:compileDebugKotlin \
  :org-graph:compileDebugKotlin \
  :org-home:compileDebugKotlin \
  :wear-app:compileDebugKotlin \
  :wear-voice:compileDebugKotlin 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android fleet Kotlin compile gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A1: the phone app alone — its mergeExtDexDebug D8 merge needs
# more than a 512m heap, and packaging the biggest APK beside anything
# else pushes the daemon back to the wall.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android phone APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A2: the code editor and termux bridge APKs.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :code-editor:assembleDebug \
  :termux-bridge:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android code/termux APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A3: the first half of the org fleet. Eight org APKs in one
# daemon touch the 2 GiB wall even at a 512m cap; four per daemon
# peak at 1743 MiB measured.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :org-app:assembleDebug \
  :org-editor:assembleDebug \
  :org-todo:assembleDebug \
  :org-reminder:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android org fleet APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A4: the second half of the org fleet.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :org-timer:assembleDebug \
  :org-roam:assembleDebug \
  :org-graph:assembleDebug \
  :org-home:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android org fleet APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A5: the two wear APKs.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :wear-app:assembleDebug \
  :wear-voice:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android/wear APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A6: the llm-serve debug APK — packaging it beside any fleet
# churn is what grazed the 2 GiB wall on runs 635/638 (#383).
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :llm-serve:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android llm-serve APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase A7: the llm-serve adversary probe APK, in its own daemon like
# its debug sibling.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :llm-serve:assembleAdversary 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android llm-serve adversary APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase B1 runs every module's unit tests fixture-free: without the
# fixture env vars the two :app interop classes self-skip via
# assumeTrue and run for real in phases B2/B3. Every compile task is
# up-to-date from phase A0. 768m SerialGC daemon, one worker: a
# single test JVM at a time inside the 2 GiB cgroup.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:testDebugUnitTest \
  :shared-ui:testDebugUnitTest \
  :editor-core:testDebugUnitTest \
  :code-editor:testDebugUnitTest \
  :termux-bridge:testDebugUnitTest \
  :llm-serve:testDebugUnitTest \
  :org-core:testDebugUnitTest \
  :org-storage:testDebugUnitTest \
  :org-sync-core:testDebugUnitTest \
  :org-surfaces:testDebugUnitTest \
  :org-app:testDebugUnitTest \
  :org-editor:testDebugUnitTest \
  :org-todo:testDebugUnitTest \
  :org-reminder:testDebugUnitTest \
  :org-timer:testDebugUnitTest \
  :org-roam:testDebugUnitTest \
  :org-graph:testDebugUnitTest \
  :org-home:testDebugUnitTest \
  :wear-app:testDebugUnitTest \
  :wear-voice:testDebugUnitTest 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android unit test gate failed (fixtures not started)" >&2
  exit 1
fi
rm -f "$gradle_log"

interop_dir="$(mktemp -d)"
interop_fixture="$interop_dir/fixture.env"
interop_control="$interop_dir/control.fifo"
interop_log="$interop_dir/server.log"
mkfifo "$interop_control"
interop_pid=""
exec 9<>"$interop_control"
cleanup_interop() {
  if [[ -n "$interop_pid" ]] && kill -0 "$interop_pid" 2>/dev/null; then
    printf 'STOP\n' >&9 || true
    wait "$interop_pid" || true
  fi
  exec 9>&- || true
  exec 9<&- || true
  rm -rf "$interop_dir"
}
trap 'cleanup_adversary_key; cleanup_interop' EXIT

run_fixture_python \
  "$repo_root/android/integration/stock_zara_server_fixture.py" \
  --fixture-file "$interop_fixture" <&9 >"$interop_log" 2>&1 &
interop_pid=$!

for _ in $(seq 1 7200); do
  if [[ -f "$interop_fixture" ]] && grep -qx 'READY' "$interop_log"; then
    break
  fi
  if ! kill -0 "$interop_pid" 2>/dev/null; then
    cat "$interop_log" >&2
    echo "stock ZaraServer Android interop fixture exited before readiness" >&2
    exit 1
  fi
  sleep 0.05
done
if [[ ! -f "$interop_fixture" ]] || ! grep -qx 'READY' "$interop_log"; then
  cat "$interop_log" >&2
  echo "stock ZaraServer Android interop fixture did not become ready" >&2
  exit 1
fi
chmod 600 "$interop_fixture"
export ZARA_STOCK_FIXTURE="$interop_fixture"

gradle_log="$(mktemp)"
# Phase B2 runs the stock-server interop class against its live
# fixture: 512m SerialGC daemon, one worker, a single fixture resident.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:testDebugUnitTest --tests "ai.zara.app.runtime.StockZaraServerInteropTest" 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  cp "$interop_log" "$diagnostics_dir/stock-zara-server.log"
  cat "$interop_log" >&2
  echo "stock ZaraServer Android/Wear/Code/Termux/Org interop gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

printf 'STOP\n' >&9
wait "$interop_pid"
interop_pid=""
unset ZARA_STOCK_FIXTURE

recovery_dir="$(mktemp -d)"
recovery_fixture="$recovery_dir/fixture.env"
recovery_log="$recovery_dir/server.log"
recovery_pid=""
cleanup_recovery() {
  if [[ -n "$recovery_pid" ]] && kill -0 "$recovery_pid" 2>/dev/null; then
    kill "$recovery_pid" 2>/dev/null || true
    wait "$recovery_pid" 2>/dev/null || true
  fi
  rm -rf "$recovery_dir"
}
trap 'cleanup_adversary_key; cleanup_interop; cleanup_recovery' EXIT

run_fixture_python \
  "$repo_root/android/integration/remote_recovery_fixture.py" \
  --fixture-file "$recovery_fixture" </dev/null >"$recovery_log" 2>&1 &
recovery_pid=$!

for _ in $(seq 1 7200); do
  if [[ -f "$recovery_fixture" ]] && grep -qx 'READY' "$recovery_log"; then
    break
  fi
  if ! kill -0 "$recovery_pid" 2>/dev/null; then
    cat "$recovery_log" >&2
    echo "remote recovery fixture exited before readiness" >&2
    exit 1
  fi
  sleep 0.05
done
if [[ ! -f "$recovery_fixture" ]] || ! grep -qx 'READY' "$recovery_log"; then
  cat "$recovery_log" >&2
  echo "remote recovery fixture did not become ready" >&2
  exit 1
fi
chmod 600 "$recovery_fixture"
export ZARA_RECOVERY_FIXTURE="$recovery_fixture"

gradle_log="$(mktemp)"
# Phase B3 runs the remote-recovery interop class against its live
# fixture: 512m SerialGC daemon, one worker, a single fixture resident.
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:testDebugUnitTest --tests "ai.zara.app.runtime.RemoteRecoveryInteropTest" 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  cp "$recovery_log" "$diagnostics_dir/remote-recovery-fixture.log"
  cat "$recovery_log" >&2
  echo "remote recovery interop gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

kill "$recovery_pid" 2>/dev/null || true
wait "$recovery_pid" 2>/dev/null || true
recovery_pid=""
unset ZARA_RECOVERY_FIXTURE

phone_apk="app/build/outputs/apk/debug/app-debug.apk"
code_apk="code-editor/build/outputs/apk/debug/code-editor-debug.apk"
termux_bridge_apk="termux-bridge/build/outputs/apk/debug/termux-bridge-debug.apk"
llm_serve_apk="llm-serve/build/outputs/apk/debug/llm-serve-debug.apk"
llm_serve_adversary_apk="llm-serve/build/outputs/apk/adversary/llm-serve-adversary.apk"
org_org_app_apk="org-app/build/outputs/apk/debug/org-app-debug.apk"
org_org_editor_apk="org-editor/build/outputs/apk/debug/org-editor-debug.apk"
org_org_todo_apk="org-todo/build/outputs/apk/debug/org-todo-debug.apk"
org_org_reminder_apk="org-reminder/build/outputs/apk/debug/org-reminder-debug.apk"
org_org_timer_apk="org-timer/build/outputs/apk/debug/org-timer-debug.apk"
org_org_roam_apk="org-roam/build/outputs/apk/debug/org-roam-debug.apk"
org_org_graph_apk="org-graph/build/outputs/apk/debug/org-graph-debug.apk"
org_org_home_apk="org-home/build/outputs/apk/debug/org-home-debug.apk"
wear_apk="wear-app/build/outputs/apk/debug/wear-app-debug.apk"
voice_apk="wear-voice/build/outputs/apk/debug/wear-voice-debug.apk"
test -f "$phone_apk"
test -f "$code_apk"
test -f "$termux_bridge_apk"
test -f "$llm_serve_apk"
test -f "$llm_serve_adversary_apk"
test -f "$org_org_app_apk"
test -f "$org_org_editor_apk"
test -f "$org_org_todo_apk"
test -f "$org_org_reminder_apk"
test -f "$org_org_timer_apk"
test -f "$org_org_roam_apk"
test -f "$org_org_graph_apk"
test -f "$org_org_home_apk"
test -f "$wear_apk"
test -f "$voice_apk"

suffix="${ZARA_FLEET_ID_SUFFIX:-}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$phone_apk" "ai.zara.app${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$code_apk" "ai.zara.code.editor${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$termux_bridge_apk" "ai.zara.termux.bridge${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$llm_serve_apk" "ai.zara.llmserve${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$llm_serve_adversary_apk" "ai.zara.llmserve${suffix}.adversary"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_app_apk" "ai.zara.org.app${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_editor_apk" "ai.zara.org.editor${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_todo_apk" "ai.zara.org.todo${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_reminder_apk" "ai.zara.org.reminder${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_timer_apk" "ai.zara.org.timer${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_roam_apk" "ai.zara.org.roam${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_graph_apk" "ai.zara.org.graph${suffix}"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_home_apk" "ai.zara.org.home${suffix}"

for apk in "$phone_apk" "$code_apk" "$termux_bridge_apk" \
  "$llm_serve_apk" "$llm_serve_adversary_apk" \
  "$org_org_app_apk" "$org_org_editor_apk" "$org_org_todo_apk" "$org_org_reminder_apk" \
  "$org_org_timer_apk" "$org_org_roam_apk" "$org_org_graph_apk" "$org_org_home_apk" \
  "$wear_apk" "$voice_apk"; do
  if strings "$apk" | grep -Eq "BEGIN (RSA |EC |DSA |OPENSSH )?PRIVATE KEY|CURVE SECRET KEY|zara-server-secret|ZARA_CLIENT_SECRET"; then
    echo "APK secret-marker inspection FAILED: private/secret material found in $apk" >&2
    exit 1
  fi
done

aapt2="$ANDROID_HOME/build-tools/36.0.0/aapt2"
apksigner="$ANDROID_HOME/build-tools/36.0.0/apksigner"
if [[ ! -x "$aapt2" ]]; then
  echo "Android permission gate FAILED: pinned aapt2 not found at $aapt2" >&2
  exit 1
fi
if [[ ! -x "$apksigner" ]]; then
  echo "Android signature gate FAILED: pinned apksigner not found at $apksigner" >&2
  exit 1
fi
termux_bridge_permissions="$($aapt2 dump permissions "$termux_bridge_apk")"
if ! grep -Fq "com.termux.permission.RUN_COMMAND" <<<"$termux_bridge_permissions"; then
  echo "Termux bridge permission gate FAILED: RUN_COMMAND permission missing" >&2
  exit 1
fi
if grep -Fq "android.permission.INTERNET" <<<"$termux_bridge_permissions"; then
  echo "Termux bridge permission gate FAILED: foundation APK unexpectedly requests INTERNET" >&2
  exit 1
fi
voice_permissions="$($aapt2 dump permissions "$voice_apk")"
if grep -Fq "android.permission.INTERNET" <<<"$voice_permissions"; then
  echo "Wear Voice permission gate FAILED: focused strict-local APK requests INTERNET" >&2
  exit 1
fi

llm_serve_permissions="$($aapt2 dump permissions "$llm_serve_apk")"
if ! grep -Fq "android.permission.INTERNET" <<<"$llm_serve_permissions"; then
  echo "LLM Serve permission gate FAILED: loopback HTTP service requires INTERNET" >&2
  exit 1
fi
if ! grep -Fq "ai.zara.app${suffix}.permission.LOCAL_AI" <<<"$llm_serve_permissions"; then
  echo "LLM Serve permission gate FAILED: fleet LOCAL_AI permission missing" >&2
  exit 1
fi
adversary_permissions="$($aapt2 dump permissions "$llm_serve_adversary_apk")"
if ! grep -Fq "ai.zara.app${suffix}.permission.LOCAL_AI" <<<"$adversary_permissions"; then
  echo "LLM Serve adversary gate FAILED: probe must request LOCAL_AI before Android can deny it" >&2
  exit 1
fi

certificate_sha256() {
  "$apksigner" verify --print-certs "$1" \
    | sed -n 's/^Signer #1 certificate SHA-256 digest: //p' \
    | head -n 1
}
phone_signer="$(certificate_sha256 "$phone_apk")"
llm_serve_signer="$(certificate_sha256 "$llm_serve_apk")"
adversary_signer="$(certificate_sha256 "$llm_serve_adversary_apk")"
if [[ -z "$phone_signer" || -z "$llm_serve_signer" || -z "$adversary_signer" ]]; then
  echo "Android signature gate FAILED: signer digest unavailable" >&2
  exit 1
fi
if [[ "$phone_signer" != "$llm_serve_signer" ]]; then
  echo "Android signature gate FAILED: Zara app and LLM Serve are not same-lineage test artifacts" >&2
  exit 1
fi
if [[ "$phone_signer" == "$adversary_signer" ]]; then
  echo "Android signature gate FAILED: adversary unexpectedly shares Zara signer" >&2
  exit 1
fi
signature_evidence="app/build/reports/semantic-parity/local-ai-signature-boundary.txt"
mkdir -p "$(dirname "$signature_evidence")"
{
  printf 'phone_signer_sha256=%s\n' "$phone_signer"
  printf 'llm_serve_signer_sha256=%s\n' "$llm_serve_signer"
  printf 'adversary_signer_sha256=%s\n' "$adversary_signer"
  printf 'same_lineage=true\n'
  printf 'adversary_distinct=true\n'
} > "$signature_evidence"

# ---------------------------------------------------------------------------
# Channel fleets (rage/566). Both are hydra-only: the keystore-less CI path
# skips them by design, which keeps the nightly/PR evidence battery green
# without any signing secret.
#
# Release fleet: the release build type signed with the dedicated release
# key (stable channel + F-Droid; canonical application ids). Uses the same
# per-fleet daemon doctrine measured against the 2 GiB runner budget, so
# the phases stay portable to constrained hosts.
# ---------------------------------------------------------------------------
if [[ -n "${ZARA_ANDROID_RELEASE_KEYSTORE:-}" ]]; then
  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :app:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release phone APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :code-editor:assembleRelease \
    :termux-bridge:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release code/termux APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :org-app:assembleRelease \
    :org-editor:assembleRelease \
    :org-todo:assembleRelease \
    :org-reminder:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release org fleet (first half) APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :org-timer:assembleRelease \
    :org-roam:assembleRelease \
    :org-graph:assembleRelease \
    :org-home:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release org fleet (second half) APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :wear-app:assembleRelease \
    :wear-voice:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release wear APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \
    :llm-serve:assembleRelease 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-release-failure-tail.log
    echo "android release llm-serve APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  release_apks=(
    "app/build/outputs/apk/release/app-release.apk|ai.zara.app"
    "code-editor/build/outputs/apk/release/code-editor-release.apk|ai.zara.code.editor"
    "termux-bridge/build/outputs/apk/release/termux-bridge-release.apk|ai.zara.termux.bridge"
    "llm-serve/build/outputs/apk/release/llm-serve-release.apk|ai.zara.llmserve"
    "org-app/build/outputs/apk/release/org-app-release.apk|ai.zara.org.app"
    "org-editor/build/outputs/apk/release/org-editor-release.apk|ai.zara.org.editor"
    "org-todo/build/outputs/apk/release/org-todo-release.apk|ai.zara.org.todo"
    "org-reminder/build/outputs/apk/release/org-reminder-release.apk|ai.zara.org.reminder"
    "org-timer/build/outputs/apk/release/org-timer-release.apk|ai.zara.org.timer"
    "org-roam/build/outputs/apk/release/org-roam-release.apk|ai.zara.org.roam"
    "org-graph/build/outputs/apk/release/org-graph-release.apk|ai.zara.org.graph"
    "org-home/build/outputs/apk/release/org-home-release.apk|ai.zara.org.home"
    "wear-app/build/outputs/apk/release/wear-app-release.apk|ai.zara.app"
    "wear-voice/build/outputs/apk/release/wear-voice-release.apk|ai.zara.wear.voice"
  )
  for release_entry in "${release_apks[@]}"; do
    IFS='|' read -r release_apk_path release_id <<<"$release_entry"
    test -f "$release_apk_path"
    bash "$repo_root/scripts/check-android-apk-installable.sh" "$release_apk_path" "$release_id"
    bash "$repo_root/scripts/check-android-apk-signer.sh" release "$repo_root/android/$release_apk_path"
  done
  echo "release fleet gate ok (signed with the Zara release key)"
else
  echo "release fleet assembly skipped: ZARA_ANDROID_RELEASE_KEYSTORE is unset (keystore-less CI evidence build)"
fi

# ---------------------------------------------------------------------------
# Rolling fleet: the debug build type signed with the update-compatible
# debug key, built with the .debug fleet id suffix so master builds install
# side-by-side with the mainlined release app as "Zara Debug". Hydra-only:
# ZARA_FLEET_ID_SUFFIX is unset in CI.
# ---------------------------------------------------------------------------
if [[ -n "${ZARA_FLEET_ID_SUFFIX:-}" ]]; then
  export ZARA_FLEET_ID_SUFFIX
  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :app:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling phone APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :code-editor:assembleDebug \
    :termux-bridge:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling code/termux APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :org-app:assembleDebug \
    :org-editor:assembleDebug \
    :org-todo:assembleDebug \
    :org-reminder:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling org fleet (first half) APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :org-timer:assembleDebug \
    :org-roam:assembleDebug \
    :org-graph:assembleDebug \
    :org-home:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling org fleet (second half) APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :wear-app:assembleDebug \
    :wear-voice:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling wear APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  gradle_log="$(mktemp)"
  export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30' -Dorg.gradle.workers.max=1"
  if ! gradle --no-daemon \
    :llm-serve:assembleDebug 2>&1 | tee "$gradle_log"; then
    tail -n 240 "$gradle_log" > app/build/reports/semantic-parity/gradle-rolling-failure-tail.log
    echo "android rolling llm-serve APK assembly gate failed" >&2
    exit 1
  fi
  rm -f "$gradle_log"

  rolling_apks=(
    "app/build/outputs/apk/debug/app-debug.apk|ai.zara.app"
    "code-editor/build/outputs/apk/debug/code-editor-debug.apk|ai.zara.code.editor"
    "termux-bridge/build/outputs/apk/debug/termux-bridge-debug.apk|ai.zara.termux.bridge"
    "llm-serve/build/outputs/apk/debug/llm-serve-debug.apk|ai.zara.llmserve"
    "org-app/build/outputs/apk/debug/org-app-debug.apk|ai.zara.org.app"
    "org-editor/build/outputs/apk/debug/org-editor-debug.apk|ai.zara.org.editor"
    "org-todo/build/outputs/apk/debug/org-todo-debug.apk|ai.zara.org.todo"
    "org-reminder/build/outputs/apk/debug/org-reminder-debug.apk|ai.zara.org.reminder"
    "org-timer/build/outputs/apk/debug/org-timer-debug.apk|ai.zara.org.timer"
    "org-roam/build/outputs/apk/debug/org-roam-debug.apk|ai.zara.org.roam"
    "org-graph/build/outputs/apk/debug/org-graph-debug.apk|ai.zara.org.graph"
    "org-home/build/outputs/apk/debug/org-home-debug.apk|ai.zara.org.home"
    "wear-app/build/outputs/apk/debug/wear-app-debug.apk|ai.zara.app"
    "wear-voice/build/outputs/apk/debug/wear-voice-debug.apk|ai.zara.wear.voice"
  )
  for rolling_entry in "${rolling_apks[@]}"; do
    IFS='|' read -r rolling_apk_path rolling_base_id <<<"$rolling_entry"
    test -f "$rolling_apk_path"
    bash "$repo_root/scripts/check-android-apk-installable.sh" "$rolling_apk_path" "${rolling_base_id}${ZARA_FLEET_ID_SUFFIX}"
    bash "$repo_root/scripts/check-android-apk-signer.sh" debug "$repo_root/android/$rolling_apk_path"
  done
  echo "rolling fleet gate ok (debug-signed ${ZARA_FLEET_ID_SUFFIX} fleet, side-by-side Zara Debug)"
else
  echo "rolling fleet assembly skipped: ZARA_FLEET_ID_SUFFIX is unset (canonical CI evidence build)"
fi

echo "android/wear/code/termux/llm-serve/org-fleet gate ok: $phone_apk $code_apk $termux_bridge_apk $llm_serve_apk $llm_serve_adversary_apk $org_org_app_apk $org_org_editor_apk $org_org_todo_apk $org_org_reminder_apk $org_org_timer_apk $org_org_roam_apk $org_org_graph_apk $org_org_home_apk $wear_apk $voice_apk"
