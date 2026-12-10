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
# Phases A0/A1 assemble every APK before a single fixture exists, split
# so the Kotlin compiler and the APK pipeline never hold their memory at
# the same time. The runner's job container has a hard 2 GiB cgroup
# (measured by run 479: memory.max 2147483648 with memory.peak at the
# wall) and the failure reports for runs 435-572 share one kill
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
# Kotlin now compiles in-process via gradle.properties, and phase A0
# compiles every module while phase A1 assembles the APKs from
# up-to-date compile outputs: each single-use daemon exits before the
# next starts, so compile residency and assemble residency never
# overlap. A local MemoryMax=2G repro of the exact phase sequence
# peaks at ~1.6 GiB with the app fleet fully recompiled. Every phase
# below is sized to the measured budget: 1g SerialGC daemon (SerialGC
# avoids G1's remembered-set native overhead), one worker so two build
# tasks never run concurrently, no second JVM at any point.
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
export GRADLE_OPTS="-Dorg.gradle.jvmargs='-Xmx1g -XX:+UseSerialGC' -Dorg.gradle.workers.max=1"
if ! gradle --no-daemon \
  :app:assembleDebug \
  :code-editor:assembleDebug \
  :termux-bridge:assembleDebug \
  :llm-serve:assembleDebug \
  :llm-serve:assembleAdversary \
  :org-app:assembleDebug \
  :org-editor:assembleDebug \
  :org-todo:assembleDebug \
  :org-reminder:assembleDebug \
  :org-timer:assembleDebug \
  :org-roam:assembleDebug \
  :org-graph:assembleDebug \
  :org-home:assembleDebug \
  :wear-app:assembleDebug \
  :wear-voice:assembleDebug 2>&1 | tee "$gradle_log"; then
  diagnostics_dir="app/build/reports/semantic-parity"
  mkdir -p "$diagnostics_dir"
  tail -n 240 "$gradle_log" > "$diagnostics_dir/gradle-failure-tail.log"
  echo "android/wear/code/termux/llm-serve/org-fleet APK assembly gate failed" >&2
  exit 1
fi
rm -f "$gradle_log"

gradle_log="$(mktemp)"
# Phase B1 runs every module's unit tests fixture-free: without the
# fixture env vars the two :app interop classes self-skip via
# assumeTrue and run for real in phases B2/B3. Every compile task is
# up-to-date from phases A0/A1. 768m SerialGC daemon, one worker: a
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

bash "$repo_root/scripts/check-android-apk-installable.sh" "$phone_apk" "ai.zara.app"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$code_apk" "ai.zara.code.editor"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$termux_bridge_apk" "ai.zara.termux.bridge"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$llm_serve_apk" "ai.zara.llmserve"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$llm_serve_adversary_apk" "ai.zara.llmserve.adversary"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_app_apk" "ai.zara.org.app"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_editor_apk" "ai.zara.org.editor"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_todo_apk" "ai.zara.org.todo"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_reminder_apk" "ai.zara.org.reminder"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_timer_apk" "ai.zara.org.timer"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_roam_apk" "ai.zara.org.roam"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_graph_apk" "ai.zara.org.graph"
bash "$repo_root/scripts/check-android-apk-installable.sh" "$org_org_home_apk" "ai.zara.org.home"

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
if ! grep -Fq "ai.zara.app.permission.LOCAL_AI" <<<"$llm_serve_permissions"; then
  echo "LLM Serve permission gate FAILED: canonical LOCAL_AI permission missing" >&2
  exit 1
fi
adversary_permissions="$($aapt2 dump permissions "$llm_serve_adversary_apk")"
if ! grep -Fq "ai.zara.app.permission.LOCAL_AI" <<<"$adversary_permissions"; then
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

echo "android/wear/code/termux/llm-serve/org-fleet gate ok: $phone_apk $code_apk $termux_bridge_apk $llm_serve_apk $llm_serve_adversary_apk $org_org_app_apk $org_org_editor_apk $org_org_todo_apk $org_org_reminder_apk $org_org_timer_apk $org_org_roam_apk $org_org_graph_apk $org_org_home_apk $wear_apk $voice_apk"
