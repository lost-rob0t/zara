#!/usr/bin/env bash
# Shared regression-gate phase library.
#
# Sources the isolated environment, the run_phase harness, and every
# phase function. Consumers:
#   - scripts/test-all.sh runs every phase (the ZARA-021 full battery);
#   - scripts/test-fast.sh runs the fast push-tier subset;
#   - scripts/test-security-scripts.sh runs the daemon-lifecycle battery.
# Phase composition lives in the consumers; this file only defines the
# environment and the phases themselves.

set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$repo_root"

# --- Isolated environment -------------------------------------------------
# Every sub-test gets a clean HOME, XDG_CONFIG_HOME, XDG_RUNTIME_DIR, and
# ZARA_DICTATION_* paths so no user data leaks in and no test pollutes the
# user's real config.
TEST_ROOT="$(mktemp -d)"
trap 'rm -rf "$TEST_ROOT"; rm -rf "$repo_root/t/fixtures/audio"' EXIT

# Packaging/Nix phases invoke nested `nix` commands. Nix resolves its own
# configuration relative to XDG_CONFIG_HOME, which this gate redirects, so
# carry the ambient nix configuration through NIX_CONFIG (read by nix
# regardless of XDG state) to keep experimental features enabled.
AMBIENT_NIX_CONF="${XDG_CONFIG_HOME:-$HOME/.config}/nix/nix.conf"
if [ -f "$AMBIENT_NIX_CONF" ]; then
  export NIX_CONFIG="$(cat "$AMBIENT_NIX_CONF")
${NIX_CONFIG:-}"
fi

export HOME="$TEST_ROOT/home"
export XDG_CONFIG_HOME="$TEST_ROOT/config"
export XDG_RUNTIME_DIR="$TEST_ROOT/run"
export XDG_DATA_HOME="$TEST_ROOT/share"
export XARA_DICTATION_PIDFILE="$TEST_ROOT/run/zara_dictation.pid"
export ZARA_DICTATION_PIDFILE="$TEST_ROOT/run/zara_dictation.pid"
export ZARA_DICTATION_LOGFILE="$TEST_ROOT/run/zara_dictation.log"
export LANG=C.UTF-8
export LC_ALL=C.UTF-8
export PYTHONPATH="$repo_root${PYTHONPATH:+:$PYTHONPATH}"

mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$XDG_RUNTIME_DIR" "$XDG_DATA_HOME"

# --- Artifact directory --------------------------------------------------
export ARTIFACT_DIR="${ARTIFACT_DIR:-$TEST_ROOT/artifacts}"
mkdir -p "$ARTIFACT_DIR"

PHASE_COUNT=0
PASS_COUNT=0
FAIL_COUNT=0

run_phase() {
  local name="$1"
  local status
  shift
  PHASE_COUNT=$((PHASE_COUNT + 1))
  echo ""
  echo "=== Phase $PHASE_COUNT: $name ==="

  # Do not invoke phase functions directly in an `if` condition. Bash disables
  # errexit for commands executed inside such functions, which can turn a
  # failing middle command into a false-green phase if a later command passes.
  set +e
  (
    set -e
    "$@"
  )
  status=$?
  set -e

  if [ "$status" -eq 0 ]; then
    echo "  PASS: $name"
    PASS_COUNT=$((PASS_COUNT + 1))
    return 0
  fi

  echo "  FAIL: $name"
  FAIL_COUNT=$((FAIL_COUNT + 1))
  echo ""
  echo "*** Regression gate FAILED at phase $PHASE_COUNT ($name) ***"
  exit "$status"
}

# --- Python compile/import checks -----------------------------------------
phase_python_compile() {
  # Dev-shell hermeticity: the flake hook must have scrubbed the inherited
  # LD_LIBRARY_PATH (a foreign desktop-session libasound otherwise preempts
  # the shell's own alsa and breaks every audio import). Full gate:
  # scripts/test-devshell-hermetic.sh
  [ -z "${LD_LIBRARY_PATH:-}" ] || {
    echo "FAIL: LD_LIBRARY_PATH leaked into the dev shell" >&2
    return 1
  }
  python -m compileall -q zara scripts
  python -c "import zara.wake; import zara.dictate; import zara.console; import zara.agent_cli; import zara.client; import zara.server; import zara.__main__"
  python -m zara --help >/dev/null 2>&1 || true
  # Capture before grepping: with pipefail, `grep -q` exiting early SIGPIPEs
  # the producer and fails the pipeline even on a match (long help output).
  local zara_help server_help
  zara_help="$(python -m zara --help 2>&1)"
  grep -q "Zarathustra Voice Assistant" <<<"$zara_help"
  server_help="$(python -m zara.server --help 2>&1)"
  grep -q "zara-server" <<<"$server_help"
}

# --- Generate deterministic audio fixtures ---------------------------------
phase_generate_fixtures() {
  python "$repo_root/scripts/generate-audio-fixtures.py" "$repo_root/t/fixtures/audio" >/dev/null
  python "$repo_root/scripts/generate-pet-fixtures.py" "$TEST_ROOT/pet-fixtures" >/dev/null
}

# --- Prolog module load and resolver corpus --------------------------------
phase_prolog_load() {
  swipl -q -g "consult('main.pl'), halt" -t "halt(1)" 2>&1
}

# --- Prolog resolver corpus --------------------------------------------
phase_resolver_corpus() {
  bash "$repo_root/scripts/test-intents.sh"
}

# --- CI planner + prolog contract tests (run 497) ---------------------------
phase_ci_planner_contract() {
  python -m pytest -q t/test_prolog_todo_contract.py t/test_ci_planner_contract.py t/test_desktop_copilot_kb_atoms.py
}

# --- Capability plan selection gate (issue #157) ---------------------------
phase_capability_plans() {
  bash "$repo_root/scripts/test-capability-plans.sh"
}

# --- Server api_service provider gate (issue #158) --------------------------
phase_api_service() {
  bash "$repo_root/scripts/test-api-service.sh"
}

# --- Focused ZARA/1 protocol/transport gate ---------------------------------
phase_zara1_protocol() {
  bash "$repo_root/scripts/test-zara1-protocol.sh"
}

# --- Runtime tool-approval gate --------------------------------------------
phase_runtime_tool_approvals() {
  bash "$repo_root/scripts/test-runtime-tool-approvals.sh"
}

# --- Local S1-mini normalizer gate (issue #217) -----------------------------
phase_s1_mini_normalizer() {
  bash "$repo_root/scripts/test-s1-mini-normalizer.sh"
}

# --- Full pytest suite -------------------------------------------------------
phase_pytest() {
  python -m pytest -q -o faulthandler_timeout=300 --junit-xml="$ARTIFACT_DIR/junit.xml" t/
}

# --- Config/process/file-tool security scripts ------------------------------
phase_security_scripts() {
  local security_scripts=(
    scripts/test-config.sh
    scripts/test-process-safety.sh
    scripts/test-file-tools.sh
    scripts/test-command-routing.sh
    scripts/test-replies.sh
    scripts/test-prolog-engine.sh
    scripts/test-prolog-config.sh
    scripts/test-prolog-command-advice.sh
    scripts/test-prolog-skills.sh
    scripts/test-expert-contract.sh
    scripts/test-alert-sounds.sh
    scripts/test-dictation-lifecycle.sh
    scripts/test-dictation.sh
    scripts/test-timers.sh
    scripts/test-todos.sh
    scripts/test-llm-clients.sh
    scripts/test-streaming-llm.sh
    scripts/test-memory.sh
    scripts/test-tts.sh
    scripts/test-wake-lifecycle.sh
    scripts/test-agent-history.sh
    scripts/test-server-lifecycle.sh
  )
  for script in "${security_scripts[@]}"; do
    echo "  running $script..."
    bash "$repo_root/$script"
  done
}

# --- Deterministic latency budgets -------------------------------------------
phase_latency() {
  bash "$repo_root/scripts/test-latency-metrics.sh"
}

# --- Packaging/Nix checks ------------------------------------------------------
phase_packaging() {
  bash "$repo_root/scripts/test-packaging.sh"
  bash "$repo_root/scripts/test-canonical-paths.sh"
  bash "$repo_root/scripts/test-entrypoints.sh"
}

# --- Summary -----------------------------------------------------------------
gate_summary() {
  echo ""
  echo "=== Regression Gate Summary ==="
  echo "Phases run:    $PHASE_COUNT"
  echo "Phases passed: $PASS_COUNT"
  echo "Phases failed: $FAIL_COUNT"
  echo "JUnit XML:     $ARTIFACT_DIR/junit.xml"
  echo "Test root:     $TEST_ROOT (cleaned up on exit)"
  echo ""
  if [ "$FAIL_COUNT" -eq 0 ]; then
    echo "ALL PHASES PASSED"
  else
    echo "SOME PHASES FAILED"
    exit 1
  fi
}
