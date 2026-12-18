#!/usr/bin/env bash
# Zara dev-stack control.
#
# Usage: zara-dev-stack.sh [--config DIR] COMMAND [ARGS]
#
# The two everyday commands:
#   zara-dev-stack.sh server     start the dev server (idempotent)
#   zara-dev-stack.sh desktop    start the desktop (auto-starts the server)
#
# Other commands:
#   restart [server|desktop]     full restart, or one surface
#   stop [server|desktop]        stop dev surfaces
#   status                       installed units + dev surfaces + deploy state
#   install-debug IP ADB_PORT [PAIR_PORT]   deploy latest forgejo/master debug APK
#   install-debug IP:ADB_PORT [IP:PAIR_PORT]
#   help
#
# Every start runs `zara-dev off` first and refuses to continue while any
# installed Home Manager unit is still active: the installed stack and the dev
# stack must never run simultaneously.
#
# Config dir (secrets.env + secrets-daemon-clients.env): --config DIR wins,
# then $ZARA_CONFIG_DIR, then ~/.config/zarathushtra (DWIM). No long
# arguments needed for any command.
#
# install-debug deploys the latest forgejo/master debug APK (same worktree and
# keystore as the zara-adb-deploy timer) to a wireless-debugging phone; it
# never touches the timer's deployed.sha state, which tracks USB phones only.
set -euo pipefail

cd "$(git rev-parse --show-toplevel 2>/dev/null || pwd)"
REPO_ROOT="$(pwd)"

CONFIG_DIR="${ZARA_CONFIG_DIR:-$HOME/.config/zarathushtra}"
ARGS=()
while (($#)); do
  case "$1" in
    --config | -c)
      if (($# < 2)); then
        echo "zara-dev-stack: $1 needs a directory argument" >&2
        exit 2
      fi
      CONFIG_DIR="$2"
      shift 2
      ;;
    *)
      ARGS+=("$1")
      shift
      ;;
  esac
done
set -- "${ARGS[@]+"${ARGS[@]}"}"

SERVER_LOG=/tmp/zara-dev-server.log
DESKTOP_LOG=/tmp/zara-dev-desktop.log
SECURITY_DIR="$HOME/.local/state/zarathushtra/security"
SECRETS_ENV="$CONFIG_DIR/secrets.env"
CLIENT_SECRETS_ENV="$CONFIG_DIR/secrets-daemon-clients.env"
CONTROL_SOCK="/run/user/$(id -u)/zarathushtra/zara-control.sock"
HM_UNITS=(zara-server.service zara-pair.service zara-desktop.service zara-wake.service)

DEPLOY_WORKTREE="${ZARA_ADB_DEPLOY_WORKTREE:-$HOME/.cache/zara-adb-deploy/worktree}"
DEPLOY_STATE_DIR="${ZARA_ADB_DEPLOY_STATE_DIR:-$HOME/.local/state/zara-adb-deploy}"
DEPLOY_REPO_URL="${ZARA_ADB_DEPLOY_REPO_URL:-https://git.starintel.actor/nsaspy/zara.git}"
DEPLOY_BRANCH="${ZARA_ADB_DEPLOY_BRANCH:-master}"
ZARA_PACKAGE="${ZARA_ADB_DEPLOY_PACKAGE:-ai.zara.app}"
DEBUG_KEYSTORE="${ZARA_ANDROID_DEBUG_KEYSTORE:-$HOME/.config/starinfra/zara/zara-android-debug.keystore}"
DEBUG_APK="$DEPLOY_WORKTREE/android/app/build/outputs/apk/debug/app-debug.apk"

usage() {
  grep '^# Usage:' -A 20 "$0" | sed -n '1,20p' | sed 's/^# \{0,1\}//'
  exit 0
}

die() {
  echo "zara-dev-stack: $*" >&2
  exit 1
}

port_listening() {
  # no grep -q here: with pipefail, -q can SIGPIPE ss mid-write and flake
  ss -tln 2>/dev/null | grep ":6060 " >/dev/null
}

hm_off() {
  if command -v zara-dev >/dev/null 2>&1; then
    zara-dev off
  else
    local unit
    for unit in "${HM_UNITS[@]}"; do
      systemctl --user stop "$unit" >/dev/null 2>&1 || true
      systemctl --user disable "$unit" >/dev/null 2>&1 || true
    done
  fi
  local alive=() unit
  for unit in "${HM_UNITS[@]}"; do
    if systemctl --user is-active --quiet "$unit" 2>/dev/null; then
      alive+=("$unit")
    fi
  done
  if ((${#alive[@]} > 0)); then
    die "installed units still active after zara-dev off: ${alive[*]}"
  fi
}

cwd_pids() {
  local pat="$1" pid
  while IFS= read -r pid; do
    if [[ "$(readlink "/proc/$pid/cwd" 2>/dev/null)" == "$REPO_ROOT" ]]; then
      printf '%s\n' "$pid"
    fi
  done < <(pgrep -f "$pat" 2>/dev/null || true)
}

surface_pids() {
  local surface="$1" pat
  case "$surface" in
    server) pat="zara[.]server" ;;
    desktop) pat="zara[.]desktop[.]app" ;;
    *) die "unknown surface: $surface" ;;
  esac
  cwd_pids "$pat"
}

all_pids_on_one_line() {
  local pids
  pids="$(cwd_pids "zara[.]desktop[.]app"; cwd_pids "zara[.]server")"
  echo "${pids//$'\n'/ }"
}

stop_surface() {
  local surface="$1" pids pid remaining i
  pids="$(surface_pids "$surface")"
  if [[ -z "$pids" ]]; then
    echo "zara-dev-stack: $surface not running"
    return 0
  fi
  echo "zara-dev-stack: stopping $surface (${pids//$'\n'/ })"
  while IFS= read -r pid; do
    kill "$pid" 2>/dev/null || true
  done <<< "$pids"
  for i in $(seq 1 20); do
    if [[ -z "$(surface_pids "$surface")" ]]; then
      break
    fi
    sleep 1
  done
  remaining="$(surface_pids "$surface")"
  if [[ -n "$remaining" ]]; then
    echo "zara-dev-stack: escalating to SIGKILL (${remaining//$'\n'/ })"
    while IFS= read -r pid; do
      kill -9 "$pid" 2>/dev/null || true
    done <<< "$remaining"
    sleep 1
  fi
  if [[ -n "$(surface_pids "$surface")" ]]; then
    die "$surface refused to die"
  fi
}

wait_for_port() {
  local tries="$1" i
  for ((i = 0; i < tries; i++)); do
    if port_listening; then
      return 0
    fi
    sleep 1
  done
  return 1
}

start_server() {
  if port_listening; then
    local ours
    ours="$(cwd_pids "zara[.]server")"
    if [[ -n "$ours" ]]; then
      echo "zara-dev-stack: server already running (pid ${ours%%$'\n'*})"
      return 0
    fi
    die "port 6060 is held by a process outside this checkout; stop it first"
  fi
  [[ -f "$SECRETS_ENV" ]] || die "missing $SECRETS_ENV (set --config DIR or ZARA_CONFIG_DIR)"
  : > "$SERVER_LOG"
  set -a
  source "$SECRETS_ENV"
  set +a
  setsid nohup nix develop -c python -m zara.server --shutdown-timeout 240 \
    --remote-endpoint tcp://0.0.0.0:6060 --security-dir "$SECURITY_DIR" \
    > "$SERVER_LOG" 2>&1 < /dev/null &
  echo "zara-dev-stack: server starting (log $SERVER_LOG)"
  if ! wait_for_port 150; then
    tail -n 20 "$SERVER_LOG" >&2 || true
    die "6060 listener did not come up"
  fi
  local i
  for ((i = 0; i < 20; i++)); do
    if [[ -S "$CONTROL_SOCK" ]]; then
      break
    fi
    sleep 1
  done
  [[ -S "$CONTROL_SOCK" ]] || die "server control socket missing: $CONTROL_SOCK"
  echo "zara-dev-stack: server ready on tcp://0.0.0.0:6060"
}

pair_clients() {
  echo "zara-dev-stack: pairing clients"
  zara-pair
}

start_desktop() {
  if [[ -n "$(cwd_pids 'zara[.]desktop[.]app')" ]]; then
    echo "zara-dev-stack: desktop already running"
    return 0
  fi
  [[ -f "$CLIENT_SECRETS_ENV" ]] || die "missing $CLIENT_SECRETS_ENV (pairing should have written it)"
  if [[ -z "${DISPLAY:-}" ]]; then
    DISPLAY=:0
    export DISPLAY
  fi
  : > "$DESKTOP_LOG"
  set -a
  source "$CLIENT_SECRETS_ENV"
  set +a
  setsid nohup nix develop -c zara-desktop > "$DESKTOP_LOG" 2>&1 < /dev/null &
  echo "zara-dev-stack: desktop starting (log $DESKTOP_LOG)"
  sleep 5
  if [[ -z "$(cwd_pids 'zara[.]desktop[.]app')" ]]; then
    tail -n 20 "$DESKTOP_LOG" >&2 || true
    die "desktop exited immediately"
  fi
}

cmd_server() {
  hm_off
  start_server
}

cmd_desktop() {
  hm_off
  start_server
  pair_clients
  start_desktop
}

cmd_restart() {
  local surface="${1:-all}"
  case "$surface" in
    all)
      hm_off
      stop_surface server
      stop_surface desktop
      start_server
      pair_clients
      start_desktop
      ;;
    server)
      hm_off
      stop_surface server
      start_server
      ;;
    desktop)
      stop_surface desktop
      start_desktop
      ;;
    *) die "restart: use all, server, or desktop" ;;
  esac
}

cmd_stop() {
  local surface="${1:-all}"
  case "$surface" in
    all)
      stop_surface server
      stop_surface desktop
      echo "zara-dev-stack: dev stack stopped; 'zara-dev on' restores installed mode"
      ;;
    server | desktop) stop_surface "$surface" ;;
    *) die "stop: use all, server, or desktop" ;;
  esac
}

cmd_status() {
  local unit enabled active
  for unit in "${HM_UNITS[@]}"; do
    enabled="$(systemctl --user is-enabled "$unit" 2>/dev/null || true)"
    active="$(systemctl --user is-active "$unit" 2>/dev/null || true)"
    printf '%-22s enabled=%s active=%s\n' "$unit" "${enabled:-?}" "${active:-?}"
  done
  printf '%-22s %s\n' "dev-surfaces" "$(all_pids_on_one_line || printf none)"
  if port_listening; then
    printf '%-22s listening\n' "port-6060"
  else
    printf '%-22s down\n' "port-6060"
  fi
  printf '%-22s %s\n' "config-dir" "$CONFIG_DIR"
  if [[ -e "$DEPLOY_WORKTREE/.git" ]]; then
    printf '%-22s %s\n' "deploy-worktree" "$(git -C "$DEPLOY_WORKTREE" rev-parse --short HEAD 2>/dev/null || printf '?')"
    printf '%-22s %s\n' "usb-deployed.sha" "$(cat "$DEPLOY_STATE_DIR/deployed.sha" 2>/dev/null || printf none)"
    printf '%-22s %s\n' "debug-apk" "$([[ -f "$DEBUG_APK" ]] && printf present || printf missing)"
  fi
}

resolve_adb() {
  if command -v adb >/dev/null 2>&1; then
    ADB_BIN="$(command -v adb)"
    return 0
  fi
  ADB_BIN="$(nix develop "$REPO_ROOT#android" -c bash -c 'command -v adb' 2>/dev/null | tail -n 1)"
  [[ -x "$ADB_BIN" ]] || die "adb not found on PATH nor in 'nix develop .#android'"
}

build_latest_debug_apk() {
  [[ -e "$DEPLOY_WORKTREE/.git" ]] || die "deploy worktree missing: $DEPLOY_WORKTREE"
  mkdir -p "$DEPLOY_STATE_DIR"
  exec 9>"$DEPLOY_STATE_DIR/lock"
  flock -n 9 || die "another deploy is using the worktree"
  git -C "$DEPLOY_WORKTREE" fetch --quiet "$DEPLOY_REPO_URL" "$DEPLOY_BRANCH"
  local tip head trealla_lib
  tip="$(git -C "$DEPLOY_WORKTREE" rev-parse FETCH_HEAD)"
  head="$(git -C "$DEPLOY_WORKTREE" rev-parse HEAD)"
  if [[ "$tip" == "$head" && -f "$DEBUG_APK" ]]; then
    echo "zara-dev-stack: debug APK already built for master ${tip:0:7}"
    return 0
  fi
  echo "zara-dev-stack: building debug APK for forgejo/master ${tip:0:7} (worktree at ${head:0:7})"
  git -C "$DEPLOY_WORKTREE" checkout --detach --force --quiet "$tip"
  git -C "$DEPLOY_WORKTREE" reset --hard --quiet "$tip"
  trealla_lib="$DEPLOY_WORKTREE/android/app/build/trealla"
  (
    cd "$DEPLOY_WORKTREE/android"
    ZARA_TREALLA_LIBRARY_ROOT="$trealla_lib" nix develop . -c bash ./build-trealla.sh
    ZARA_TREALLA_LIBRARY_ROOT="$trealla_lib" ZARA_ANDROID_DEBUG_KEYSTORE="$DEBUG_KEYSTORE" \
      nix develop . -c gradle --no-daemon :app:assembleDebug
  )
  [[ -f "$DEBUG_APK" ]] || die "gradle finished but $DEBUG_APK is missing"
}

install_apk_on_phone() {
  local adb_ep="$1" tip="$2" install_out install_rc=0
  if install_out="$(adb -s "$adb_ep" install -r "$DEBUG_APK" 2>&1)"; then
    echo "$install_out"
  else
    install_rc=$?
    echo "$install_out"
    if [[ "$install_out" == *INSTALL_FAILED_UPDATE_INCOMPATIBLE* ]]; then
      echo "zara-dev-stack: signature lineage mismatch; uninstalling old $ZARA_PACKAGE (app data is wiped, phone must re-pair to the server afterwards)"
      adb -s "$adb_ep" uninstall "$ZARA_PACKAGE"
      adb -s "$adb_ep" install -r "$DEBUG_APK"
    else
      die "adb install failed (rc $install_rc)"
    fi
  fi
  adb -s "$adb_ep" shell pm path "$ZARA_PACKAGE" >/dev/null
  adb -s "$adb_ep" shell monkey -p "$ZARA_PACKAGE" -c android.intent.category.LAUNCHER 1 >/dev/null 2>&1 || true
  if command -v notify-send >/dev/null 2>&1; then
    notify-send "Zara debug deployed" "forgejo/master ${tip:0:7} installed on $adb_ep" || true
  fi
}

cmd_install_debug() {
  local adb_ep pair_ep="" host
  [[ $# -ge 1 ]] || die "usage: zara-dev-stack.sh install-debug IP ADB_PORT [PAIR_PORT] | install-debug IP:ADB_PORT [IP:PAIR_PORT]"
  host="$1"
  if [[ "$host" == *:* ]]; then
    adb_ep="$host"
    if [[ $# -ge 2 ]]; then
      [[ "$2" == *:* ]] || die "pair endpoint must look like HOST:PAIR_PORT"
      pair_ep="$2"
    fi
  else
    [[ $# -ge 2 ]] || die "usage: zara-dev-stack.sh install-debug IP ADB_PORT [PAIR_PORT]"
    adb_ep="$host:$2"
    if [[ $# -ge 3 ]]; then
      pair_ep="$host:$3"
    fi
  fi
  resolve_adb
  export PATH="$(dirname "$ADB_BIN"):$PATH"
  if [[ -n "$pair_ep" ]]; then
    bash "$REPO_ROOT/scripts/pair-android.sh" "$pair_ep" "$adb_ep"
  else
    bash "$REPO_ROOT/scripts/pair-android.sh" --connect "$adb_ep"
  fi
  build_latest_debug_apk
  local tip
  tip="$(git -C "$DEPLOY_WORKTREE" rev-parse HEAD)"
  echo "zara-dev-stack: installing $DEBUG_APK on $adb_ep"
  install_apk_on_phone "$adb_ep" "$tip"
  echo "zara-dev-stack: master ${tip:0:7} debug build installed and launched on $adb_ep"
  echo "zara-dev-stack: if the app shows unpaired, run: zara-adb-pair"
}

case "${1:-help}" in
  server)
    shift
    cmd_server "$@"
    ;;
  desktop)
    shift
    cmd_desktop "$@"
    ;;
  restart)
    shift
    cmd_restart "$@"
    ;;
  stop)
    shift
    cmd_stop "$@"
    ;;
  status)
    cmd_status
    ;;
  install-debug)
    shift
    cmd_install_debug "$@"
    ;;
  help | -h | --help)
    usage
    ;;
  *)
    usage >&2
    exit 2
    ;;
esac
