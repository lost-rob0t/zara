#!/usr/bin/env bash
# Slash-command registry and goal-store gates (issues #648/#650).
#
#   nix develop -c bash scripts/test-prolog-slash-commands.sh
#
# Covers the user-config slash_command fact kind, the canonical registry
# resolution pipeline in modules/slash_commands.pl, and the durable
# per-conversation goal store in modules/goal_store.pl.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
test_root="$(mktemp -d)"
trap 'rm -rf "$test_root"' EXIT

export XDG_CONFIG_HOME="$test_root/config"
mkdir -p "$XDG_CONFIG_HOME/zarathushtra"

swipl -q \
  -s "$repo_root/t/prolog_slash_commands.pl" \
  -g "(run_tests(slash_commands) -> halt(0) ; halt(1))" \
  -t "halt(1)"
