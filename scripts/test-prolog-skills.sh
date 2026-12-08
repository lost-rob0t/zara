#!/usr/bin/env bash
# ZARA-SKILL/1 prolog skill contract gate.
#
# Pins modules/skill_registry.pl: the multifile registration surface, closed
# descriptor validation, flat catalog projections and the skill_invoke/3
# error vocabulary shared by the in-process engine and the prolog-rlm sidecar.
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"

swipl -q -g run_tests -t halt "$repo_root/t/skill_registry.pl"
