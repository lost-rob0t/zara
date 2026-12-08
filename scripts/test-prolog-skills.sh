#!/usr/bin/env bash
# ZARA-SKILL/1 prolog skill contract gate.
#
# Pins modules/skill_registry.pl: the multifile registration surface, closed
# descriptor validation, flat catalog projections and the skill_invoke/3
# error vocabulary shared by the in-process engine and the prolog-rlm sidecar.
# Also pins the prolog-rlm bridge (vendored dependency, pack projection,
# capability-gated invocation through rlm_tool) and the dormant mode, plus the
# bundled example skill end-to-end.
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"

if [ -n "${IN_NIX_SHELL:-}" ]; then
  swipl -q -g run_tests -t halt "$repo_root/t/skill_registry.pl"
  swipl -q -g run_tests -t halt "$repo_root/t/skill_rlm_bridge.pl"
  env -u PROLOG_RLM_HOME swipl -q -g \
    "use_module('$repo_root/modules/skill_rlm_bridge'), (skill_rlm_bridge:zara_rlm_bridge_active -> halt(1) ; halt(0))" \
    -t "halt(0)"
  python -m pytest -q "$repo_root/t/test_skill_formats.py::test_bundled_example_org_skill_loads_and_runs"
else
  swipl -q -g run_tests -t halt "$repo_root/t/skill_registry.pl"
  nix develop -c swipl -q -g run_tests -t halt "$repo_root/t/skill_rlm_bridge.pl"
  swipl -q -g \
    "use_module('$repo_root/modules/skill_rlm_bridge'), (skill_rlm_bridge:zara_rlm_bridge_active -> halt(1) ; halt(0))" \
    -t "halt(0)"
  nix develop -c python -m pytest -q "$repo_root/t/test_skill_formats.py::test_bundled_example_org_skill_loads_and_runs"
fi


