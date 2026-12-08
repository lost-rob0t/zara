#!/usr/bin/env bash
# ZARA-SKILL/1 prolog skill contract gate.
#
# Pins modules/skill_registry.pl: the multifile registration surface, closed
# descriptor validation, flat catalog projections and the skill_invoke/3
# error vocabulary shared by the in-process engine and the prolog-rlm sidecar.
# Also loads the bundled example skill through the python registry end-to-end.
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/.." && pwd)"

swipl -q -g run_tests -t halt "$repo_root/t/skill_registry.pl"

if [ -n "${IN_NIX_SHELL:-}" ]; then
  python -m pytest -q "$repo_root/t/test_skill_formats.py::test_bundled_example_org_skill_loads_and_runs"
else
  nix develop -c python -m pytest -q "$repo_root/t/test_skill_formats.py::test_bundled_example_org_skill_loads_and_runs"
fi

