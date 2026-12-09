#!/usr/bin/env bash
# Bare prolog gate: the phases a KB/.zara/.prolog-only change needs.
#
#   nix develop -c bash scripts/test-prolog-gates.sh
#
# Strict subset of scripts/test-all.sh: the prolog module load, the
# resolver corpus, and the planner + prolog contract pytest files. The
# ci.yml prolog-gates job runs it when the planner selects the gate
# (kb/ci_policy.pl + modules/ci_planner.pl); python-surface changes get
# the same coverage inside the sharded suite instead.
set -euo pipefail

source "$(dirname "${BASH_SOURCE[0]}")/phases.sh"

run_phase "Prolog module load" phase_prolog_load

run_phase "Prolog resolver corpus" phase_resolver_corpus

run_phase "Planner and prolog contract tests" phase_ci_planner_contract

gate_summary
