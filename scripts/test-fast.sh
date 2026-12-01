#!/usr/bin/env bash
# Push-tier fast gate: the deterministic phases that catch developer
# mistakes in minutes, without the battery's hours.
#
#   nix develop -c bash scripts/test-fast.sh
#
# This is a strict subset of scripts/test-all.sh: the full pytest suite
# runs sharded across parallel CI jobs instead (scripts/pytest-shard.py),
# and the daemon-spawning security-script battery runs in its own job
# (scripts/test-security-scripts.sh). The full battery remains the
# ZARA-021 command and keeps gating nightly runs and releases.
set -euo pipefail

source "$(dirname "${BASH_SOURCE[0]}")/phases.sh"

run_phase "Python compile/import checks" phase_python_compile

run_phase "Generate audio fixtures" phase_generate_fixtures

run_phase "Prolog module load" phase_prolog_load

run_phase "Prolog resolver corpus" phase_resolver_corpus

run_phase "Capability plan selection" phase_capability_plans

run_phase "Server api_service providers" phase_api_service

run_phase "ZARA/1 protocol and transport" phase_zara1_protocol

run_phase "Runtime tool approvals" phase_runtime_tool_approvals

run_phase "S1-mini transcript normalizer" phase_s1_mini_normalizer

run_phase "Deterministic latency budgets" phase_latency

run_phase "Packaging/Nix checks" phase_packaging

gate_summary
