#!/usr/bin/env bash
# ZARA-021: Full deterministic regression gate.
#
# Runs every test phase in fail-fast order with isolated HOME/XDG.
# One command validates the entire repository:
#
#   nix develop -c bash scripts/test-all.sh
#
# Phase composition lives here; the environment, harness, and phase
# functions are shared with scripts/test-fast.sh and
# scripts/test-security-scripts.sh through scripts/phases.sh.
#
# Output:
#   - JUnit XML at $ARTIFACT_DIR/junit.xml (pytest)
#   - Per-phase pass/fail summary on stdout
#   - Artifacts under $ARTIFACT_DIR
#
# No live microphone, desktop, provider credential, model download, or
# external network is required.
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

run_phase "Pytest suite" phase_pytest

run_phase "Config/process/file-tool security scripts" phase_security_scripts

run_phase "Deterministic latency budgets" phase_latency

run_phase "Packaging/Nix checks" phase_packaging

gate_summary
