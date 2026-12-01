#!/usr/bin/env bash
# Push-tier daemon-lifecycle battery: the config/process/file-tool
# security scripts from the full battery's phase, run as their own CI
# job so the fast gate stays quick while these still gate every push.
set -euo pipefail

source "$(dirname "${BASH_SOURCE[0]}")/phases.sh"

run_phase "Config/process/file-tool security scripts" phase_security_scripts

gate_summary
