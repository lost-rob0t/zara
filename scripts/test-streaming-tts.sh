#!/usr/bin/env bash
# ZARA-028: deterministic streaming TTS / persistent playback gate.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

pytest -q "$repo_root/t/test_daemon_tts_output.py"
pytest -q "$repo_root/t/test_tts_output_lifecycle.py"
pytest -q "$repo_root/t/test_wake_speaker.py"
pytest -q "$repo_root/t/test_tts_provider_recovery.py"
pytest -q "$repo_root/t/test_qwen_openai_client.py"
pytest -q "$repo_root/t/test_tts_phrase_benchmark.py"

python3 "$repo_root/scripts/benchmark-tts-phrase.py" --turns 40 --seed 7 --gate
