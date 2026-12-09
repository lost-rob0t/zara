"""ZARA-028 deterministic first-phrase-to-first-audio benchmark contract."""

from __future__ import annotations

import importlib.util
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "benchmark-tts-phrase.py"


def load_benchmark():
    spec = importlib.util.spec_from_file_location("benchmark_tts_phrase", SCRIPT)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_missing_script_fails():
    assert SCRIPT.is_file(), "scripts/benchmark-tts-phrase.py is required"


def test_summarize_reports_percentiles_in_milliseconds():
    benchmark = load_benchmark()
    summary = benchmark.summarize([0.100, 0.200, 0.300, 0.400, 0.500])
    assert summary["n"] == 5
    assert summary["p50"] == pytest.approx(300.0)
    assert 100.0 <= summary["p95"] <= 500.0
    assert summary["p99"] <= 500.0


def test_summarize_empty_samples_is_zeroed():
    benchmark = load_benchmark()
    summary = benchmark.summarize([])
    assert summary == {"n": 0, "p50": 0.0, "p95": 0.0, "p99": 0.0}


def test_gate_decision_compares_p95_against_budget():
    benchmark = load_benchmark()
    within = {"n": 10, "p50": 100.0, "p95": 480.0, "p99": 490.0}
    over = {"n": 10, "p50": 100.0, "p95": 520.0, "p99": 530.0}
    assert benchmark.gate_decision(within, 500.0) is True
    assert benchmark.gate_decision(over, 500.0) is False
    assert benchmark.gate_decision({"n": 0, "p50": 0.0, "p95": 0.0, "p99": 0.0}, 500.0) is False


@pytest.mark.asyncio
async def test_benchmark_turns_drive_the_real_bridge():
    benchmark = load_benchmark()
    samples = await benchmark.run_benchmark_turns(turns=3, seed=7, phrases_per_turn=2)
    assert len(samples) == 3
    assert all(sample >= 0.0 for sample in samples)
    assert all(sample < 5.0 for sample in samples)


@pytest.mark.asyncio
async def test_gate_over_budget_fails_when_delays_exceed_budget():
    benchmark = load_benchmark()
    samples = await benchmark.run_benchmark_turns(
        turns=3, seed=7, phrases_per_turn=2,
        min_delay_ms=900.0, max_delay_ms=1200.0,
    )
    summary = benchmark.summarize(samples)
    assert benchmark.gate_decision(summary, 500.0) is False
