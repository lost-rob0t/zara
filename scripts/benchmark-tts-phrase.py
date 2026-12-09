"""Deterministic first-phrase-to-first-audio benchmark for ZARA-028.

Drives the real ``TtsOutputBridge`` end-to-end (delta phrase cutting,
pipelined synthesis, PCM decode, ordered publish) with seeded fake engines
supplying audio and bounded per-phrase delays. The measured percentiles
cover pipeline-induced latency only: provider TTFB and hardware soak
evidence belong to ZARA-030 (Forgejo #402). Metrics carry durations, never
transcript text or audio bytes.
"""

from __future__ import annotations

import argparse
import asyncio
import io
import json
import random
import sys
import wave
from collections import deque
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))

from zara.runtime import events  # noqa: E402
from zara.runtime.bridge import RuntimeEventBus  # noqa: E402
from zara.runtime.tts_output import TtsOutputBridge  # noqa: E402
from zara.tts.engine import StreamChunk  # noqa: E402

BUDGET_MS_DEFAULT = 500.0
PHRASES = [
    "The quick brown fox jumps over the lazy dog. ",
    "Streaming synthesis starts before the answer completes. ",
    "Phrase boundaries keep the audio pipeline fed. ",
    "Bounded queues protect the daemon from slow clients. ",
]


def _wav_bytes(samples: int = 480) -> bytes:
    buffer = io.BytesIO()
    with wave.open(buffer, "wb") as handle:
        handle.setnchannels(1)
        handle.setsampwidth(2)
        handle.setframerate(24000)
        handle.writeframes(b"\x00\x01" * samples)
    return buffer.getvalue()


class DelayedStreamEngine:
    """Fake streaming engine with seeded per-phrase synthesis delay."""

    def __init__(
        self,
        rng: random.Random,
        min_delay_ms: float = 20.0,
        max_delay_ms: float = 80.0,
        audio: bytes | None = None,
    ) -> None:
        self._rng = rng
        self._min_delay_ms = min_delay_ms
        self._max_delay_ms = max_delay_ms
        self._audio = audio if audio is not None else _wav_bytes()

    async def synthesize_stream(self, text: str):
        await asyncio.sleep(self._rng.uniform(self._min_delay_ms, self._max_delay_ms) / 1000.0)
        yield StreamChunk(
            provider="fake",
            audio=self._audio,
            audio_format="wav",
            first_chunk=True,
        )


async def run_benchmark_turns(
    turns: int,
    seed: int,
    phrases_per_turn: int,
    min_delay_ms: float = 20.0,
    max_delay_ms: float = 80.0,
) -> list[float]:
    """Run ``turns`` multi-phrase turns through the real bridge and return
    the first-phrase-to-first-audio durations in seconds."""
    rng = random.Random(seed)
    engine = DelayedStreamEngine(rng, min_delay_ms, max_delay_ms)
    bus = RuntimeEventBus()
    bridge = TtsOutputBridge(
        subscription=bus.subscribe(),
        publish=lambda _event: None,
        engine_factory=lambda: engine,
        sample_rate=24000,
    )
    for index in range(turns):
        turn_id = f"bench-{index}"
        text = "".join(PHRASES[index % len(PHRASES)] for _ in range(phrases_per_turn))
        await bridge.handle_event(
            events.AssistantDelta(
                turn_id=turn_id, conversation_id="bench", text=text
            )
        )
        await bridge.handle_event(
            events.AssistantComplete(turn_id=turn_id, conversation_id="bench", text="")
        )
        await bridge.wait_for_idle()
    return list(bridge.first_audio_samples)


def percentile(sorted_samples_ms: list[float], pct: float) -> float:
    if not sorted_samples_ms:
        return 0.0
    rank = (len(sorted_samples_ms) - 1) * pct / 100.0
    lower = int(rank)
    upper = min(lower + 1, len(sorted_samples_ms) - 1)
    fraction = rank - lower
    return sorted_samples_ms[lower] * (1.0 - fraction) + sorted_samples_ms[upper] * fraction


def summarize(samples_seconds: list[float]) -> dict:
    samples_ms = sorted(sample * 1000.0 for sample in samples_seconds)
    return {
        "n": len(samples_ms),
        "p50": round(percentile(samples_ms, 50), 2),
        "p95": round(percentile(samples_ms, 95), 2),
        "p99": round(percentile(samples_ms, 99), 2),
    }


def gate_decision(summary: dict, budget_ms: float) -> bool:
    return summary["n"] > 0 and summary["p95"] <= budget_ms


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Deterministic first-phrase-to-first-audio benchmark (ZARA-028)"
    )
    parser.add_argument("--turns", type=int, default=100)
    parser.add_argument("--phrases-per-turn", type=int, default=3)
    parser.add_argument("--seed", type=int, default=7)
    parser.add_argument(
        "--min-delay-ms", type=float, default=20.0,
        help="minimum fake per-phrase synthesis delay",
    )
    parser.add_argument(
        "--max-delay-ms", type=float, default=80.0,
        help="maximum fake per-phrase synthesis delay",
    )
    parser.add_argument(
        "--budget-ms", type=float, default=BUDGET_MS_DEFAULT,
        help="first-phrase-to-first-audio p95 budget in milliseconds",
    )
    parser.add_argument(
        "--gate", action="store_true",
        help="exit non-zero when p95 exceeds the budget",
    )
    parser.add_argument("--json", action="store_true", help="emit machine-readable JSON")
    args = parser.parse_args(argv)

    samples = asyncio.run(
        run_benchmark_turns(
            turns=args.turns,
            seed=args.seed,
            phrases_per_turn=args.phrases_per_turn,
            min_delay_ms=args.min_delay_ms,
            max_delay_ms=args.max_delay_ms,
        )
    )
    summary = summarize(samples)
    passed = gate_decision(summary, args.budget_ms)
    if args.json:
        print(json.dumps({"summary": summary, "budget_ms": args.budget_ms, "gate_pass": passed}))
    else:
        print(
            "first-phrase-to-first-audio: n={n} p50={p50:.1f}ms "
            "p95={p95:.1f}ms p99={p99:.1f}ms budget={budget:.0f}ms".format(
                budget=args.budget_ms, **summary
            )
        )
    if args.gate and not passed:
        print(
            f"GATE FAIL: p95 {summary['p95']:.1f}ms exceeds budget {args.budget_ms:.0f}ms",
            file=sys.stderr,
        )
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
