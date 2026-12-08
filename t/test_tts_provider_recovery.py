"""Provider-recovery regressions for daemon streaming TTS (#29)."""

from __future__ import annotations

import io
import wave

import pytest

from zara.runtime import events
from zara.runtime.bridge import RuntimeEventBus
from zara.runtime.tts_output import TtsOutputBridge
from zara.tts.engine import StreamChunk, TTSEngine


def _wav_bytes() -> bytes:
    buffer = io.BytesIO()
    with wave.open(buffer, "wb") as handle:
        handle.setnchannels(1)
        handle.setsampwidth(2)
        handle.setframerate(24000)
        handle.writeframes(b"\x00\x01" * 240)
    return buffer.getvalue()


class _Engine:
    def __init__(self) -> None:
        self.calls: list[str] = []

    async def synthesize_stream(self, text: str):
        self.calls.append(text)
        yield StreamChunk(
            provider="fake",
            audio=_wav_bytes(),
            audio_format="wav",
            first_chunk=True,
        )


@pytest.mark.asyncio
async def test_transient_engine_bootstrap_failure_recovers_on_next_turn():
    bus = RuntimeEventBus()
    published: list[events.RuntimeEvent] = []
    engine = _Engine()
    factory_calls = 0

    def factory():
        nonlocal factory_calls
        factory_calls += 1
        if factory_calls == 1:
            raise RuntimeError("temporary provider bootstrap failure")
        return engine

    bridge = TtsOutputBridge(
        subscription=bus.subscribe(),
        publish=published.append,
        engine_factory=factory,
    )

    await bridge.handle_event(
        events.AssistantDelta(
            turn_id="failed-turn",
            conversation_id="conv-29",
            text="First phrase. Second phrase. ",
        )
    )
    await bridge.handle_event(
        events.AssistantComplete(
            turn_id="failed-turn",
            conversation_id="conv-29",
            text="",
        )
    )
    await bridge.wait_for_idle()

    assert factory_calls == 1
    assert engine.calls == []

    await bridge.handle_event(
        events.AssistantDelta(
            turn_id="recovery-turn",
            conversation_id="conv-29",
            text="Recovered audio",
        )
    )
    await bridge.handle_event(
        events.AssistantComplete(
            turn_id="recovery-turn",
            conversation_id="conv-29",
            text="Recovered audio",
        )
    )
    await bridge.wait_for_idle()

    assert factory_calls == 2
    assert engine.calls == ["Recovered audio"]
    assert any(
        isinstance(event, events.AudioOutputChunk)
        and event.turn_id == "recovery-turn"
        for event in published
    )


@pytest.mark.asyncio
async def test_reset_engine_drops_cached_engine_so_provider_switch_applies_live():
    bus = RuntimeEventBus()
    published: list[events.RuntimeEvent] = []
    first_engine = _Engine()
    second_engine = _Engine()
    engines = [first_engine, second_engine]
    factory_calls = 0

    def factory():
        nonlocal factory_calls
        factory_calls += 1
        return engines[factory_calls - 1]

    bridge = TtsOutputBridge(
        subscription=bus.subscribe(),
        publish=published.append,
        engine_factory=factory,
    )

    await bridge.handle_event(
        events.AssistantDelta(
            turn_id="first-turn",
            conversation_id="conv-29",
            text="Before switch. ",
        )
    )
    await bridge.handle_event(
        events.AssistantComplete(
            turn_id="first-turn",
            conversation_id="conv-29",
            text="",
        )
    )
    await bridge.wait_for_idle()

    assert factory_calls == 1
    assert first_engine.calls == ["Before switch."]

    bridge.reset_engine()

    await bridge.handle_event(
        events.AssistantDelta(
            turn_id="second-turn",
            conversation_id="conv-29",
            text="After switch.",
        )
    )
    await bridge.handle_event(
        events.AssistantComplete(
            turn_id="second-turn",
            conversation_id="conv-29",
            text="",
        )
    )
    await bridge.wait_for_idle()

    assert factory_calls == 2
    assert second_engine.calls == ["After switch."]
    assert first_engine.calls == ["Before switch."]


def test_reset_engine_without_cached_engine_does_not_build_one():
    def factory():
        raise AssertionError("reset_engine must not build an engine")

    bridge = TtsOutputBridge(
        subscription=RuntimeEventBus().subscribe(),
        publish=lambda event: None,
        engine_factory=factory,
    )

    bridge.reset_engine()


@pytest.mark.asyncio
async def test_stream_qwen3_reuses_client_across_phrases(monkeypatch):
    constructions = []

    class _FakeStreamClient:
        def __init__(self, *args, **kwargs):
            constructions.append(self)
            self.closed = False

        async def stream_speech(self, text, voice):
            yield b"\x01\x00"

        async def close(self):
            self.closed = True

    monkeypatch.setattr(
        "zara.tts.engine.Qwen3TTSClient", _FakeStreamClient
    )
    engine = TTSEngine("qwen3", {"tts": {}})

    async for _ in engine.synthesize_stream("first phrase."):
        pass
    async for _ in engine.synthesize_stream("second phrase."):
        pass

    assert len(constructions) == 1
    await engine.close()
    assert constructions[0].closed
