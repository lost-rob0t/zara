"""Provider-recovery regressions for daemon streaming TTS (#29)."""

from __future__ import annotations

import asyncio
import io
import time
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
    assert any(
        isinstance(event, events.AudioOutputFinished)
        and event.turn_id == "failed-turn"
        for event in published
    )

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
async def test_reset_engine_disposes_outgoing_engine_on_bridge_loop():
    import threading

    closed = threading.Event()
    close_loops: list = []

    class _ClosableEngine(_Engine):
        async def close(self):
            close_loops.append(asyncio.get_running_loop())
            closed.set()

    engine = _ClosableEngine()
    bridge = TtsOutputBridge(
        subscription=RuntimeEventBus().subscribe(),
        publish=lambda event: None,
        engine_factory=lambda: engine,
    )
    bridge.start()
    try:
        await bridge.handle_event(
            events.AssistantDelta(
                turn_id="turn-dispose",
                conversation_id="conv-29",
                text="Warm the engine. ",
            )
        )
        await bridge.handle_event(
            events.AssistantComplete(
                turn_id="turn-dispose",
                conversation_id="conv-29",
                text="",
            )
        )
        await bridge.wait_for_idle()
        assert bridge._engine is engine

        bridge.reset_engine()
        assert closed.wait(timeout=2.0)
        assert close_loops and close_loops[0] is bridge._loop
    finally:
        bridge.stop()

    assert bridge._engine is None


@pytest.mark.asyncio
async def test_wait_for_idle_waits_for_unpublished_chunk_queues():
    from zara.runtime.tts_output import _END, _TurnAudio

    bridge = TtsOutputBridge(
        subscription=RuntimeEventBus().subscribe(),
        publish=lambda event: None,
        engine_factory=lambda: None,
    )
    state = _TurnAudio(
        turn_id="turn-unpublished", conversation_id=None, stream_id="tts-x"
    )
    pending_end: asyncio.Queue = asyncio.Queue()
    pending_end.put_nowait(_END)
    state.chunk_queues[0] = pending_end
    bridge._turns[state.turn_id] = state

    async def drain_later():
        await asyncio.sleep(0.05)
        await pending_end.get()
        state.chunk_queues.pop(0)

    drainer = asyncio.create_task(drain_later())
    began = time.monotonic()
    await bridge.wait_for_idle(timeout=2.0)
    elapsed = time.monotonic() - began
    await drainer

    assert not state.chunk_queues
    assert elapsed >= 0.04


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


@pytest.mark.asyncio
async def test_concurrent_phrase_stream_error_does_not_close_sibling_session(
    monkeypatch,
):
    constructions = []
    sibling_first_chunk = asyncio.Event()
    failing_stream_finished = asyncio.Event()

    class _FakeStreamClient:
        def __init__(self, *args, **kwargs):
            constructions.append(self)
            self.closed = False

        async def stream_speech(self, text, voice):
            if text.startswith("fail"):
                yield b"\x01\x00"
                await sibling_first_chunk.wait()
                raise RuntimeError("mid-stream provider failure")
            yield b"\x02\x00"
            sibling_first_chunk.set()
            await failing_stream_finished.wait()
            if self.closed:
                raise RuntimeError("shared session closed underneath sibling")
            yield b"\x03\x00"

        async def close(self):
            self.closed = True

    monkeypatch.setattr(
        "zara.tts.engine.Qwen3TTSClient", _FakeStreamClient
    )
    engine = TTSEngine("qwen3", {"tts": {}})

    sibling = engine.synthesize_stream("good phrase.")
    failing = engine.synthesize_stream("fail phrase.")

    first = await asyncio.wait_for(sibling.__anext__(), timeout=2.0)
    assert first.audio == b"\x02\x00"

    bad_audio = await asyncio.wait_for(failing.__anext__(), timeout=2.0)
    assert bad_audio.audio == b"\x01\x00"

    sibling_pending = asyncio.create_task(sibling.__anext__())
    await asyncio.wait_for(sibling_first_chunk.wait(), timeout=2.0)

    error_chunk = await asyncio.wait_for(failing.__anext__(), timeout=2.0)
    assert error_chunk.error
    with pytest.raises(StopAsyncIteration):
        await asyncio.wait_for(failing.__anext__(), timeout=2.0)
    failing_stream_finished.set()

    client = constructions[0]
    assert client is engine._qwen3_stream_client
    assert not client.closed

    late = await asyncio.wait_for(sibling_pending, timeout=2.0)
    assert late.error is None
    assert late.audio == b"\x03\x00"
    with pytest.raises(StopAsyncIteration):
        await asyncio.wait_for(sibling.__anext__(), timeout=2.0)

    assert client.closed
    assert engine._qwen3_stream_client is None
    assert len(constructions) == 1


@pytest.mark.asyncio
async def test_engine_close_mid_stream_keeps_error_teardown_working(monkeypatch):
    constructions = []
    hold = asyncio.Event()

    class _FakeStreamClient:
        def __init__(self, *args, **kwargs):
            constructions.append(self)
            self.closed = False

        async def stream_speech(self, text, voice):
            if text.startswith("bad"):
                raise RuntimeError("provider failure")
            yield b"\x01\x00"
            await hold.wait()
            yield b"\x02\x00"

        async def close(self):
            self.closed = True

    monkeypatch.setattr(
        "zara.tts.engine.Qwen3TTSClient", _FakeStreamClient
    )
    engine = TTSEngine("qwen3", {"tts": {}})

    held = engine.synthesize_stream("held phrase.")
    first = await asyncio.wait_for(held.__anext__(), timeout=2.0)
    assert first.audio == b"\x01\x00"

    await engine.close()

    hold.set()
    second = await asyncio.wait_for(held.__anext__(), timeout=2.0)
    assert second.audio == b"\x02\x00"
    with pytest.raises(StopAsyncIteration):
        await asyncio.wait_for(held.__anext__(), timeout=2.0)

    failing = engine.synthesize_stream("bad phrase.")
    error_chunk = await asyncio.wait_for(failing.__anext__(), timeout=2.0)
    assert error_chunk.error
    with pytest.raises(StopAsyncIteration):
        await asyncio.wait_for(failing.__anext__(), timeout=2.0)

    assert len(constructions) == 2
    assert constructions[1].closed
    assert engine._qwen3_stream_client is None
