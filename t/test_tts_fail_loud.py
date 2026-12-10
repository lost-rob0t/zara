"""Fail-loud regressions for daemon TTS output (#466).

Edge-tts 403 breakage produced 22 silently-swallowed WARNING logs while
the user heard nothing. The bridge must surface a bounded, redacted,
user-visible runtime error once per failed turn instead.
"""

from __future__ import annotations

import asyncio

import pytest

from zara.runtime import events
from zara.runtime.bridge import RuntimeEventBus
from zara.runtime.tts_output import TtsOutputBridge
from zara.tts.engine import StreamChunk


EDGE_403_ERROR = (
    "403, message='Invalid response status', "
    "url='wss://speech.platform.bing.com/consumer/speech/"
    "synthesize/readaloud/edge/v1?TrustedClientToken=6f5SUPERSECRET"
    "&Sec-MS-GEC=9cafeSECRET'"
)


class ErroringEngine:
    """Yields an error chunk for every phrase, like edge-tts on 403."""

    provider = "edge"

    def __init__(self, error: str = EDGE_403_ERROR) -> None:
        self.error = error
        self.calls: list[str] = []

    async def synthesize_stream(self, text: str):
        self.calls.append(text)
        yield StreamChunk(
            provider=self.provider,
            audio=b"",
            audio_format="mp3",
            error=self.error,
        )


class HeldEngine:
    """Blocks until released, then fails; deterministic cancellation."""

    provider = "edge"

    def __init__(self) -> None:
        self.release = asyncio.Event()

    async def synthesize_stream(self, text: str):
        await self.release.wait()
        yield StreamChunk(
            provider=self.provider,
            audio=b"",
            audio_format="mp3",
            error=EDGE_403_ERROR,
        )


def build_bridge(engine=None, factory=None) -> TtsOutputBridge:
    published: list[events.RuntimeEvent] = []
    bridge = TtsOutputBridge(
        subscription=RuntimeEventBus().subscribe(),
        publish=published.append,
        engine_factory=factory or (lambda: engine),
    )
    bridge.published = published
    return bridge


async def run_turn(
    bridge: TtsOutputBridge,
    turn_id: str = "turn-466",
    text: str = "First phrase. Second phrase. Third phrase.",
    conversation_id: str = "conv-466",
) -> None:
    await bridge.handle_event(
        events.AssistantDelta(
            turn_id=turn_id, conversation_id=conversation_id, text=text
        )
    )
    await bridge.handle_event(
        events.AssistantComplete(
            turn_id=turn_id, conversation_id=conversation_id, text=text
        )
    )
    await bridge.wait_for_idle()


def runtime_errors(published) -> list[events.RuntimeEvent]:
    return [event for event in published if isinstance(event, events.RuntimeError)]


@pytest.mark.asyncio
async def test_edge_403_synthesis_error_publishes_single_bounded_redacted_runtime_error():
    bridge = build_bridge(engine=ErroringEngine())
    await run_turn(bridge)

    errors = runtime_errors(bridge.published)
    assert len(errors) == 1
    error = errors[0]
    assert error.turn_id == "turn-466"
    assert error.conversation_id == "conv-466"
    assert error.reason.startswith("Voice output failed")
    assert "normal mode" in error.reason
    assert "wss://" not in error.reason
    assert "speech.platform.bing.com" not in error.reason
    assert "TrustedClientToken" not in error.reason
    assert "Sec-MS-GEC" not in error.reason
    assert "SUPERSECRET" not in error.reason
    assert len(error.reason) <= 300
    assert any(
        isinstance(event, events.AudioOutputFinished)
        for event in bridge.published
    )


@pytest.mark.asyncio
async def test_synthesis_error_published_once_per_turn_not_per_phrase():
    bridge = build_bridge(engine=ErroringEngine())
    await run_turn(bridge, text="One. Two. Three. Four. Five.")

    assert len(runtime_errors(bridge.published)) == 1


@pytest.mark.asyncio
async def test_engine_bootstrap_failure_publishes_runtime_error():
    def factory():
        raise RuntimeError("edge_tts bootstrap failed")

    bridge = build_bridge(factory=factory)
    await run_turn(bridge)

    errors = runtime_errors(bridge.published)
    assert len(errors) == 1
    assert errors[0].turn_id == "turn-466"
    assert "engine unavailable" in errors[0].reason


@pytest.mark.asyncio
async def test_synthesis_exception_publishes_runtime_error():
    class ExplodingEngine:
        provider = "edge"

        async def synthesize_stream(self, text: str):
            raise RuntimeError(
                "wss://speech.platform.bing.com?TrustedClientToken=x blew up"
            )
            yield StreamChunk(provider="edge", audio=b"", audio_format="mp3")

    bridge = build_bridge(engine=ExplodingEngine())
    await run_turn(bridge)

    errors = runtime_errors(bridge.published)
    assert len(errors) == 1
    assert "wss://" not in errors[0].reason
    assert "TrustedClientToken" not in errors[0].reason


@pytest.mark.asyncio
async def test_local_provider_failure_has_no_mode_hint():
    engine = ErroringEngine(error="GPU busy")
    engine.provider = "llamacpp"
    bridge = build_bridge(engine=engine)
    await run_turn(bridge)

    errors = runtime_errors(bridge.published)
    assert len(errors) == 1
    assert "normal mode" not in errors[0].reason
    assert "GPU busy" in errors[0].reason


@pytest.mark.asyncio
async def test_cancelled_turn_does_not_publish_runtime_error():
    engine = HeldEngine()
    bridge = build_bridge(engine=engine)
    await bridge.handle_event(
        events.AssistantDelta(
            turn_id="turn-cancel", conversation_id="conv-466", text="Slow. "
        )
    )
    await bridge.handle_event(
        events.TurnCancelled(turn_id="turn-cancel", conversation_id="conv-466")
    )
    await bridge.wait_for_idle()

    assert runtime_errors(bridge.published) == []


@pytest.mark.asyncio
async def test_errors_are_reported_for_each_failed_turn_not_only_the_first():
    bridge = build_bridge(engine=ErroringEngine())
    await run_turn(bridge, turn_id="turn-a")
    await run_turn(bridge, turn_id="turn-b")

    turn_ids = {error.turn_id for error in runtime_errors(bridge.published)}
    assert turn_ids == {"turn-a", "turn-b"}


def test_safe_error_text_redacts_urls_and_token_query_params():
    from zara.runtime.tts_output import _safe_error_text

    safe = _safe_error_text(
        "403, message='Invalid response status', "
        "url='wss://speech.platform.bing.com/v1?TrustedClientToken=abc123"
        "&Sec-MS-GEC=zzz'"
    )
    assert "wss://" not in safe
    assert "TrustedClientToken" not in safe
    assert "Sec-MS-GEC" not in safe
    assert "abc123" not in safe


def test_safe_error_text_redacts_key_value_secrets_and_bounds_length():
    from zara.runtime.tts_output import _safe_error_text

    safe = _safe_error_text("auth failed; access_token: supersecretvalue")
    assert "supersecretvalue" not in safe

    bounded = _safe_error_text("x" * 500)
    assert len(bounded) <= 200
    assert bounded.endswith("...")


def test_safe_error_text_empty_is_empty():
    from zara.runtime.tts_output import _safe_error_text

    assert _safe_error_text("") == ""
    assert _safe_error_text(None) == ""
