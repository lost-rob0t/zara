"""zara-interpret surface: symbolic turns publish resolved frames as tool events.

Pure-symbolic dialogue turns resolved IntentFrames and discarded them. The
backend now publishes ToolStarted/ToolCompleted (or ToolFailed) events named
``zara-interpret`` whose result is the canonical frame summary, so the desktop
transcript renders the same TOOL activity entry it renders for LangChain tool
calls and the ZARA/1 wire carries it through the existing tool.* codec.
"""

from __future__ import annotations

import time

import pytest

from zara.database import DatabaseManager
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRole,
    MessageStatus,
)
from zara.runtime import events
from zara.runtime.events import MAX_TOOL_RESULT_CHARS
from zara.runtime.frame_summary import format_frame_summary
from zara.runtime.frames import (
    BoolValue,
    DateTimeValue,
    DurationValue,
    FilledSlot,
    FrameStatus,
    IntentFrame,
    NumberValue,
    RefValue,
    SlotOrigin,
    TextValue,
)
from zara.runtime.pure_symbolic_backend import (
    PURE_SYMBOLIC_RENDERER,
    PureSymbolicRuntimeBackend,
    PureSymbolicTurn,
)
from zara.protocol_runtime import runtime_event_to_message
from zara.runtime.bridge import EventEnvelope

INTERPRET_TOOL_NAME = "zara-interpret"


class EventLog:
    def __init__(self) -> None:
        self.events: list[events.RuntimeEvent] = []

    def publish(self, event: events.RuntimeEvent) -> None:
        self.events.append(event)

    def interpret_events(self) -> list[events.RuntimeEvent]:
        return [
            event
            for event in self.events
            if getattr(event, "tool_name", None) == INTERPRET_TOOL_NAME
        ]


class RowOnlyEngine:
    def consult(self, path) -> None:
        return None

    def query_once(self, goal: str):
        del goal
        return {
            "Response": "Hey — what can I help with?",
            "ActTerm": "greeting",
            "ContextTerm": "[]",
            "EvidenceRef": "",
        }


class FailingEngine:
    def consult(self, path) -> None:
        return None

    def query_once(self, goal: str):
        del goal
        return None


def make_frame(
    status: FrameStatus = FrameStatus.COMPLETE,
    missing: tuple[str, ...] = (),
    alternatives: tuple[str, ...] = (),
    invalid_slot: str | None = None,
    invalid_reason: str | None = None,
    slots: tuple[FilledSlot, ...] = (),
) -> IntentFrame:
    return IntentFrame(
        intent_ns="device",
        intent_name="timer.set",
        slots=slots,
        status=status,
        missing=missing,
        alternatives=alternatives,
        invalid_slot=invalid_slot,
        invalid_reason=invalid_reason,
    )


def make_service(tmp_path) -> ConversationService:
    return ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "zara-interpret.db"))
    )


@pytest.mark.asyncio
async def test_symbolic_turn_publishes_zara_interpret_tool_events() -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend()
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        result = await backend.submit_turn(
            "timer for 5 minutes",
            turn_id="turn-interpret-1",
            conversation_id="conversation-interpret",
        )
        resolved = backend._engine.resolve_frames(
            "timer for 5 minutes", "conversation"
        )
    finally:
        await backend.stop()

    interpret = log.interpret_events()
    assert [type(event) for event in interpret] == [
        events.ToolStarted,
        events.ToolCompleted,
    ]
    started, completed = interpret
    assert started.tool_name == INTERPRET_TOOL_NAME
    assert started.turn_id == "turn-interpret-1"
    assert started.conversation_id == "conversation-interpret"
    assert started.tool_run_id
    assert completed.tool_name == INTERPRET_TOOL_NAME
    assert completed.tool_run_id == started.tool_run_id
    assert completed.turn_id == "turn-interpret-1"
    assert completed.success is True
    assert completed.result == format_frame_summary(resolved)
    assert completed.result == "complete, device:timer.set, duration=300s"

    assert result.response == (
        "That action needs capability-checked execution before I can report success."
    )
    assert result.metadata["route"] == "pure_symbolic"
    assert result.metadata["response_act"].startswith("dispatch_required(")
    assert result.metadata["renderer"] == PURE_SYMBOLIC_RENDERER
    assert result.metadata["provider_calls"] == 0
    assert result.metadata["model_calls"] == 0
    assert result.tool_results == ()


@pytest.mark.asyncio
async def test_unparsed_utterance_completes_with_empty_frame_summary() -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend()
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        result = await backend.submit_turn(
            "quux flarble snorple",
            turn_id="turn-interpret-2",
            conversation_id="conversation-interpret",
        )
    finally:
        await backend.stop()

    interpret = log.interpret_events()
    assert [type(event) for event in interpret] == [
        events.ToolStarted,
        events.ToolCompleted,
    ]
    completed = interpret[1]
    assert completed.result == ""
    assert result.metadata["response_act"] == "unsupported"


@pytest.mark.asyncio
async def test_oversized_frame_summary_is_capped_to_tool_result_limit() -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend()
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        await backend.submit_turn(
            "search " + "a" * 300,
            turn_id="turn-interpret-3",
            conversation_id="conversation-interpret",
        )
    finally:
        await backend.stop()

    completed = log.interpret_events()[1]
    assert type(completed) is events.ToolCompleted
    assert completed.result.startswith("complete, web:search, query=aaa")
    assert len(completed.result) == MAX_TOOL_RESULT_CHARS


@pytest.mark.asyncio
async def test_frame_summary_unavailable_publishes_tool_failed_and_turn_completes() -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend(engine_factory=RowOnlyEngine)
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        result = await backend.submit_turn(
            "hello",
            turn_id="turn-interpret-4",
            conversation_id="conversation-interpret",
        )
    finally:
        await backend.stop()

    interpret = log.interpret_events()
    assert [type(event) for event in interpret] == [
        events.ToolStarted,
        events.ToolFailed,
    ]
    started, failed = interpret
    assert started.tool_run_id == failed.tool_run_id
    assert failed.reason == "frame summary unavailable"
    assert failed.result == ""
    assert result.response == "Hey — what can I help with?"
    assert result.metadata["response_act"] == "greeting"


@pytest.mark.asyncio
async def test_resolution_failure_publishes_tool_failed_and_turn_completes() -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend(engine_factory=FailingEngine)
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        result = await backend.submit_turn(
            "hello",
            turn_id="turn-interpret-5",
            conversation_id="conversation-interpret",
        )
    finally:
        await backend.stop()

    interpret = log.interpret_events()
    assert [type(event) for event in interpret] == [
        events.ToolStarted,
        events.ToolFailed,
    ]
    failed = interpret[1]
    assert failed.reason == "frame resolution unavailable"
    assert result.response == (
        "I couldn't render that symbolic response. No model or provider was used."
    )
    assert result.metadata["response_act"] == "error(renderer_unavailable)"


@pytest.mark.asyncio
async def test_custom_resolver_without_frames_publishes_no_interpret_events() -> None:
    class MinimalEngine:
        def consult(self, path) -> None:
            return None

    log = EventLog()
    backend = PureSymbolicRuntimeBackend(
        engine_factory=MinimalEngine,
        turn_resolver=lambda _engine, _text: PureSymbolicTurn(
            "Hello from symbols.", "greeting", "[]"
        ),
    )
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        result = await backend.submit_turn(
            "hello",
            turn_id="turn-interpret-6",
            conversation_id="conversation-interpret",
        )
    finally:
        await backend.stop()

    assert log.events == []
    assert result.response == "Hello from symbols."


def test_wire_carries_zara_interpret_events() -> None:
    started = events.ToolStarted(
        turn_id="turn-interpret-1",
        conversation_id="conversation-interpret",
        label=INTERPRET_TOOL_NAME,
        tool_run_id="zara-interpret-abc123",
        tool_name=INTERPRET_TOOL_NAME,
    )
    completed = events.ToolCompleted(
        turn_id="turn-interpret-1",
        conversation_id="conversation-interpret",
        label=INTERPRET_TOOL_NAME,
        tool_run_id="zara-interpret-abc123",
        tool_name=INTERPRET_TOOL_NAME,
        success=True,
        result="complete, device:timer.set, duration=300s",
    )
    started_message = runtime_event_to_message(
        EventEnvelope(sequence=1, occurred_at=time.time(), event=started),
        message_id="wire-1",
        timestamp_ns=1,
        negotiated_version=3,
    )
    completed_message = runtime_event_to_message(
        EventEnvelope(sequence=2, occurred_at=time.time(), event=completed),
        message_id="wire-2",
        timestamp_ns=2,
        negotiated_version=3,
    )
    assert started_message.type == "tool.started"
    assert started_message.body == {
        "tool_run_id": "zara-interpret-abc123",
        "tool_name": INTERPRET_TOOL_NAME,
    }
    assert completed_message.type == "tool.completed"
    assert completed_message.body == {
        "tool_run_id": "zara-interpret-abc123",
        "tool_name": INTERPRET_TOOL_NAME,
        "success": True,
        "result": "complete, device:timer.set, duration=300s",
    }


@pytest.mark.asyncio
async def test_desktop_transcript_renders_emitted_zara_interpret_events(
    tmp_path,
) -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend()
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        await backend.submit_turn(
            "hello",
            turn_id="turn-desktop-1",
            conversation_id=None,
        )
    finally:
        await backend.stop()

    service = make_service(tmp_path)
    state = service.create_conversation()
    for event in log.interpret_events():
        applied = service.apply_event(event)
        assert applied is not None

    tools = [
        message for message in state.messages if message.role is MessageRole.TOOL
    ]
    assert len(tools) == 1
    tool = tools[0]
    assert tool.content.startswith("zara-interpret:")
    assert tool.content == "zara-interpret: complete, conversation:greet"
    assert tool.status is MessageStatus.COMPLETE
    assert tool.turn_id == "turn-desktop-1"
    assert tool.tool_run_id == log.interpret_events()[0].tool_run_id


@pytest.mark.asyncio
async def test_desktop_transcript_renders_interpret_failure_entry(tmp_path) -> None:
    log = EventLog()
    backend = PureSymbolicRuntimeBackend(engine_factory=FailingEngine)
    backend.bind_event_publisher(log.publish)
    await backend.start()
    try:
        await backend.submit_turn(
            "hello",
            turn_id="turn-desktop-2",
            conversation_id=None,
        )
    finally:
        await backend.stop()

    service = make_service(tmp_path)
    state = service.create_conversation()
    for event in log.interpret_events():
        service.apply_event(event)

    tools = [
        message for message in state.messages if message.role is MessageRole.TOOL
    ]
    assert len(tools) == 1
    assert tools[0].content == "zara-interpret: failed"
    assert tools[0].status is MessageStatus.ERROR


def test_format_frame_summary_is_deterministic() -> None:
    slots = (
        FilledSlot(
            name="duration",
            value=DurationValue(seconds=300),
            origin=SlotOrigin.UTTERANCE,
        ),
        FilledSlot(
            name="label", value=TextValue(text="tea"), origin=SlotOrigin.UTTERANCE
        ),
    )
    frames = [
        make_frame(slots=slots),
        IntentFrame(
            intent_ns="app",
            intent_name="open",
            slots=(
                FilledSlot(
                    name="target",
                    value=RefValue(kind="app_alias", id="firefox"),
                    origin=SlotOrigin.UTTERANCE,
                ),
            ),
            status=FrameStatus.COMPLETE,
        ),
    ]
    assert format_frame_summary(frames) == format_frame_summary(frames)
    assert format_frame_summary(frames) == (
        "complete, device:timer.set, duration=300s, label=tea\n"
        "complete, app:open, target=app_alias:firefox"
    )


def test_format_frame_summary_handles_empty_frames() -> None:
    assert format_frame_summary([]) == ""
    assert format_frame_summary(()) == ""


def test_format_frame_summary_handles_missing_slot_frame() -> None:
    frame = make_frame(
        status=FrameStatus.MISSING,
        missing=("duration", "label"),
        slots=(),
    )
    assert (
        format_frame_summary([frame]) == "missing, device:timer.set, missing=duration;label"
    )


def test_format_frame_summary_handles_invalid_frame() -> None:
    frame = make_frame(
        status=FrameStatus.INVALID,
        invalid_slot="duration",
        invalid_reason="negative",
    )
    assert (
        format_frame_summary([frame]) == "invalid, device:timer.set, invalid=duration:negative"
    )


def test_format_frame_summary_handles_ambiguous_frame() -> None:
    frame = make_frame(
        status=FrameStatus.AMBIGUOUS,
        alternatives=("spotify", "youtube"),
    )
    assert (
        format_frame_summary([frame])
        == "ambiguous, device:timer.set, alternatives=spotify;youtube"
    )


def test_format_frame_summary_handles_cancelled_frame() -> None:
    frame = make_frame(status=FrameStatus.CANCELLED)
    assert format_frame_summary([frame]) == "cancelled, device:timer.set"


def test_format_frame_summary_keeps_typed_value_repr_compact() -> None:
    frames = [
        IntentFrame(
            intent_ns="message",
            intent_name="send",
            slots=(
                FilledSlot(
                    name="contact",
                    value=RefValue(kind="contact", id="alice"),
                    origin=SlotOrigin.UTTERANCE,
                ),
                FilledSlot(
                    name="message",
                    value=TextValue(text="hi there"),
                    origin=SlotOrigin.UTTERANCE,
                ),
            ),
            status=FrameStatus.COMPLETE,
        ),
        IntentFrame(
            intent_ns="device",
            intent_name="alarm",
            slots=(
                FilledSlot(
                    name="when",
                    value=DateTimeValue(2026, 12, 13, 9, 30, 0),
                    origin=SlotOrigin.UTTERANCE,
                ),
                FilledSlot(
                    name="count", value=NumberValue(value=3), origin=SlotOrigin.DEFAULT
                ),
                FilledSlot(
                    name="enabled", value=BoolValue(value=True), origin=SlotOrigin.DEFAULT
                ),
            ),
            status=FrameStatus.COMPLETE,
        ),
    ]
    assert format_frame_summary(frames) == (
        "complete, message:send, contact=contact:alice, message=hi there\n"
        "complete, device:alarm, when=2026-12-13T09:30:00, count=3, enabled=true"
    )


def test_format_frame_summary_raises_on_unknown_slot_value() -> None:
    frame = IntentFrame(
        intent_ns="device",
        intent_name="timer.set",
        slots=(
            FilledSlot(name="duration", value=object(), origin=SlotOrigin.UTTERANCE),
        ),
    )
    with pytest.raises(ValueError):
        format_frame_summary([frame])
