"""Reasoning capture, assistant.thought wire contract, desktop streaming.

Covers the runtime half of Forgejo #471 (provider reasoning is silently
dropped in ``_content_text``; reasoning needs a lifecycle vocabulary), the
#643 pinned wire contract (new server event ``assistant.thought`` with a
bounded ``{text}`` delta, gated to protocol-v3 peers per the #639 floor),
and #651 (desktop streams nothing: assistant text must render
progressively, expanded thinking blocks must stream live, and multi-leg
turns must stream into a new assistant bubble per leg).
"""

from __future__ import annotations

import asyncio
import os
import time

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from langchain_core.messages import AIMessageChunk, HumanMessage

from zara.agent import stream_events
from zara.agent.graph import create_agent_node
from zara.database import DatabaseManager
from zara.desktop.chat_widgets import (
    ActivitySummaryRow,
    MessageWidget,
    activity_summary_label,
    turn_activity_counts,
)
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.windows import QuickCopilotWindow
from zara.protocol import (
    ProtocolLimits,
    ProtocolMessage,
    decode_message,
    encode_message,
)
from zara.protocol_runtime import RuntimeCodecError, runtime_event_to_message
from zara.runtime import events
from zara.runtime.backend import LangGraphRuntimeBackend
from zara.runtime.bridge import EventEnvelope
from zara.runtime.commands import CommandReceipt
from zara.zmq_transport import TransportConfig, ZmqZaraClient
from t.test_quick_copilot import FakeBridge, app
from t.test_transcript_expansion import (
    WidgetHost,
    make_renderer,
    start_stream_turn,
    tool_record,
)


def zmq_context():
    import zmq

    return zmq.Context()


# ---------------------------------------------------------------------------
# Fakes


class RecordingPublisher:
    def __init__(self):
        self.events = []

    def __call__(self, event) -> None:
        self.events.append(event)

    def of(self, event_type):
        return [event for event in self.events if isinstance(event, event_type)]


class FakeRegistry:
    def to_langchain_tools(self):
        return []


class FakeStreamingLLM:
    """Streams fixed AIMessageChunks; counts calls."""

    def __init__(self, chunks):
        self.chunks = chunks
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        for chunk in self.chunks:
            yield chunk


def text_chunk(text):
    return AIMessageChunk(content=text)


def thinking_chunk(text):
    """Anthropic-style hidden reasoning content block."""
    return AIMessageChunk(
        content=[{"type": "thinking", "thinking": text, "signature": "sig"}]
    )


def reasoning_content_chunk(text):
    """DeepSeek-style reasoning carried in additional_kwargs."""
    return AIMessageChunk(content="", additional_kwargs={"reasoning_content": text})


async def stream_events_for(chunks):
    recorder = RecordingPublisher()
    node = create_agent_node(
        FakeStreamingLLM(chunks), FakeRegistry(), stream_publisher=recorder
    )
    await node(
        {
            "messages": [HumanMessage(content="hi")],
            "step_count": 0,
            "turn_id": "turn-thought",
            "conversation_id": "conv-thought",
        }
    )
    return recorder


# ---------------------------------------------------------------------------
# Runtime capture: provider reasoning is no longer dropped (#471 runtime)


@pytest.mark.asyncio
async def test_anthropic_thinking_blocks_capture_as_thought_deltas():
    recorder = await stream_events_for(
        [
            thinking_chunk("Let me think. "),
            thinking_chunk("Almost there. "),
            text_chunk("Hello."),
        ]
    )

    assert [event.text for event in recorder.of(stream_events.ThoughtDelta)] == [
        "Let me think. ",
        "Almost there. ",
    ]
    assert [event.text for event in recorder.of(stream_events.TextDelta)] == [
        "Hello."
    ]
    # Reasoning never leaks into the user-facing aggregate.
    completed = recorder.of(stream_events.Completed)
    assert completed and completed[0].full_text == "Hello."


@pytest.mark.asyncio
async def test_reasoning_content_kwargs_capture_as_thought_deltas():
    recorder = await stream_events_for(
        [
            reasoning_content_chunk(" weighing "),
            reasoning_content_chunk(" options. "),
            text_chunk("Answer: 4."),
        ]
    )

    assert [event.text for event in recorder.of(stream_events.ThoughtDelta)] == [
        " weighing ",
        " options. ",
    ]
    assert [event.text for event in recorder.of(stream_events.TextDelta)] == [
        "Answer: 4."
    ]


@pytest.mark.asyncio
async def test_both_reasoning_shapes_on_one_chunk_join_one_delta():
    recorder = await stream_events_for(
        [
            AIMessageChunk(
                content=[{"type": "thinking", "thinking": " block"}],
                additional_kwargs={"reasoning_content": "kwargs "},
            ),
            text_chunk("done."),
        ]
    )

    assert [event.text for event in recorder.of(stream_events.ThoughtDelta)] == [
        "kwargs  block"
    ]


@pytest.mark.asyncio
async def test_thought_closes_before_text_and_tool_lifecycle():
    recorder = await stream_events_for(
        [
            thinking_chunk("plan the call "),
            AIMessageChunk(
                content="",
                tool_call_chunks=[
                    {"name": "calc", "args": '{"a": ', "id": "c1", "index": 0}
                ],
            ),
            AIMessageChunk(
                content="",
                tool_call_chunks=[
                    {"name": "", "args": "2}", "id": "", "index": 0}
                ],
            ),
        ]
    )

    kinds = [type(event) for event in recorder.events]
    assert kinds.index(stream_events.ThoughtCompleted) < kinds.index(
        stream_events.ToolCallStarted
    ), "the reasoning segment closes before tool activity begins"


@pytest.mark.asyncio
async def test_thought_closes_at_leg_completion_when_reasoning_runs_to_the_end():
    recorder = await stream_events_for([thinking_chunk("only thinking ")])

    assert recorder.of(stream_events.ThoughtDelta)
    assert recorder.of(stream_events.ThoughtCompleted)
    assert recorder.of(stream_events.Completed)


@pytest.mark.asyncio
async def test_non_reasoning_stream_emits_no_thought_events():
    recorder = await stream_events_for([text_chunk("One. "), text_chunk("Two.")])

    assert recorder.of(stream_events.ThoughtDelta) == []
    assert recorder.of(stream_events.ThoughtCompleted) == []


@pytest.mark.asyncio
async def test_text_content_blocks_still_stream_as_text():
    """Mixed content-block lists keep their typed text blocks (the merge of
    list+str chunk content produces bare-string text blocks too)."""
    recorder = await stream_events_for(
        [
            AIMessageChunk(content=[{"type": "text", "text": "Block one. "}]),
            AIMessageChunk(content=[{"type": "text", "text": "Block two."}]),
        ]
    )

    assert [event.text for event in recorder.of(stream_events.TextDelta)] == [
        "Block one. ",
        "Block two.",
    ]
    assert recorder.of(stream_events.Completed)[0].full_text == "Block one. Block two."


# ---------------------------------------------------------------------------
# Runtime event vocabulary + bounds


def test_reasoning_delta_bounds_its_text():
    oversized = events.ReasoningDelta(turn_id="t", text="x" * (events.MAX_THOUGHT_CHARS + 500))
    assert len(oversized.text) == events.MAX_THOUGHT_CHARS


def test_reasoning_events_reuse_the_runtime_base():
    for event in (
        events.ReasoningStarted(turn_id="t"),
        events.ReasoningDelta(turn_id="t", text="…"),
        events.ReasoningCompleted(turn_id="t"),
    ):
        assert isinstance(event, events.RuntimeEvent)
        assert event.turn_id == "t"


# ---------------------------------------------------------------------------
# Backend mapping: stream events become the reasoning lifecycle


def test_backend_maps_thought_stream_to_reasoning_lifecycle():
    published = []
    backend = LangGraphRuntimeBackend()
    backend.bind_event_publisher(published.append)
    publish = backend._stream_publisher("turn-t", "conv-t")

    publish(stream_events.ThoughtDelta(text="one "))
    publish(stream_events.ThoughtDelta(text="two"))
    publish(stream_events.ThoughtCompleted())
    # A stray second close must not fabricate a second completion.
    publish(stream_events.ThoughtCompleted())
    publish(stream_events.SentenceReady(text="Answer. ", is_final=False))
    publish(stream_events.Completed(full_text="Answer. "))

    kinds = [type(event) for event in published]
    assert kinds == [
        events.ReasoningStarted,
        events.ReasoningDelta,
        events.ReasoningDelta,
        events.ReasoningCompleted,
        events.AssistantStarted,
        events.AssistantDelta,
        events.AssistantComplete,
    ]
    assert [event.text for event in published if isinstance(event, events.ReasoningDelta)] == [
        "one ",
        "two",
    ]


def test_backend_reasoning_events_carry_turn_correlation():
    published = []
    backend = LangGraphRuntimeBackend()
    backend.bind_event_publisher(published.append)
    publish = backend._stream_publisher("turn-corr", "conv-corr")

    publish(stream_events.ThoughtDelta(text="hmm "))

    for event in published:
        assert event.turn_id == "turn-corr"
        assert event.conversation_id == "conv-corr"
        assert event.label == "agent"


# ---------------------------------------------------------------------------
# Wire contract: assistant.thought is v3-gated (#643/#639)


def thought_envelope(event):
    return EventEnvelope(sequence=7, occurred_at=0.0, event=event)


def test_reasoning_delta_encodes_as_assistant_thought_for_v3_peers():
    message = runtime_event_to_message(
        thought_envelope(
            events.ReasoningDelta(
                turn_id="turn-w", conversation_id="conv-w", text="partial thought"
            )
        ),
        message_id="msg-thought-1",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert message.type == "assistant.thought"
    assert message.body == {"text": "partial thought"}
    assert message.turn_id == "turn-w"
    assert message.conversation_id == "conv-w"


@pytest.mark.parametrize(
    "event",
    [
        events.ReasoningStarted(turn_id="turn-w"),
        events.ReasoningDelta(turn_id="turn-w", text="partial"),
        events.ReasoningCompleted(turn_id="turn-w"),
    ],
    ids=["started", "delta", "completed"],
)
def test_reasoning_vocabulary_never_reaches_v2_floor_peers(event):
    with pytest.raises(RuntimeCodecError):
        runtime_event_to_message(
            thought_envelope(event),
            message_id="msg-floor-1",
            timestamp_ns=0,
            negotiated_version=2,
        )


def test_reasoning_lifecycle_boundaries_stay_in_process():
    for version in (2, 3):
        for event in (
            events.ReasoningStarted(turn_id="turn-w"),
            events.ReasoningCompleted(turn_id="turn-w"),
        ):
            with pytest.raises(RuntimeCodecError):
                runtime_event_to_message(
                    thought_envelope(event),
                    message_id="msg-1",
                    timestamp_ns=0,
                    negotiated_version=version,
                )


def test_assistant_thought_round_trips_the_protocol_frames():
    message = runtime_event_to_message(
        thought_envelope(
            events.ReasoningDelta(turn_id="turn-w", text="thinking…\nstill")
        ),
        message_id="msg-round-1",
        timestamp_ns=12,
        negotiated_version=3,
    )
    frames = encode_message(message, limits=ProtocolLimits())
    decoded = decode_message(frames, limits=ProtocolLimits())
    assert decoded.message.type == "assistant.thought"
    assert decoded.message.body == {"text": "thinking…\nstill"}


def test_assistant_thought_wire_body_is_bounded():
    message = runtime_event_to_message(
        thought_envelope(
            events.ReasoningDelta(
                turn_id="turn-w", text="x" * (events.MAX_THOUGHT_CHARS * 4)
            )
        ),
        message_id="msg-bound-1",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert len(message.body["text"]) == events.MAX_THOUGHT_CHARS


def test_assistant_thought_wire_strips_dangerous_control_characters():
    """A provider emitting e.g. \\x0b must not cost every peer the delta:
    the wire codec strips dangerous control characters instead of raising,
    while tab/LF/CR survive for verbatim reasoning display."""
    message = runtime_event_to_message(
        thought_envelope(
            events.ReasoningDelta(
                turn_id="turn-w",
                text="step\x0btwo\x7fver" + "\t" + "here" + "\n" + "still" + "\r" + "end",
            )
        ),
        message_id="msg-strip-1",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert message.body == {"text": "steptwover\there\nstill\rend"}


def test_assistant_thought_wire_bounding_holds_after_stripping():
    # The ReasoningDelta dataclass bounds the raw text first (control chars
    # included), so stripping leaves exactly half of the raw characters.
    noisy = "x\x0b" * events.MAX_THOUGHT_CHARS
    message = runtime_event_to_message(
        thought_envelope(events.ReasoningDelta(turn_id="turn-w", text=noisy)),
        message_id="msg-strip-2",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert message.body["text"] == "x" * (events.MAX_THOUGHT_CHARS // 2)
    assert all(
        character in "\t\n\r" or (ord(character) >= 0x20 and ord(character) != 0x7F)
        for character in message.body["text"]
    )


def test_desktop_client_decodes_assistant_thought_delta():
    context = zmq_context()
    client = ZmqZaraClient(
        "inproc://reasoning-decode-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=2)
    try:
        client._publish_runtime_event(
            ProtocolMessage(
                type="assistant.thought",
                id="event-thought",
                timestamp_ns=1,
                payload_count=0,
                turn_id="turn-z",
                conversation_id="conversation-z",
                seq=3,
                body={"text": "remote reasoning"},
            )
        )
        envelope = subscription.get(timeout=0.05)
        assert isinstance(envelope.event, events.ReasoningDelta)
        assert envelope.event.text == "remote reasoning"
        assert envelope.event.turn_id == "turn-z"
    finally:
        client.close(timeout=0.1)
        context.term()


# ---------------------------------------------------------------------------
# Desktop reduction: reasoning events become durable thought rows


def make_service(tmp_path, name="reasoning.db"):
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / name)))
    state = service.create_conversation("Reasoning")
    return service, state


def start_turn(service, state, conversation_id, *, request_id="req-r", turn_id="turn-r"):
    service.add_user_message(conversation_id, "think for me", request_id=request_id)
    service.bind_receipt(CommandReceipt(request_id=request_id, turn_id=turn_id))
    service.apply_event(
        events.TurnStarted(conversation_id=conversation_id, turn_id=turn_id)
    )


def reasoning_turn(service, state, conversation_id, turn_id="turn-r"):
    def started():
        return service.apply_event(
            events.ReasoningStarted(conversation_id=conversation_id, turn_id=turn_id)
        )

    def delta(text):
        return service.apply_event(
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id=turn_id, text=text
            )
        )

    def completed():
        return service.apply_event(
            events.ReasoningCompleted(conversation_id=conversation_id, turn_id=turn_id)
        )

    return started, delta, completed


def thought_rows(state, turn_id="turn-r"):
    return [
        message
        for message in state.messages
        if message.role is MessageRole.TOOL
        and message.content.startswith("Thought: ")
        and (turn_id is None or message.turn_id == turn_id)
    ]


def test_reasoning_events_reduce_into_one_streaming_thought_row(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, completed = reasoning_turn(service, state, conversation_id)

    update = started()
    assert update is not None
    thought = thought_rows(state)[0]
    assert thought.status is MessageStatus.STREAMING
    assert thought.content == "Thought: "

    delta("first ")
    delta("second")
    assert thought.content == "Thought: first second"
    assert thought.status is MessageStatus.STREAMING

    completed()
    assert thought.status is MessageStatus.COMPLETE
    assert thought.content == "Thought: first second"

    # Streaming deltas defer durable writes like assistant deltas do; the
    # completed boundary persists immediately.
    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "reasoning.db"))
    ).get_state(conversation_id)
    assert thought_rows(reloaded)[0].content == "Thought: first second"


def test_production_delivery_path_reduces_thoughts_into_durable_rows(tmp_path):
    """Pin the production in-process delivery path — backend publisher →
    QtRuntimeBridge envelope → ConversationService reduction — so a future
    reroute through the wire codec cannot silently strand thought rows:
    ReasoningStarted/Completed raise on encode and would never arrive."""
    from PySide6.QtCore import QObject, Slot

    from zara.desktop.qt_bridge import QtRuntimeBridge
    from zara.runtime import bridge as runtime_bridge

    service, state = make_service(tmp_path, name="delivery.db")
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id, request_id="req-live", turn_id="turn-live")

    qt_app = app()
    envelopes: list[EventEnvelope] = []

    class EnvelopeSink(QObject):
        @Slot(object)
        def on_envelope(self, envelope) -> None:
            envelopes.append(envelope)
            service.apply_event(envelope.event)

    class HostWithoutBus:
        """The desktop host owns no bus of its own: the bridge subscribes to
        the same global publisher the runtime backend publishes through."""

    sink = EnvelopeSink()
    bridge = QtRuntimeBridge(HostWithoutBus(), parent=qt_app, auto_start_timer=False)
    bridge.runtime_event.connect(sink.on_envelope)
    try:
        runtime_bridge.publish(
            events.ReasoningStarted(
                conversation_id=conversation_id, turn_id="turn-live"
            )
        )
        runtime_bridge.publish(
            events.ReasoningDelta(
                conversation_id=conversation_id,
                turn_id="turn-live",
                text="first second",
            )
        )
        runtime_bridge.publish(
            events.ReasoningCompleted(
                conversation_id=conversation_id, turn_id="turn-live"
            )
        )
        bridge.drain_events()

        assert [type(envelope.event) for envelope in envelopes] == [
            events.ReasoningStarted,
            events.ReasoningDelta,
            events.ReasoningCompleted,
        ]
        thought = thought_rows(state, turn_id="turn-live")[0]
        assert thought.content == "Thought: first second"
        assert thought.status is MessageStatus.COMPLETE

        reloaded = ConversationService(
            ConversationStore(DatabaseManager(tmp_path / "delivery.db"))
        ).get_state(conversation_id)
        assert thought_rows(reloaded, turn_id="turn-live")[0].content == (
            "Thought: first second"
        )
    finally:
        bridge.close()


def test_thought_row_persists_and_reloads_before_the_assistant_leg(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, completed = reasoning_turn(service, state, conversation_id)
    started()
    delta("durable reasoning")
    completed()
    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-r")
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-r", text="The answer."
        )
    )
    service.flush_streaming_saves()

    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "reasoning.db"))
    ).get_state(conversation_id)
    rows = [
        (message.role, message.content, message.status)
        for message in reloaded.messages
        if message.turn_id == "turn-r" and message.role is not MessageRole.USER
    ]
    assert rows == [
        (MessageRole.TOOL, "Thought: durable reasoning", MessageStatus.COMPLETE),
        # A fresh process cannot own a streaming leg: restart recovery
        # terminalizes it, but the streamed content survives.
        (MessageRole.ASSISTANT, "The answer.", MessageStatus.CANCELLED),
    ]


def test_multi_leg_turn_streams_thoughts_text_and_tools_into_separate_bubbles(
    tmp_path,
):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, completed = reasoning_turn(service, state, conversation_id)

    visible_growth: list[str] = []

    def assistant_delta(text):
        update = service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-r", text=text
            )
        )
        assert update is not None
        legs = [
            message
            for message in state.messages
            if message.role is MessageRole.ASSISTANT and message.turn_id == "turn-r"
        ]
        visible_growth.append(tuple(leg.content for leg in legs))

    started()
    delta("leg one thinking")
    completed()
    assistant_delta("First leg. ")
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-r",
            tool_run_id="run-1",
            tool_name="calc",
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-r",
            tool_run_id="run-1",
            tool_name="calc",
        )
    )
    started()
    delta("leg two thinking")
    completed()
    assistant_delta("Second leg.")
    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-r",
            text="First leg. Second leg.",
        )
    )

    assistants = [
        message
        for message in state.messages
        if message.role is MessageRole.ASSISTANT and message.turn_id == "turn-r"
    ]
    assert [leg.content for leg in assistants] == ["First leg. ", "Second leg."]
    thoughts = thought_rows(state)
    assert [row.content for row in thoughts] == [
        "Thought: leg one thinking",
        "Thought: leg two thinking",
    ]
    order = [message.id for message in state.messages]
    tool_row = next(message for message in state.messages if message.tool_run_id == "run-1")
    assert order.index(thoughts[0].id) < order.index(assistants[0].id)
    assert order.index(assistants[0].id) < order.index(tool_row.id)
    assert order.index(tool_row.id) < order.index(thoughts[1].id)
    assert order.index(thoughts[1].id) < order.index(assistants[1].id)
    # The second leg streamed into a NEW bubble, not into leg one's record.
    assert "Second leg." not in assistants[0].content
    assert any(len(legs) == 2 for legs in visible_growth)


def test_turn_cancel_closes_the_open_thought_and_fences_late_deltas(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, _completed = reasoning_turn(service, state, conversation_id)
    started()
    delta("partial ")
    service.apply_event(
        events.TurnCancelled(
            conversation_id=conversation_id, turn_id="turn-r", reason="user cancelled"
        )
    )
    thought = thought_rows(state)[0]
    assert thought.status is MessageStatus.CANCELLED

    assert service.apply_event(
        events.ReasoningDelta(
            conversation_id=conversation_id, turn_id="turn-r", text="late"
        )
    ) is None
    assert thought.content == "Thought: partial "


def test_failure_terminal_closes_an_open_thought_row(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, _completed = reasoning_turn(service, state, conversation_id)
    started()
    delta("half done ")
    service.apply_event(
        events.AgentFailed(
            conversation_id=conversation_id, turn_id="turn-r", reason="provider died"
        )
    )
    thought = thought_rows(state)[0]
    assert thought.status is MessageStatus.COMPLETE
    assert thought.content == "Thought: half done "


def test_tool_activity_closes_an_open_thought_row(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, _completed = reasoning_turn(service, state, conversation_id)
    started()
    delta("pre-tool ")
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-r",
            tool_run_id="run-9",
            tool_name="web_search",
        )
    )
    thought = thought_rows(state)[0]
    assert thought.status is MessageStatus.COMPLETE


def test_thought_accumulation_is_bounded(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, completed = reasoning_turn(service, state, conversation_id)
    started()
    for _ in range(40):
        delta("x" * 500)
    completed()
    thought = thought_rows(state)[0]
    assert len(thought.content) <= len("Thought: ") + events.MAX_THOUGHT_CHARS


def test_reasoning_without_conversation_state_does_not_invent_history(tmp_path):
    service, state = make_service(tmp_path)
    # A reasoning delta for an unknown conversation must not create one.
    update = service.apply_event(
        events.ReasoningDelta(
            conversation_id="conv-missing", turn_id="turn-missing", text="ghost"
        )
    )
    assert update is None


def test_turnless_reasoning_events_are_ignored(tmp_path):
    """Reasoning always correlates to a turn; a turn-less delta must not
    materialize an orphan activity row."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)

    for event in (
        events.ReasoningStarted(conversation_id=conversation_id),
        events.ReasoningDelta(conversation_id=conversation_id, text="no turn"),
        events.ReasoningCompleted(conversation_id=conversation_id),
    ):
        assert service.apply_event(event) is None
    assert thought_rows(state, turn_id=None) == []


def test_duplicate_reasoning_start_opens_a_new_segment(tmp_path):
    """A repeated start closes the open segment and opens a fresh one, so a
    lost completion boundary can never glue two thoughts together."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id)
    started, delta, _completed = reasoning_turn(service, state, conversation_id)

    first = started()
    delta("first segment ")
    second = started()
    delta("second segment")

    rows = thought_rows(state)
    assert len(rows) == 2
    assert rows[0].status is MessageStatus.COMPLETE
    assert rows[0].content == "Thought: first segment "
    assert rows[1].id != rows[0].id
    assert second.message_ids == (rows[1].id,)
    assert first.message_ids == (rows[0].id,)


def test_reasoning_delta_without_a_start_opens_the_segment(tmp_path):
    """A lost ReasoningStarted (dropped envelope, version skew) must not
    silently discard the reasoning: the first delta materializes the row."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_turn(service, state, conversation_id, request_id="req-d", turn_id="turn-d")
    update = service.apply_event(
        events.ReasoningDelta(
            conversation_id=conversation_id, turn_id="turn-d", text="rescued"
        )
    )
    assert update is not None
    rows = thought_rows(state, turn_id="turn-d")
    assert len(rows) == 1
    assert rows[0].content == "Thought: rescued"
    assert rows[0].status is MessageStatus.STREAMING


# ---------------------------------------------------------------------------
# Activity summary counting (#653 parity with Android's tracker summary)


def test_thought_rows_count_as_thoughts_in_activity_summary():
    records = [
        tool_record(id="t1", content="Thought: weighing options"),
        tool_record(id="t2", content="bash: ls -la", tool_run_id="run-2"),
    ]
    counts = turn_activity_counts(records)
    assert counts.thoughts == 1
    assert counts.commands == 1
    assert activity_summary_label(counts) == "1 command, 1 thought"


# ---------------------------------------------------------------------------
# Desktop progressive render (#651)


def make_window(tmp_path, name="window.db"):
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / name)))
    window = QuickCopilotWindow(bridge, service)
    return window, service


def test_assistant_text_is_visible_mid_stream(tmp_path):
    qt_app = app()
    window, service = make_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "long reply", request_id="req-s")
        window.sync_from_shared_state()
        service.apply_event(
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-s")
        )
        service.apply_event(
            events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-s")
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-s", text="partial ans"
            )
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        assistant_id = next(
            message.id
            for message in service.get_state(conversation_id).messages
            if message.role is MessageRole.ASSISTANT
        )
        widget = window.message_widgets[assistant_id]
        rendered: list[str] = []
        widget._render_content = lambda message, content: rendered.append(content)

        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-s", text="wer"
            )
        )
        window.sync_from_shared_state()
        assert rendered == [], "streaming bodies must not rebuild synchronously"
        qt_app.processEvents()
        assert rendered == ["partial answer"], "deltas must drive visible text"
        assert widget.message.status is MessageStatus.STREAMING

        service.apply_event(
            events.AssistantComplete(
                conversation_id=conversation_id,
                turn_id="turn-s",
                text="partial answer",
            )
        )
        window.sync_from_shared_state()
        # Completion with unchanged content must not rebuild the body: the
        # coalesced stream pass already rendered the final text (#649).
        assert rendered == ["partial answer"]
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


def test_thought_card_is_collapsed_by_default_and_streams_when_expanded(tmp_path):
    qt_app = app()
    window, service = make_window(tmp_path, name="thought-window.db")
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "reason please", request_id="req-t")
        window.sync_from_shared_state()
        started = service.apply_event(
            events.ReasoningStarted(conversation_id=conversation_id, turn_id="turn-t")
        )
        assert started is not None
        service.apply_event(
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id="turn-t", text="thinking hard "
            )
        )
        service.apply_event(
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id="turn-t", text="about it"
            )
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        summary_rows = [
            window.message_layout.itemAt(index).widget()
            for index in range(window.message_layout.count())
        ]
        from zara.desktop.chat_widgets import ActivitySummaryRow

        rows = [row for row in summary_rows if isinstance(row, ActivitySummaryRow)]
        assert len(rows) == 1
        assert rows[0].text() == "1 thought", "the thought counts tick live"
        assert not rows[0].expanded

        thought_widget = window.message_widgets[started.message_ids[0]]
        assert not thought_widget.isVisibleTo(window), "cards stay collapsed by default"

        rows[0].set_expanded(True)
        qt_app.processEvents()
        assert thought_widget.isVisibleTo(window)
        assert "about it" in thought_widget.message.content, (
            "an expanded thought card carries the live streamed reasoning"
        )
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


def make_thought_widget(status, content):
    record = tool_record(id="th-1", content=content)
    record.status = status
    return MessageWidget(record)


def test_thought_header_ticks_while_streaming_and_freezes_when_done():
    qt_app = app()
    widget = make_thought_widget(MessageStatus.STREAMING, "Thought: working")
    try:
        assert widget.role_label.text() == "Thought for 1s", (
            "the live header starts as soon as reasoning streams"
        )
        widget._thought_started_monotonic = time.monotonic() - 3
        widget._tick_thought_clock()
        assert widget.role_label.text() == "Thought for 3s"

        widget._thought_started_monotonic = time.monotonic() - 5
        widget._tick_thought_clock()
        assert widget.role_label.text() == "Thought for 5s", "the header ticks live"

        # The self-rearming clock keeps ticking while reasoning streams and
        # stops re-arming once the segment closes.
        widget._on_thought_clock_tick()
        assert widget._thought_clock.isActive()
        assert widget.role_label.text() == "Thought for 5s"

        widget.message.status = MessageStatus.COMPLETE
        widget.set_message(widget.message)
        assert widget.role_label.text() == "Thought for 5s", "duration freezes at close"
        assert not widget._thought_clock.isActive()
        widget._on_thought_clock_tick()
        assert not widget._thought_clock.isActive()
        assert widget.role_label.text() == "Thought for 5s"
        qt_app.processEvents()
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_plain_tool_cards_never_tick_a_thought_clock():
    qt_app = app()
    widget = make_thought_widget(MessageStatus.STREAMING, "bash: ls -la")
    try:
        assert widget.role_label.text() == "bash"
        widget._tick_thought_clock()
        assert widget.role_label.text() == "bash"
        qt_app.processEvents()
    finally:
        widget.deleteLater()
        qt_app.processEvents()


# ---------------------------------------------------------------------------
# Review follow-ups on worker 1's slice (audited commit 5d9ecd5c1)


def controller_scaffold(tmp_path):
    from t.test_quick_copilot import FakeBridge as Bridge, FakeTray, FakeHost
    from zara.desktop.controller import DesktopController

    qt_app = app()
    bridge = Bridge()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "quit-flush.db"))
    )
    controller = DesktopController(
        qt_app,
        FakeHost(),  # type: ignore[arg-type]
        bridge,  # type: ignore[arg-type]
        tray_factory=lambda: FakeTray(),  # type: ignore[arg-type]
        conversation_service=service,
    )
    return qt_app, controller, service


def test_quit_drains_deferred_streaming_saves_before_the_client_closes(tmp_path):
    """Quitting mid-stream kills the runtime stream with the client: the
    deferred streaming writes must drain first or the tail of the reply is
    genuinely lost (#649 review follow-up)."""
    from t.test_quick_copilot import dispose_controller

    qt_app, controller, service = controller_scaffold(tmp_path)
    try:
        conversation_id = controller.quick_window.current_conversation_id
        service.add_user_message(conversation_id, "long reply", request_id="req-quit")
        service.bind_receipt(CommandReceipt(request_id="req-quit", turn_id="turn-quit"))
        service.apply_event(
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-quit")
        )
        service.apply_event(
            events.AssistantStarted(
                conversation_id=conversation_id, turn_id="turn-quit"
            )
        )
        for index in range(5):
            service.apply_event(
                events.AssistantDelta(
                    conversation_id=conversation_id,
                    turn_id="turn-quit",
                    text=f"word{index} ",
                )
            )

        order: list[str] = []
        original_flush = service.flush_streaming_saves
        service.flush_streaming_saves = lambda: (order.append("flush"), original_flush())[1]
        original_close = controller._close_client
        controller._close_client = lambda: (order.append("close"), original_close())[1]

        controller._about_to_quit()

        assert order == ["flush", "close"], "saves drain before the client dies"
        persisted = ConversationService(
            ConversationStore(DatabaseManager(tmp_path / "quit-flush.db"))
        ).get_state(conversation_id)
        assistant = persisted.latest_message(role=MessageRole.ASSISTANT)
        assert assistant is not None
        assert assistant.content == "word0 word1 word2 word3 word4 "
    finally:
        dispose_controller(controller)


def test_mid_turn_cards_join_an_already_expanded_gap():
    """A tool card arriving while its gap is EXPANDED must be visible: the
    row already claims to hide its steps (#653 review follow-up)."""
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)
    try:
        records = [
            MessageRecord(
                id="u1",
                conversation_id="c1",
                sequence=0,
                role=MessageRole.USER,
                content="question",
                status=MessageStatus.COMPLETE,
                created_at="now",
                updated_at="now",
            ),
            tool_record(id="t1", content="bash: one", tool_run_id="run-1"),
        ]
        renderer.render(records)
        qt_app.processEvents()
        row = renderer.activity_rows()[0]
        row.set_expanded(True)
        qt_app.processEvents()
        assert renderer.widget_for("t1").isVisibleTo(host)

        records.append(tool_record(id="t2", content="bash: two", tool_run_id="run-2"))
        renderer.render(records)
        qt_app.processEvents()

        second = renderer.widget_for("t2")
        assert second is not None
        assert second.isVisibleTo(host), (
            "a card arriving into an expanded gap must not hide below the fold"
        )
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_system_error_rows_stay_visible_above_the_gap_layers():
    """Send-failure explanations are chat content, not activity: system rows
    render at top level while tool/thought activity collapses (#653 review
    follow-up — the operator collapsed activity, not error notices)."""
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)
    try:
        records = [
            MessageRecord(
                id="u1",
                conversation_id="c1",
                sequence=0,
                role=MessageRole.USER,
                content="question",
                status=MessageStatus.COMPLETE,
                created_at="now",
                updated_at="now",
            ),
            tool_record(id="t1", content="bash: ls", tool_run_id="run-1"),
            MessageRecord(
                id="s1",
                conversation_id="c1",
                sequence=2,
                role=MessageRole.SYSTEM,
                content="Message could not be sent.",
                status=MessageStatus.ERROR,
                created_at="now",
                updated_at="now",
                error="runtime rejected the turn",
            ),
            MessageRecord(
                id="a1",
                conversation_id="c1",
                sequence=3,
                role=MessageRole.ASSISTANT,
                content="",
                status=MessageStatus.COMPLETE,
                created_at="now",
                updated_at="now",
            ),
        ]
        renderer.render(records)
        qt_app.processEvents()

        system_widget = renderer.widget_for("s1")
        assert system_widget is not None
        assert system_widget.isVisibleTo(host), (
            "error notices must never hide inside a collapsed activity row"
        )
        rows = renderer.activity_rows()
        assert len(rows) == 1
        assert rows[0].text() == "1 command", "only tool/thought activity collapses"
        assert not renderer.widget_for("t1").isVisibleTo(host)
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_single_step_gaps_pluralize_the_a11y_strings():
    qt_app = app()
    try:
        row = ActivitySummaryRow([tool_record(content="bash: ls", tool_run_id="run-1")])
        assert "1 intermediate step" in row.accessibleName()
        assert "steps" not in row.accessibleName()
        row.set_expanded(True)
        assert "1 intermediate step" in row.accessibleName()

        row.set_records([
            tool_record(id="t1", content="bash: ls", tool_run_id="r1"),
            tool_record(id="t2", content="bash: git status", tool_run_id="r2"),
        ])
        assert "2 intermediate steps" in row.accessibleName()
        qt_app.processEvents()
        row.deleteLater()
        qt_app.processEvents()
    finally:
        qt_app.processEvents()


def test_flush_streaming_saves_reports_the_deferred_drain(tmp_path):
    """flush_streaming_saves persists exactly the still-streaming legs once;
    repeated calls are no-ops (has_streaming_saves was removed as dead
    production API — flush behavior is asserted directly here)."""
    from t.test_transcript_expansion import CountingStore

    database = DatabaseManager(tmp_path / "flush-drain.db")
    store = CountingStore(ConversationStore(database))
    service = ConversationService(store)
    state = service.create_conversation("Flush drain")
    conversation_id = state.conversation.id
    start_stream_turn(service, state, conversation_id)
    for index in range(5):
        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-expand", text=str(index)
            )
        )
    baseline = store.saves_of(MessageRole.ASSISTANT, MessageStatus.STREAMING)
    assert baseline == 1, "only the AssistantStarted boundary persisted so far"

    flushed = service.flush_streaming_saves()
    assert flushed == 1
    assert store.saves_of(MessageRole.ASSISTANT, MessageStatus.STREAMING) == baseline + 1
    assert service.flush_streaming_saves() == 0
    assert store.saves_of(MessageRole.ASSISTANT, MessageStatus.STREAMING) == baseline + 1

    persisted = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "flush-drain.db"))
    ).get_state(conversation_id)
    assistant = persisted.latest_message(role=MessageRole.ASSISTANT)
    assert assistant is not None
    assert assistant.content == "01234"
