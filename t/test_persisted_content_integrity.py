"""Persisted content integrity (#465): stored content === streamed content.

A turn's text must reach any consumer through ONE canonical accumulation
path. The graph node historically published text through two channels —
direct runtime-bridge deltas (raw provider chunks) and the injected
stream publisher (backend-mapped sentence chunks). Where both channels
land on the same bus, the desktop accumulated every sentence block twice
back-to-back and the completion fallback appended the aggregate again:
the duplicated-segment corruption from Forgejo #465.
"""

from __future__ import annotations

import asyncio

import pytest
from langchain_core.messages import AIMessageChunk, HumanMessage

from zara.agent import stream_events
from zara.agent.graph import create_agent_node
from zara.database import DatabaseManager
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRole,
    MessageStatus,
)
from zara.runtime import bridge as runtime_bridge
from zara.runtime import events
from zara.runtime.commands import CommandReceipt


PREAMBLE_CHUNKS = [
    "* Plugin surfaces — live status checks\n\n",
    "Now let me see which plugin backends are actually configured and reachable.\n\n",
]


class FakeRegistry:
    def to_langchain_tools(self):
        return []


class ScriptedStreamingLLM:
    """Streams fixed chunks; optionally parks mid-stream until cancelled."""

    def __init__(self, chunks, park_after=False):
        self.chunks = chunks
        self.park_after = park_after
        self.parked = asyncio.Event()
        self.calls = 0
        self.closed = False

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        try:
            for piece in self.chunks:
                yield AIMessageChunk(content=piece)
            if self.park_after:
                self.parked.set()
                await asyncio.Event().wait()
        finally:
            self.closed = True


def backend_mapped_publisher(turn_id, conversation_id):
    """Replicate zara.runtime.backend._stream_publisher's event mapping."""

    started = False

    def publish(event):
        nonlocal started
        if type(event) is stream_events.SentenceReady:
            if not started:
                started = True
                runtime_bridge.publish(
                    events.AssistantStarted(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label="agent",
                    )
                )
            runtime_bridge.publish(
                events.AssistantDelta(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label="agent",
                    text=event.text,
                )
            )
        elif type(event) is stream_events.Completed:
            runtime_bridge.publish(
                events.AssistantComplete(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label="agent",
                    text=event.full_text,
                )
            )

    return publish


def make_service(tmp_path):
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "content-integrity.db"))
    )
    state = service.create_conversation("Content integrity")
    return service, state


def start_bound_turn(service, state, conversation_id, text, request_id, turn_id):
    service.add_user_message(conversation_id, text, request_id=request_id)
    service.bind_receipt(CommandReceipt(request_id=request_id, turn_id=turn_id))
    service.apply_event(
        events.TurnStarted(conversation_id=conversation_id, turn_id=turn_id)
    )


def persisted_assistant(service, conversation_id, turn_id):
    persisted = service.store.load_state(conversation_id)
    return persisted.latest_message(role=MessageRole.ASSISTANT, turn_id=turn_id)


@pytest.mark.asyncio
async def test_streamed_turn_stores_exactly_the_streamed_text_once(tmp_path):
    """Single canonical accumulation path: the deltas a consumer receives
    join to the aggregate, and the persisted content equals that aggregate
    exactly once — no re-emitted sentence blocks, no append on completion."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(
        service, state, conversation_id, "check plugins", "req-465a", "turn-465a"
    )

    llm = ScriptedStreamingLLM(PREAMBLE_CHUNKS)
    node = create_agent_node(
        llm,
        FakeRegistry(),
        stream_publisher=backend_mapped_publisher("turn-465a", conversation_id),
    )
    subscription = runtime_bridge.subscribe()
    try:
        await node(
            {
                "messages": [HumanMessage(content="check plugins")],
                "step_count": 0,
                "turn_id": "turn-465a",
                "conversation_id": conversation_id,
            }
        )
        drained = [envelope.event for envelope in subscription.drain()]
    finally:
        subscription.close()

    aggregate = "".join(llm.chunks)
    deltas = [event for event in drained if isinstance(event, events.AssistantDelta)]
    completes = [
        event for event in drained if isinstance(event, events.AssistantComplete)
    ]
    assert deltas, "the canonical publisher channel produced no deltas"
    assert "".join(delta.text for delta in deltas) == aggregate
    assert completes and all(event.text == aggregate for event in completes)

    for event in drained:
        service.apply_event(event)

    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-465a")
    assert assistant.status is MessageStatus.COMPLETE
    assert assistant.content == aggregate
    assert assistant.content.count("Plugin surfaces") == 1


@pytest.mark.asyncio
async def test_streamed_preamble_then_mid_turn_abort_persists_exactly_the_displayed_text(
    tmp_path,
):
    """Deterministic #465 repro: a streamed preamble followed by a mid-turn
    abort persists exactly the displayed preamble text — each segment once."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(
        service, state, conversation_id, "long task", "req-465b", "turn-465b"
    )

    llm = ScriptedStreamingLLM(PREAMBLE_CHUNKS, park_after=True)
    node = create_agent_node(
        llm,
        FakeRegistry(),
        stream_publisher=backend_mapped_publisher("turn-465b", conversation_id),
    )
    subscription = runtime_bridge.subscribe()
    seen: list[events.RuntimeEvent] = []
    task = asyncio.ensure_future(
        node(
            {
                "messages": [HumanMessage(content="long task")],
                "step_count": 0,
                "turn_id": "turn-465b",
                "conversation_id": conversation_id,
            }
        )
    )
    try:
        await asyncio.wait_for(llm.parked.wait(), timeout=5)
        for _ in range(200):
            seen.extend(
                envelope.event for envelope in subscription.drain()
            )
            if any(isinstance(event, events.AssistantDelta) for event in seen):
                break
            await asyncio.sleep(0.01)
        assert any(isinstance(event, events.AssistantDelta) for event in seen), (
            "preamble deltas were not published before cancellation"
        )
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task
    finally:
        seen.extend(envelope.event for envelope in subscription.drain())
        subscription.close()

    assert llm.closed is True

    for event in seen:
        service.apply_event(event)
    service.apply_event(
        events.TurnCancelled(
            conversation_id=conversation_id, turn_id="turn-465b", reason="user cancelled"
        )
    )

    displayed = "".join(
        event.text
        for event in seen
        if isinstance(event, events.AssistantDelta)
    )
    assistant = persisted_assistant(service, conversation_id, "turn-465b")
    assert assistant.status is MessageStatus.CANCELLED
    assert assistant.content == displayed
    assert assistant.content.count("Plugin surfaces") == 1
    assert assistant.content.startswith("* Plugin surfaces — live status checks")


def test_assistant_completion_replaces_streamed_content_without_appending(tmp_path):
    """The completion is the canonical text: it replaces the accumulated
    deltas instead of appending a second copy (the #465 append path)."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(
        service, state, conversation_id, "summarize", "req-465c", "turn-465c"
    )

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-465c")
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-465c", text="Working. "
        )
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-465c", text="Done."
        )
    )
    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-465c",
            text="Working. Done.",
        )
    )

    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-465c")
    assert assistant.status is MessageStatus.COMPLETE
    assert assistant.content == "Working. Done."
    assert persisted_assistant(service, conversation_id, "turn-465c").content == (
        "Working. Done."
    )
