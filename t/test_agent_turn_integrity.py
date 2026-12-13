"""Tool-call turn integrity and regenerate replay on the server side.

Graph: a leg that ends in tool calls is not a turn terminal — only the final
text leg publishes a stream completion (issue #440).
Context: a regenerate replay truncates persistent history at the last user
turn before the normal append, so repeated retries converge to exactly one
copy of the replayed message (issue #442).
"""

from __future__ import annotations

import asyncio
from unittest.mock import AsyncMock, MagicMock

import pytest
import zmq
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage, ToolMessage

from zara.agent.context import ContextConfig, ContextManager
from zara.agent.graph import create_agent_node
from zara.agent.stream_events import Completed, LLMStreamEvent, TextDelta
from zara.runtime.backend import AgentRuntimeBackend
from zara.runtime.commands import SubmitTurn
from zara.zmq_transport import TransportConfig, ZmqZaraClient


# ---------------------------------------------------------------------------
# Fakes


class RecordingPublisher:
    def __init__(self):
        self.events: list[LLMStreamEvent] = []

    def __call__(self, event: LLMStreamEvent) -> None:
        self.events.append(event)

    def of(self, event_type):
        return [event for event in self.events if isinstance(event, event_type)]


class FakeRegistry:
    def to_langchain_tools(self):
        return []


class ToolThenTextLLM:
    """Leg 1 streams text plus a tool call; leg 2 streams the final answer."""

    def __init__(self):
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        if isinstance(messages[-1], ToolMessage):
            yield AIMessageChunk(content="The answer ")
            yield AIMessageChunk(content="is 24.")
            return
        yield AIMessageChunk(content="Let me check. ")
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {"name": "calc", "args": '{"a": 21}', "id": "call-1", "index": 0}
            ],
        )


def _tool_leg_state(turn_id):
    return {
        "messages": [HumanMessage(content="what is 21*2?")],
        "step_count": 0,
        "turn_id": turn_id,
        "conversation_id": "conv-integrity",
    }


def _text_leg_state(turn_id):
    return {
        "messages": [
            HumanMessage(content="what is 21*2?"),
            AIMessage(
                content="",
                tool_calls=[{"name": "calc", "args": {"a": 21}, "id": "call-1"}],
            ),
            ToolMessage(content="42", tool_call_id="call-1"),
        ],
        "step_count": 1,
        "turn_id": turn_id,
        "conversation_id": "conv-integrity",
    }


# ---------------------------------------------------------------------------
# Graph: one completion per turn


@pytest.mark.asyncio
async def test_tool_leg_publishes_no_completion_final_leg_publishes_exactly_one():
    recorder = RecordingPublisher()
    node = create_agent_node(ToolThenTextLLM(), FakeRegistry(), stream_publisher=recorder)

    tool_result = await node(_tool_leg_state("turn-g"))
    assert tool_result["messages"][0].tool_calls, (
        "test setup: leg 1 must really end in tool calls"
    )
    assert recorder.of(Completed) == []

    text_result = await node(_text_leg_state("turn-g"))
    assert text_result["messages"][0].content == "The answer is 24."
    assert recorder.of(Completed) == [Completed(full_text="The answer is 24.")]
    assert recorder.of(TextDelta)  # deltas streamed on both legs


# ---------------------------------------------------------------------------
# Context: regenerate replay truncation


def _message_counter(messages):
    return len(messages)


def _manager(**overrides):
    config = ContextConfig(
        strategy=overrides.pop("strategy", "truncate"),
        max_tokens=overrides.pop("max_tokens", 100),
        preserve_recent_turns=8,
        summary_max_tokens=2,
        skill_max_tokens=2,
    )
    return ContextManager(
        system_prompt="canonical base",
        config=config,
        token_counter=_message_counter,
    )


@pytest.mark.asyncio
async def test_regenerate_truncates_history_at_the_last_user_turn():
    manager = _manager()
    lease = manager.begin_turn("seed")
    build = await manager.build_messages(lease, "first question")
    manager.commit_result(
        lease,
        [
            *build.messages,
            AIMessage(content="first answer"),
            HumanMessage(content="retry me"),
            AIMessage(content="old broken answer"),
        ],
    )
    assert [m.content for m in manager.history][-2:] == ["retry me", "old broken answer"]

    lease = manager.begin_turn("replay-1")
    build = await manager.build_messages(lease, "retry me", regenerate=True)
    contents = [m.content for m in build.messages]

    assert contents.count("retry me") == 1
    assert "old broken answer" not in contents
    assert "first answer" in contents

    manager.commit_result(
        lease,
        [*build.messages, AIMessage(content="new answer")],
    )
    assert [m.content for m in manager.history].count("retry me") == 1


@pytest.mark.asyncio
async def test_repeated_regenerates_converge_to_one_copy():
    manager = _manager()
    lease = manager.begin_turn("seed")
    build = await manager.build_messages(lease, "first question")
    manager.commit_result(
        lease,
        [
            *build.messages,
            AIMessage(content="first answer"),
            HumanMessage(content="retry me"),
            AIMessage(content="older answer"),
        ],
    )

    for replay in ("replay-1", "replay-2", "replay-3"):
        lease = manager.begin_turn(replay)
        build = await manager.build_messages(lease, "retry me", regenerate=True)
        manager.commit_result(lease, [*build.messages, AIMessage(content="answer again")])

    contents = [m.content for m in manager.history]
    assert contents.count("retry me") == 1
    assert contents.count("answer again") == 1
    assert "older answer" not in contents


@pytest.mark.asyncio
async def test_regenerate_with_empty_history_appends_normally():
    manager = _manager()
    lease = manager.begin_turn("replay-empty")
    build = await manager.build_messages(lease, "retry me", regenerate=True)
    contents = [m.content for m in build.messages]
    assert contents == ["canonical base", "retry me"]


@pytest.mark.asyncio
async def test_regenerate_with_history_without_human_messages_appends_normally():
    manager = _manager()
    lease = manager.begin_turn("seed-synthetic")
    manager.commit_result(lease, [AIMessage(content="synthetic seed")])

    lease = manager.begin_turn("replay-nohuman")
    build = await manager.build_messages(lease, "retry me", regenerate=True)
    contents = [m.content for m in build.messages]
    assert contents == ["canonical base", "synthetic seed", "retry me"]


@pytest.mark.asyncio
async def test_normal_submit_does_not_truncate_history():
    manager = _manager()
    lease = manager.begin_turn("seed")
    build = await manager.build_messages(lease, "first question")
    manager.commit_result(
        lease,
        [*build.messages, AIMessage(content="first answer"), HumanMessage(content="retry me")],
    )

    lease = manager.begin_turn("fresh")
    build = await manager.build_messages(lease, "retry me")
    contents = [m.content for m in build.messages]
    assert contents.count("retry me") == 2
    assert "first answer" in contents


# ---------------------------------------------------------------------------
# Backend plumbing: regenerate reaches AgentManager.process_async


class FakeManager:
    def __init__(self) -> None:
        from t.test_backend_turn_services import FakeConversationManager

        self.conversation_manager = FakeConversationManager()
        self.process_async = AsyncMock(return_value={"response": "agent reply"})


@pytest.mark.asyncio
async def test_backend_forwards_regenerate_of_turn_to_the_manager():
    from t.test_daemon_intent_router import build_router

    manager = FakeManager()
    backend = AgentRuntimeBackend(lambda: manager, router=build_router())
    await backend.start()
    backend.bind_event_publisher(MagicMock())

    await backend.submit_turn(
        "retry me",
        turn_id="turn-r",
        conversation_id="conv-r",
        regenerate_of_turn="turn-prev",
    )

    kwargs = manager.process_async.await_args.kwargs
    assert kwargs.get("regenerate_of_turn") == "turn-prev"

    await backend.submit_turn(
        "fresh question",
        turn_id="turn-f",
        conversation_id="conv-r",
    )
    kwargs = manager.process_async.await_args.kwargs
    assert kwargs.get("regenerate_of_turn") is None


# ---------------------------------------------------------------------------
# Wire roundtrip: the replay field survives client encode + server decode


@pytest.fixture
def zmq_context():
    context = zmq.Context()
    try:
        yield context
    finally:
        context.term()


@pytest.fixture
def transport_config():
    return TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
    )


def test_regenerate_field_survives_the_zara1_roundtrip(zmq_context, transport_config):
    from t.test_zmq_transport import FakeSupervisor, unique_endpoint
    from zara.principals import PrincipalContext
    from zara.runtime.commands import CommandReceipt
    from zara.zmq_transport import ZaraClientState, ZaraZmqGateway

    endpoint = unique_endpoint("regenerate-roundtrip")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-owner")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)

    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    try:
        client.start().result(timeout=1.0)
        assert client.state is ZaraClientState.READY

        receipt = client.submit(
            SubmitTurn(
                request_id="request-replay",
                text="retry me",
                conversation_id="conversation-a",
                regenerate_of_turn="turn-41",
            )
        ).result(timeout=1.0)
        assert receipt == CommandReceipt(request_id="request-replay", turn_id="turn-canonical")
        assert supervisor.commands[-1][1] == SubmitTurn(
            request_id="request-replay",
            text="retry me",
            conversation_id="conversation-a",
            regenerate_of_turn="turn-41",
        )

        # Without the field the command decodes exactly as before (v1 shape).
        client.submit(
            SubmitTurn(
                request_id="request-fresh",
                text="fresh question",
                conversation_id="conversation-a",
            )
        ).result(timeout=1.0)
        assert supervisor.commands[-1][1] == SubmitTurn(
            request_id="request-fresh",
            text="fresh question",
            conversation_id="conversation-a",
        )
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)
