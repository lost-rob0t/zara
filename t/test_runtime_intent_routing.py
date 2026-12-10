"""AgentRuntimeBackend wiring for the daemon Prolog-first router (issue #244)."""

from __future__ import annotations

from unittest.mock import AsyncMock, MagicMock

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage

from t.test_daemon_intent_router import FakeProlog, build_router
from zara.agent.context import (
    _CONTEXT_SUMMARY_ID,
    ContextConfig,
    ContextError,
    ContextManager,
)
from zara.agent.conversation import ConversationManager
from zara.runtime.backend import (
    AgentRuntimeBackend,
    SYMBOLIC_COMMAND_UNAVAILABLE,
)
from zara.runtime.intent_router import RouteDecision


def build_manager(in_conversation: bool = False) -> MagicMock:
    manager = MagicMock()
    manager.conversation_manager.in_conversation = in_conversation
    manager.process_async = AsyncMock(return_value={"response": "agent reply"})
    return manager


def build_history_manager(in_conversation: bool = False) -> MagicMock:
    manager = build_manager(in_conversation)
    manager._context_conversation_id = None
    context_owner = ContextManager(
        system_prompt="canonical",
        config=ContextConfig(
            max_tokens=200,
            summary_max_tokens=20,
            skill_max_tokens=20,
        ),
        token_counter=lambda messages: len(messages),
    )
    manager.context_manager = context_owner
    conversation_manager = ConversationManager(
        history_provider=lambda: context_owner.history,
        history_clear=context_owner.clear,
        history_replace=context_owner.replace_history,
    )
    conversation_manager.in_conversation = in_conversation
    manager.conversation_manager = conversation_manager
    return manager


class ContextlessManager:
    def __init__(self) -> None:
        self.conversation_manager = MagicMock()
        self.process_async = AsyncMock(return_value={"response": "agent reply"})


class StubRouter:
    def __init__(self, decision: RouteDecision) -> None:
        self.decision = decision

    async def route(self, text: str, **kwargs) -> RouteDecision:
        return self.decision


async def build_backend(manager, prolog=None) -> AgentRuntimeBackend:
    router = build_router(prolog=prolog)
    backend = AgentRuntimeBackend(lambda: manager, router=router)
    await backend.start()
    return backend


@pytest.mark.asyncio
async def test_command_turn_responds_without_agent():
    manager = build_history_manager()
    prolog = FakeProlog()
    backend = await build_backend(manager, prolog)

    result = await backend.submit_turn("open firefox", turn_id="turn-0001")

    assert result.response == "Executed: open ['firefox']"
    manager.process_async.assert_not_awaited()
    assert prolog.executed == [("open", ["firefox"])]
    history = list(manager.context_manager.history)
    assert [(message.type, message.content) for message in history] == [
        ("human", "open firefox"),
        ("ai", "Executed: open ['firefox']"),
    ]


@pytest.mark.asyncio
async def test_agent_fallback_turn_reaches_manager():
    manager = build_manager()
    backend = await build_backend(manager)

    result = await backend.submit_turn("tell me a story", turn_id="turn-0002")

    assert result.response == "agent reply"
    manager.process_async.assert_awaited_once()


@pytest.mark.asyncio
async def test_greeting_enters_conversation():
    manager = build_manager()
    backend = await build_backend(manager)

    result = await backend.submit_turn("zara", turn_id="turn-0003")

    assert result.response
    manager.conversation_manager.enter_conversation.assert_called_once()
    manager.process_async.assert_not_awaited()


@pytest.mark.asyncio
async def test_end_conversation_exits_conversation():
    manager = build_manager(in_conversation=True)
    backend = await build_backend(manager)

    result = await backend.submit_turn("goodbye", turn_id="turn-0004")

    assert result.response
    manager.conversation_manager.exit_conversation.assert_called_once()


@pytest.mark.asyncio
async def test_delegate_passes_latency_trace_to_agent():
    from zara.latency import LatencyTrace

    manager = build_manager()
    backend = await build_backend(manager)
    trace = LatencyTrace(trace_id="trace-voice-1")

    await backend.submit_turn(
        "tell me a story",
        turn_id="turn-0005",
        latency_trace=trace,
    )

    kwargs = manager.process_async.await_args.kwargs
    assert kwargs.get("latency_trace") is trace


@pytest.mark.asyncio
async def test_router_state_follows_conversation_mode():
    seen_states: list[str] = []

    class StatefulProlog(FakeProlog):
        def resolve_intent(self, text: str, state: str = "passive"):
            seen_states.append(state)
            return None

    manager = build_manager(in_conversation=True)
    backend = await build_backend(manager, prolog=StatefulProlog())

    await backend.submit_turn("open firefox", turn_id="turn-0006")

    assert seen_states == ["conversation"]


@pytest.mark.asyncio
async def test_routerless_command_falls_back_to_llm_in_normal_mode():
    manager = build_manager()
    backend = AgentRuntimeBackend(lambda: manager)
    await backend.start()

    result = await backend.submit_turn("open firefox", turn_id="turn-0007")

    assert result.response == "agent reply"
    manager.process_async.assert_awaited_once()


@pytest.mark.asyncio
async def test_routerless_command_fails_closed_in_symbolic_mode():
    manager = build_manager()
    backend = AgentRuntimeBackend(lambda: manager, fail_closed=True)
    await backend.start()

    result = await backend.submit_turn("open firefox", turn_id="turn-0008")

    assert result.response == SYMBOLIC_COMMAND_UNAVAILABLE
    assert result.metadata["route"] == "deterministic_unavailable"
    manager.process_async.assert_not_awaited()


@pytest.mark.asyncio
async def test_ide_query_uses_manager_owned_prolog_engine():
    manager = build_manager()
    manager.prolog_engine.query_all.return_value = [{"X": "alpha"}, {"X": "beta"}]
    backend = AgentRuntimeBackend(lambda: manager)
    await backend.start()

    solutions = await backend.query_prolog("member(X, [alpha,beta])", 2)

    assert solutions == ({"X": "alpha"}, {"X": "beta"})
    manager.prolog_engine.query_all.assert_called_once_with(
        "member(X, [alpha,beta])",
        max_solutions=2,
    )


@pytest.mark.asyncio
async def test_symbolic_turn_reaches_next_turn_provider_context():
    manager = build_history_manager()
    snapshots: list[list] = []

    async def capture(text, **kwargs):
        snapshots.append(list(manager.context_manager.history))
        return {"response": "agent reply", "tool_results": []}

    manager.process_async = AsyncMock(side_effect=capture)
    backend = await build_backend(manager)

    first = await backend.submit_turn("open firefox", turn_id="turn-473b")
    second = await backend.submit_turn(
        "what did you just open for me?", turn_id="turn-473c"
    )

    assert first.response == "Executed: open ['firefox']"
    assert second.response == "agent reply"
    assert manager.process_async.await_count == 1
    visible = snapshots[0]
    human_index = next(
        index
        for index, message in enumerate(visible)
        if isinstance(message, HumanMessage) and message.content == "open firefox"
    )
    reply = visible[human_index + 1]
    assert isinstance(reply, AIMessage)
    assert reply.content == "Executed: open ['firefox']"
    assert not reply.tool_calls


@pytest.mark.asyncio
async def test_symbolic_turn_does_not_re_execute_or_reach_llm():
    manager = build_history_manager()
    prolog = FakeProlog()
    backend = await build_backend(manager, prolog)

    await backend.submit_turn("open firefox", turn_id="turn-473d")

    assert prolog.executed == [("open", ["firefox"])]
    manager.process_async.assert_not_awaited()


@pytest.mark.asyncio
async def test_symbolic_commit_preserves_prior_history_and_summary():
    manager = build_history_manager()
    manager.context_manager.replace_history([
        SystemMessage(content="earlier context summary", id=_CONTEXT_SUMMARY_ID),
        HumanMessage(content="earlier question"),
        AIMessage(content="earlier answer"),
    ])
    backend = await build_backend(manager)

    await backend.submit_turn("open firefox", turn_id="turn-473e")

    history = list(manager.context_manager.history)
    assert history[0].id == _CONTEXT_SUMMARY_ID
    assert [(message.type, message.content) for message in history[1:]] == [
        ("human", "earlier question"),
        ("ai", "earlier answer"),
        ("human", "open firefox"),
        ("ai", "Executed: open ['firefox']"),
    ]


@pytest.mark.asyncio
async def test_symbolic_commit_scopes_history_to_conversation_change():
    manager = build_history_manager()
    manager.context_manager.replace_history([
        HumanMessage(content="stale other-conversation turn"),
        AIMessage(content="stale reply"),
    ])
    backend = await build_backend(manager)

    await backend.submit_turn(
        "open firefox",
        turn_id="turn-473f",
        conversation_id="conv-next",
    )

    history = list(manager.context_manager.history)
    assert [(message.type, message.content) for message in history] == [
        ("human", "open firefox"),
        ("ai", "Executed: open ['firefox']"),
    ]
    assert manager._context_conversation_id == "conv-next"


@pytest.mark.asyncio
async def test_symbolic_commit_keeps_history_within_one_conversation():
    manager = build_history_manager()
    backend = await build_backend(manager)

    await backend.submit_turn(
        "open firefox", turn_id="turn-473g", conversation_id="conv-1"
    )
    await backend.submit_turn(
        "open gimp", turn_id="turn-473h", conversation_id="conv-1"
    )

    history = list(manager.context_manager.history)
    assert [(message.type, message.content) for message in history] == [
        ("human", "open firefox"),
        ("ai", "Executed: open ['firefox']"),
        ("human", "open gimp"),
        ("ai", "Executed: open ['gimp']"),
    ]
    assert manager._context_conversation_id == "conv-1"


@pytest.mark.asyncio
async def test_symbolic_turn_opens_conversation_session():
    manager = build_history_manager(in_conversation=False)
    backend = await build_backend(manager)

    await backend.submit_turn("open firefox", turn_id="turn-473k")

    assert manager.conversation_manager.in_conversation is True


@pytest.mark.asyncio
async def test_symbolic_turn_inside_conversation_appends_to_session():
    manager = build_history_manager(in_conversation=True)
    manager.context_manager.replace_history([
        HumanMessage(content="hello zara"),
        AIMessage(content="Yes?"),
    ])
    backend = await build_backend(manager)

    await backend.submit_turn("open firefox", turn_id="turn-473l")

    history = list(manager.context_manager.history)
    assert [(message.type, message.content) for message in history] == [
        ("human", "hello zara"),
        ("ai", "Yes?"),
        ("human", "open firefox"),
        ("ai", "Executed: open ['firefox']"),
    ]


@pytest.mark.asyncio
async def test_symbolic_commit_skips_while_context_turn_is_active():
    manager = build_history_manager()
    backend = await build_backend(manager)
    lease = manager.context_manager.begin_turn("in-flight-llm-turn")

    result = await backend.submit_turn("open firefox", turn_id="turn-473j")

    assert result.response == "Executed: open ['firefox']"
    assert list(manager.context_manager.history) == []
    manager.context_manager.commit_result(
        lease,
        [HumanMessage(content="still mine"), AIMessage(content="uninterrupted")],
    )
    history = list(manager.context_manager.history)
    assert [message.content for message in history] == [
        "still mine",
        "uninterrupted",
    ]


@pytest.mark.asyncio
async def test_symbolic_commit_failure_does_not_break_the_turn():
    manager = build_history_manager()
    backend = await build_backend(manager)

    def failing_commit(lease, messages):
        raise ContextError("incomplete tool-call/result group")

    manager.context_manager.commit_result = failing_commit

    result = await backend.submit_turn("open firefox", turn_id="turn-473n")

    assert result.response == "Executed: open ['firefox']"
    manager.process_async.assert_not_awaited()


@pytest.mark.asyncio
async def test_symbolic_turn_survives_missing_context_stack():
    manager = ContextlessManager()
    backend = await build_backend(manager)

    result = await backend.submit_turn("open firefox", turn_id="turn-473i")

    assert result.response == "Executed: open ['firefox']"
    manager.process_async.assert_not_awaited()


@pytest.mark.asyncio
async def test_symbolic_commit_skips_empty_responses():
    manager = build_history_manager()
    backend = AgentRuntimeBackend(
        lambda: manager,
        router=StubRouter(RouteDecision("respond", "")),
    )
    await backend.start()

    result = await backend.submit_turn("hmm", turn_id="turn-473m")

    assert result.response == ""
    assert list(manager.context_manager.history) == []
    assert manager.conversation_manager.in_conversation is False
