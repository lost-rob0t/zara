"""Mid-turn provider-context recovery.

Regression gate for the live desktop crash of 2026-12-09 (conversation
"delete all my todos"): every tool leg appends provider-visible messages,
and once the accumulated leg context crossed the configured budget
``check_provider_context`` raised ``ContextBudgetError`` at the next leg
entry — before any ``llm_request`` was traced — killing the whole turn,
which surfaced only as a generic "assistant failed". The contract pinned
here: a leg that exceeds the budget recovers by trimming its own view
(never breaking tool-call/result pairing), and a truly unrecoverable
context still fails loudly.
"""

from __future__ import annotations

import pytest
from langchain_core.messages import (
    AIMessage,
    HumanMessage,
    SystemMessage,
    ToolMessage,
)
from langchain_core.tools import tool

from zara.agent.context import (
    ContextBudgetError,
    ContextConfig,
    ContextManager,
    provider_context_scope,
)
from zara.agent.graph import run_conversation_loop


@tool
def big_tool() -> str:
    """Return a large payload."""

    return "x" * 500


class FakeToolRegistry:
    def to_langchain_tools(self):
        return [big_tool]

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return big_tool if name == big_tool.name else None


class TwoLegLLM:
    """Leg 1 requests ``big_tool``; the leg after a ToolMessage answers."""

    def __init__(self):
        self.leg_inputs: list[list] = []

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        self.leg_inputs.append(list(messages))
        if isinstance(messages[-1], ToolMessage):
            return AIMessage(content="Done.")
        return AIMessage(
            content="",
            tool_calls=[
                {"name": big_tool.name, "args": {}, "id": "call-big-1", "type": "tool_call"}
            ],
        )


class FinalAnswerLLM:
    """Single leg: answers directly without tools."""

    def __init__(self):
        self.leg_inputs: list[list] = []

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        self.leg_inputs.append(list(messages))
        return AIMessage(content="Done.")


def _content_counter(messages):
    return sum(len(str(message.content)) for message in messages)


def _config(max_tokens=100):
    return ContextConfig(
        strategy="truncate",
        max_tokens=max_tokens,
        preserve_recent_turns=1,
        summary_max_tokens=10,
        skill_max_tokens=20,
    )


def _manager(max_tokens=100):
    return ContextManager(
        system_prompt="base",
        config=_config(max_tokens),
        token_counter=_content_counter,
    )


async def _run_turn(manager, lease, messages, llm):
    state = {
        "messages": list(messages),
        "step_count": 0,
        "max_steps": 4,
        "turn_id": "turn-context-recovery",
        "conversation_id": "conversation-context-recovery",
    }
    with provider_context_scope(manager, lease):
        return await run_conversation_loop(llm, FakeToolRegistry(), state)


@pytest.mark.asyncio
async def test_mid_turn_tool_growth_recovers_and_completes_turn(caplog):
    manager = _manager()
    lease = manager.begin_turn("turn-context-recovery")
    build = await manager.build_messages(lease, "delete all my todos")
    llm = TwoLegLLM()

    with caplog.at_level("WARNING", logger="zara.agent.graph"):
        result = await _run_turn(manager, lease, build.messages, llm)

    assert result["response"] == "Done."
    # The trimmed view is leg-local: the durable turn result keeps the full
    # tool evidence.
    assert any(
        isinstance(message, ToolMessage) and len(message.content) == 500
        for message in result["messages"]
    )
    # The follow-up leg was sent with a trimmed context, and the trim was
    # observable instead of silent.
    assert len(llm.leg_inputs) == 2
    fat_views = [
        message
        for message in llm.leg_inputs[1]
        if isinstance(message, ToolMessage) and len(message.content) == 500
    ]
    assert fat_views == []
    assert any("trimmed" in record.getMessage() for record in caplog.records)


@pytest.mark.asyncio
async def test_unrecoverable_leg_context_still_fails_loudly():
    manager = ContextManager(
        system_prompt="B" * 95,
        config=_config(100),
        token_counter=_content_counter,
    )
    lease = manager.begin_turn("turn-context-recovery")
    build = await manager.build_messages(lease, "help")
    llm = TwoLegLLM()

    with pytest.raises(ContextBudgetError):
        await _run_turn(manager, lease, build.messages, llm)

    # The loud failure must come from the leg guard: leg 1 legitimately
    # fit, the tool result pushed the context past what any trim can
    # recover, and the turn must not pretend it fits.
    assert len(llm.leg_inputs) == 1


@pytest.mark.asyncio
async def test_recovery_drops_transient_context_before_giving_up(caplog):
    manager = _manager()
    lease = manager.begin_turn("turn-context-recovery")
    build = await manager.build_messages(lease, "help")
    skill_view = SystemMessage(content="T" * 80, id="context:skills:1")
    messages = [*build.messages[:-1], skill_view, build.messages[-1]]
    llm = TwoLegLLM()

    with caplog.at_level("WARNING", logger="zara.agent.graph"):
        result = await _run_turn(manager, lease, messages, llm)

    assert result["response"] == "Done."
    # The skill transient was dropped from the leg view; the base prompt
    # survived and the tool result was clipped, not dropped.
    leg_messages = llm.leg_inputs[1]
    assert not any(
        isinstance(message, SystemMessage) and message.id == "context:skills:1"
        for message in leg_messages
    )
    assert leg_messages[0].id == "context:base"
    assert any(
        isinstance(message, ToolMessage) and message.content.endswith("[truncated]")
        for message in leg_messages
    )


@pytest.mark.asyncio
async def test_recovery_drops_oldest_completed_groups_before_current(caplog):
    manager = _manager()
    lease = manager.begin_turn("turn-context-recovery")
    base = SystemMessage(content="base", id="context:base")
    oldest = [
        HumanMessage(content="first question of twenty chars", id="user:1"),
        AIMessage(
            content="",
            tool_calls=[{"name": big_tool.name, "args": {}, "id": "call-old", "type": "tool_call"}],
        ),
        ToolMessage(content="y" * 30, tool_call_id="call-old", name=big_tool.name),
    ]
    current = [
        HumanMessage(content="second question of twenty chars", id="user:2"),
        AIMessage(
            content="",
            tool_calls=[{"name": big_tool.name, "args": {}, "id": "call-big-1", "type": "tool_call"}],
        ),
        ToolMessage(content="x" * 500, tool_call_id="call-big-1", name=big_tool.name),
    ]
    llm = FinalAnswerLLM()

    with caplog.at_level("WARNING", logger="zara.agent.graph"):
        result = await _run_turn(manager, lease, [base, *oldest, *current], llm)

    assert result["response"] == "Done."
    # The oldest completed group was dropped from the leg view only.
    leg_messages = llm.leg_inputs[0]
    assert not any(
        isinstance(message, HumanMessage) and message.id == "user:1"
        for message in leg_messages
    )
    # Tool pairing of the current group stays intact for the provider.
    assert [
        message.tool_call_id
        for message in leg_messages
        if isinstance(message, ToolMessage)
    ] == ["call-big-1"]
    # The durable turn result keeps the full history.
    assert any(
        isinstance(message, HumanMessage) and message.id == "user:1"
        for message in result["messages"]
    )
