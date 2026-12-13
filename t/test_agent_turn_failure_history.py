"""A failed tool-bearing turn must stay in model history (issue #464).

The turn's user message and its tool record (AIMessage(tool_calls) paired
with status="error" ToolMessages) must commit to context history even when
the turn raises afterwards, so the next turn's provider context still
contains them. Genuine user cancellation keeps unwinding without commit.
"""

from __future__ import annotations

import asyncio
from pathlib import Path

import pytest
from langchain_core.messages import AIMessage, HumanMessage, ToolMessage
from langchain_core.tools import tool

from zara.agent import AgentManager
from zara.agent.context import ContextError, ContextManager
from zara.principals import PrincipalContext


@tool
def boom() -> str:
    """Always fails."""
    raise ValueError("probe failure")


class SingleToolRegistry:
    def to_langchain_tools(self):
        return [boom]

    def requires_approval(self, _name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return boom if name == "boom" else None


class ToolThenFailLLM:
    def __init__(self):
        self.calls = []

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        if len(self.calls) == 1:
            return AIMessage(
                content="",
                tool_calls=[{"name": "boom", "args": {}, "id": "call-1"}],
            )
        raise RuntimeError("synthetic provider failure after tools")


class BlockedSecondCallLLM(ToolThenFailLLM):
    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        if len(self.calls) == 1:
            return AIMessage(
                content="",
                tool_calls=[{"name": "boom", "args": {}, "id": "call-1"}],
            )
        self.second_call_entered.set()
        await asyncio.Event().wait()

    def __init__(self):
        super().__init__()
        self.second_call_entered = asyncio.Event()


class FirstCallFailLLM:
    def __init__(self):
        self.calls = []

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        raise RuntimeError("synthetic provider failure before tools")


class RecoveringLLM:
    def __init__(self, response="recovered"):
        self.response = response
        self.calls = []

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        return AIMessage(content=self.response)


class StubConfig:
    config_dir = Path("/nonexistent-zara-turn-failure-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 4},
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {"required_tools": [], "timeout_seconds": 5.0, "max_pending": 4},
        }
        return sections.get(name, {})

    def get_module_search_paths(self):
        return []

    def get_tool_config(self):
        return {"file_tools": False}

    def get_experts_config(self):
        return {"enabled": False, "extra_roots": []}

    def get_agent_system_prompt(self):
        return "Test assistant."


class StubMemory:
    def retrieve(self, _query, k=5):
        return []

    def start_session(self):
        return "session"

    def add_message(self, session, role, text):
        pass

    def summarise_session(self, _session):
        pass


def build_manager(monkeypatch, llm):
    monkeypatch.setattr(AgentManager, "_create_llm_client", lambda _self, _config: llm)
    manager = AgentManager(
        config=StubConfig(),
        memory_manager=StubMemory(),
        principal=PrincipalContext("test:turn-failure", kind="test"),
    )
    manager.llm_client = llm
    manager.tool_registry = SingleToolRegistry()
    return manager


def error_tool_results(history):
    return [
        message for message in history
        if isinstance(message, ToolMessage) and message.status == "error"
    ]


@pytest.mark.asyncio
async def test_failed_tool_turn_commits_provider_valid_group(monkeypatch):
    manager = build_manager(monkeypatch, ToolThenFailLLM())

    with pytest.raises(RuntimeError, match="synthetic provider failure after tools"):
        await manager.process_async(
            "what is 21*2?",
            turn_id="turn-464",
            conversation_id="conv-464",
        )

    history = manager.context_manager.history
    assert any(
        isinstance(message, HumanMessage) and message.content == "what is 21*2?"
        for message in history
    )
    callers = [
        message for message in history
        if isinstance(message, AIMessage) and message.tool_calls
    ]
    assert [call["id"] for call in callers[0].tool_calls] == ["call-1"]
    results = error_tool_results(history)
    assert [message.tool_call_id for message in results] == ["call-1"]

    cleaned = ContextManager._clean_history(list(history))
    assert cleaned == list(history)


@pytest.mark.asyncio
async def test_next_turn_provider_context_contains_error_tool_group(monkeypatch):
    manager = build_manager(monkeypatch, ToolThenFailLLM())

    with pytest.raises(RuntimeError):
        await manager.process_async(
            "what is 21*2?",
            turn_id="turn-464",
            conversation_id="conv-464",
        )

    recovery = RecoveringLLM()
    manager.llm_client = recovery
    await manager.process_async(
        "any luck?",
        turn_id="turn-465",
        conversation_id="conv-464",
    )

    context = recovery.calls[0]
    assert any(
        isinstance(message, HumanMessage) and message.content == "what is 21*2?"
        for message in context
    )
    assert [message.tool_call_id for message in error_tool_results(context)] == ["call-1"]
    assert any(
        isinstance(message, AIMessage) and message.tool_calls for message in context
    )


@pytest.mark.asyncio
async def test_user_cancellation_does_not_commit(monkeypatch):
    llm = BlockedSecondCallLLM()
    manager = build_manager(monkeypatch, llm)

    task = asyncio.create_task(manager.process_async(
        "what is 21*2?",
        turn_id="turn-464",
        conversation_id="conv-464",
    ))
    await asyncio.wait_for(llm.second_call_entered.wait(), timeout=5)
    task.cancel()

    with pytest.raises(asyncio.CancelledError):
        await task

    assert manager.context_manager.history == ()
    assert not manager.context_manager.busy


@pytest.mark.asyncio
async def test_turn_without_tool_activity_still_discards(monkeypatch):
    manager = build_manager(monkeypatch, FirstCallFailLLM())

    with pytest.raises(RuntimeError, match="synthetic provider failure before tools"):
        await manager.process_async(
            "what is 21*2?",
            turn_id="turn-464",
            conversation_id="conv-464",
        )

    assert manager.context_manager.history == ()
    assert not manager.context_manager.busy


@pytest.mark.asyncio
async def test_failure_commit_refuses_unpaired_group(monkeypatch):
    manager = build_manager(monkeypatch, ToolThenFailLLM())
    context = manager.context_manager
    lease = context.begin_turn("turn-unpaired")
    context.note_provider_activity(lease, [
        HumanMessage(content="what is 21*2?"),
        AIMessage(content="", tool_calls=[{"name": "boom", "args": {}, "id": "call-1"}]),
    ])

    assert context.commit_failed_turn(lease) is False
    assert context.history == ()
    context.cancel_turn("turn-unpaired")
    assert not context.busy


def test_clean_history_still_rejects_genuinely_unpaired_group():
    with pytest.raises(ContextError, match="incomplete tool-call/result group"):
        ContextManager._clean_history([
            HumanMessage(content="what is 21*2?"),
            AIMessage(content="", tool_calls=[{"name": "boom", "args": {}, "id": "call-1"}]),
            HumanMessage(content="next"),
        ])
