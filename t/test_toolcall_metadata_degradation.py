"""Malformed tool-call metadata degrades per call, not per turn (issue #482).

A tool call whose name is outside [A-Za-z0-9_.:-]+ or whose id is over-long
must yield an error ToolMessage for that call while valid siblings continue.
The duplicate-id rule stays: the first call proceeds, later duplicates are
refused with a keyed corrective result. Unkeyable (empty/None) ids keep the
unapproved-tool-path shape: a ToolFailed event and no ToolMessage, because
validate_and_clean_messages drops any result after an unkeyable call and the
resulting mismatch would abort the next agent leg.
"""

import asyncio

import pytest
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage, ToolMessage
from langchain_core.tools import tool

from zara.agent.graph import (
    create_approval_node,
    create_tools_node,
    run_conversation_loop,
    validate_and_clean_messages,
)
from zara.agent.stream_events import Failed, ToolResult
from zara.runtime import events


_invocations = {"fine": 0}


@tool
def fine() -> str:
    """Always succeeds."""
    _invocations["fine"] += 1
    return "ok"


class Registry:
    def to_langchain_tools(self):
        return [fine]

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return {"fine": fine}.get(name)


def _state(tool_calls, decisions=None, ai_id="ai-482"):
    return {
        "messages": [
            AIMessage(content="", tool_calls=tool_calls, id=ai_id),
        ],
        "turn_id": "turn-482",
        "conversation_id": "conversation-482",
        "tool_decisions": decisions or {},
    }


def _apply_update(state_messages, output_messages):
    """Mirror add_messages' replace-by-id upsert for the repaired assistant turn."""
    updated = list(state_messages)
    for message in output_messages:
        for index, existing in enumerate(updated):
            if getattr(existing, "id", None) and existing.id == getattr(message, "id", None):
                updated[index] = message
                break
        else:
            updated.append(message)
    return updated


def _call(name, call_id):
    return {"name": name, "args": {}, "id": call_id, "type": "tool_call"}


def _tool_node_config():
    from unittest.mock import Mock
    from langgraph.runtime import ExecutionInfo

    runtime = Mock()
    runtime.store = None
    runtime.context = None
    runtime.stream_writer = lambda *args, **kwargs: None
    runtime.execution_info = ExecutionInfo(
        checkpoint_id="test-cp",
        checkpoint_ns="",
        task_id="test-task",
    )
    runtime.server_info = None
    return {"configurable": {"__pregel_runtime": runtime}}


def _reset_invocations():
    _invocations["fine"] = 0


def _results(output):
    return [m for m in output["messages"] if isinstance(m, ToolMessage)]


def _history_stays_provider_compatible(state_messages, tool_results):
    history = list(state_messages) + list(tool_results)
    original = [m.tool_call_id for m in history if isinstance(m, ToolMessage)]
    cleaned = validate_and_clean_messages(history)
    cleaned_ids = [m.tool_call_id for m in cleaned if isinstance(m, ToolMessage)]
    assert original == cleaned_ids, (
        "degraded history must stay provider-compatible: "
        f"original={original} cleaned={cleaned_ids}"
    )


# ---------------------------------------------------------------------------
# Issue recipe: invalid name yields an error ToolMessage, siblings continue


@pytest.mark.asyncio
async def test_invalid_tool_name_yields_error_tool_message_and_sibling_continues():
    registry = Registry()
    _reset_invocations()
    published = []
    streamed = []
    node = create_tools_node(
        registry,
        publisher=published.append,
        stream_publisher=streamed.append,
    )
    output = await node(
        _state([_call("rm -rf everything!!", "call-1"), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-1", "call-2"]
    failed = results[0]
    assert isinstance(failed, ToolMessage)
    assert failed.status == "error"
    assert "metadata" in failed.content.lower()
    succeeded = results[1]
    assert succeeded.status != "error"
    assert _invocations["fine"] == 1

    assert any(
        isinstance(event, events.ToolFailed) and event.tool_run_id == "call-1"
        for event in published
    )
    assert any(
        isinstance(event, events.ToolCompleted) and event.tool_run_id == "call-2"
        for event in published
    )
    assert any(
        isinstance(event, ToolResult) and event.id == "call-1"
        for event in streamed
    )


# ---------------------------------------------------------------------------
# Over-long id: error ToolMessage keyed by the raw id


@pytest.mark.asyncio
async def test_overlong_tool_run_id_yields_keyed_error_tool_message():
    from zara.agent.approval import MAX_TOOL_RUN_ID_LENGTH

    long_id = "x" * (MAX_TOOL_RUN_ID_LENGTH + 1)
    registry = Registry()
    _reset_invocations()
    node = create_tools_node(registry, publisher=lambda event: None)
    output = await node(
        _state([_call("fine", long_id), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    results = _results(output)
    assert results[0].tool_call_id == long_id
    assert results[0].status == "error"
    assert results[1].status != "error"
    assert _invocations["fine"] == 1


# ---------------------------------------------------------------------------
# Empty id: ToolFailed event only, no unkeyable ToolMessage


@pytest.mark.asyncio
async def test_empty_tool_run_id_publishes_failure_without_unkeyable_result():
    registry = Registry()
    _reset_invocations()
    published = []
    node = create_tools_node(registry, publisher=published.append)
    output = await node(
        _state([_call("fine", ""), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    assert any(
        isinstance(event, events.ToolFailed) and event.tool_run_id == ""
        for event in published
    )
    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-2"]
    assert _invocations["fine"] == 1


# ---------------------------------------------------------------------------
# Duplicate ids: first executes, later duplicates are refused and removed


@pytest.mark.asyncio
async def test_duplicate_tool_run_ids_execute_first_and_refuse_later_duplicates():
    registry = Registry()
    _reset_invocations()
    published = []
    node = create_tools_node(registry, publisher=published.append)
    output = await node(
        _state([_call("fine", "call-1"), _call("fine", "call-1")]),
        _tool_node_config(),
    )

    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-1"]
    assert results[0].status != "error"
    assert _invocations["fine"] == 1
    assert any(
        isinstance(event, events.ToolFailed) and event.tool_run_id == "call-1"
        for event in published
    )
    repaired = [
        message
        for message in output["messages"]
        if isinstance(message, AIMessage)
    ]
    assert len(repaired) == 1
    assert repaired[0].id == "ai-482"
    assert repaired[0].tool_calls == [_call("fine", "call-1")]


# ---------------------------------------------------------------------------
# Empty ids: refusal event only and the unkeyable call is removed


@pytest.mark.asyncio
async def test_empty_tool_run_id_publishes_failure_without_unkeyable_result():
    registry = Registry()
    _reset_invocations()
    published = []
    node = create_tools_node(registry, publisher=published.append)
    output = await node(
        _state([_call("fine", ""), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    assert any(
        isinstance(event, events.ToolFailed) and event.tool_run_id == ""
        for event in published
    )
    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-2"]
    assert _invocations["fine"] == 1
    repaired = [
        message for message in output["messages"] if isinstance(message, AIMessage)
    ]
    assert repaired[0].tool_calls == [_call("fine", "call-2")]


# ---------------------------------------------------------------------------
# Mixed batch: only malformed calls degrade


@pytest.mark.asyncio
async def test_mixed_batch_degrades_only_invalid_calls():
    registry = Registry()
    _reset_invocations()
    node = create_tools_node(registry, publisher=lambda event: None)
    output = await node(
        _state(
            [
                _call("rm -rf everything!!", "call-1"),
                _call("fine", "call-2"),
                _call("fine", ""),
                _call("fine", "call-4"),
            ]
        ),
        _tool_node_config(),
    )

    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == [
        "call-1",
        "call-2",
        "call-4",
    ]
    assert results[0].status == "error"
    assert results[1].status != "error"
    assert results[2].status != "error"
    assert _invocations["fine"] == 2


# ---------------------------------------------------------------------------
# Valid-only batch is unchanged


@pytest.mark.asyncio
async def test_valid_only_batch_executes_every_call():
    registry = Registry()
    _reset_invocations()
    node = create_tools_node(registry, publisher=lambda event: None)
    output = await node(
        _state([_call("fine", "call-1"), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    results = _results(output)
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-1", "call-2"]
    assert all(m.status != "error" for m in results)
    assert _invocations["fine"] == 2


# ---------------------------------------------------------------------------
# Degraded history stays provider-compatible


def _assert_clean_history_contract(history):
    for message in history:
        if isinstance(message, AIMessage) and message.tool_calls:
            ids = [call["id"] for call in message.tool_calls]
            assert len(ids) == len(set(ids)), f"duplicate ids survive: {ids}"
            assert all(ids), f"empty ids survive: {ids}"


@pytest.mark.asyncio
async def test_degraded_history_stays_provider_compatible():
    registry = Registry()
    _reset_invocations()
    node = create_tools_node(registry, publisher=lambda event: None)
    base_state = _state(
        [
            _call("rm -rf everything!!", "call-1"),
            _call("fine", "call-2"),
            _call("fine", "call-1"),
            _call("fine", "call-4"),
        ]
    )
    output = await node(base_state, _tool_node_config())
    history = _apply_update(base_state["messages"], output["messages"])
    _history_stays_provider_compatible(history, [])
    _assert_clean_history_contract(history)

    empty_state = _state([_call("fine", ""), _call("fine", "call-2")])
    empty_output = await node(empty_state, _tool_node_config())
    empty_history = _apply_update(empty_state["messages"], empty_output["messages"])
    _history_stays_provider_compatible(empty_history, [])
    _assert_clean_history_contract(empty_history)

    keyed_state = _state(
        [
            _call("rm -rf everything!!", "call-1"),
            _call("fine", "x" * 300),
        ]
    )
    keyed_output = await node(keyed_state, _tool_node_config())
    keyed_history = _apply_update(keyed_state["messages"], keyed_output["messages"])
    _history_stays_provider_compatible(keyed_history, [])
    _assert_clean_history_contract(keyed_history)
    keyed_results = _results(keyed_output)
    assert keyed_results[0].tool_call_id == "call-1"
    assert keyed_results[1].tool_call_id == "x" * 300
    assert all(m.status == "error" for m in keyed_results)


@pytest.mark.asyncio
async def test_valid_batch_leaves_the_assistant_message_unrepaired():
    registry = Registry()
    _reset_invocations()
    node = create_tools_node(registry, publisher=lambda event: None)
    output = await node(
        _state([_call("fine", "call-1")]),
        _tool_node_config(),
    )
    assert not any(isinstance(m, AIMessage) for m in output["messages"])


# ---------------------------------------------------------------------------
# Approval node: malformed metadata skips the call instead of aborting


class _ApprovalRegistry(Registry):
    def requires_approval(self, name, conversation_id=None, args=None):
        return name == "fine"


def test_approval_node_skips_invalid_metadata_and_gates_valid_siblings(monkeypatch):
    interrupted = []

    def fake_interrupt(payload):
        interrupted.append(payload)
        return {"decision": "approve"}

    monkeypatch.setattr(
        "zara.agent.graph.interrupt", fake_interrupt
    )
    node = create_approval_node(_ApprovalRegistry())
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    _call("rm -rf everything!!", "call-1"),
                    _call("fine", "call-2"),
                ],
            )
        ],
        "conversation_id": "conv-482",
    }

    decisions = node(state)["tool_decisions"]
    assert decisions == {"call-2": {"decision": "approve"}}
    assert [payload["tool_run_id"] for payload in interrupted] == ["call-2"]


def test_approval_node_accepts_duplicate_free_batch_and_flags_duplicates(monkeypatch):
    interrupted = []

    def fake_interrupt(payload):
        interrupted.append(payload)
        return {"decision": "approve"}

    monkeypatch.setattr("zara.agent.graph.interrupt", fake_interrupt)
    node = create_approval_node(_ApprovalRegistry())
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[_call("fine", "call-1"), _call("fine", "call-1")],
            )
        ],
        "conversation_id": "conv-482",
    }

    decisions = node(state)["tool_decisions"]
    assert decisions == {"call-1": {"decision": "approve"}}
    assert [payload["tool_run_id"] for payload in interrupted] == ["call-1"]


# ---------------------------------------------------------------------------
# Loop level: the model sees the corrective result and the turn completes


def chunk(content="", tool_call_chunks=None):
    if tool_call_chunks is None:
        return AIMessageChunk(content=content)
    return AIMessageChunk(content=content, tool_call_chunks=tool_call_chunks)


RECOVERY_TEXT = "The malformed call was rejected; I used the supported tool instead."


class MalformedThenRecoveryLLM:
    def __init__(self):
        self.calls = 0
        self.seen_messages = []

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        self.seen_messages.append(list(messages))
        if isinstance(messages[-1], ToolMessage):
            yield AIMessageChunk(content=RECOVERY_TEXT)
            return
        yield AIMessageChunk(content="Trying both. ")
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {
                    "name": "rm -rf everything!!",
                    "args": "{}",
                    "id": "call-1",
                    "index": 0,
                }
            ],
        )
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {"name": "fine", "args": "{}", "id": "call-2", "index": 1}
            ],
        )


class MalformedOnlyLLM:
    def __init__(self):
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        aggregated = AIMessageChunk(content="")
        async for piece in self.astream(messages):
            aggregated = aggregated + piece
        return AIMessage(
            content=aggregated.content,
            tool_calls=aggregated.tool_calls,
            id=aggregated.id,
        )

    async def astream(self, messages):
        self.calls += 1
        yield AIMessageChunk(content="")
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {
                    "name": "rm -rf everything!!",
                    "args": "{}",
                    "id": "call-1",
                    "index": 0,
                }
            ],
        )


@pytest.mark.asyncio
async def test_turn_completes_and_model_recovers_from_malformed_tool_call():
    llm = MalformedThenRecoveryLLM()
    published = []
    streamed = []
    state = {
        "messages": [HumanMessage(content="clean this up")],
        "step_count": 0,
        "max_steps": 4,
        "turn_id": "turn-482-e2e",
        "conversation_id": "conv-482-e2e",
    }
    result = await run_conversation_loop(
        llm,
        Registry(),
        state,
        publisher=published.append,
        stream_publisher=streamed.append,
    )

    assert llm.calls == 2
    assert result["response"] == RECOVERY_TEXT
    assert not any(isinstance(event, Failed) for event in streamed)
    second_leg = llm.seen_messages[1]
    corrective = [
        message
        for message in second_leg
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ]
    assert len(corrective) == 1
    assert corrective[0].status == "error"
    sibling = [
        message
        for message in second_leg
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-2"
    ]
    assert len(sibling) == 1 and sibling[0].status != "error"
    assert any(
        isinstance(event, events.ToolFailed) and event.tool_run_id == "call-1"
        for event in published
    )


@pytest.mark.asyncio
async def test_repeated_malformed_calls_terminate_at_step_budget():
    llm = MalformedOnlyLLM()
    state = {
        "messages": [HumanMessage(content="do it")],
        "step_count": 0,
        "max_steps": 2,
        "turn_id": "turn-482-budget",
        "conversation_id": "conv-482-budget",
    }
    result = await asyncio.wait_for(
        run_conversation_loop(llm, Registry(), state),
        timeout=10,
    )

    assert llm.calls == 2
    assert result["response"]
