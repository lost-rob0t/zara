import asyncio
from unittest.mock import Mock

import pytest
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage, ToolMessage
from langchain_core.tools import tool
from langgraph.runtime import ExecutionInfo

from zara.agent.graph import create_tools_node, run_conversation_loop
from zara.agent.stream_events import ToolResult
from zara.runtime import events


@tool
def fine() -> str:
    """Always succeeds."""
    return "ok"


@tool
def boom() -> str:
    """Always fails with a credential-bearing message."""
    raise ValueError(
        "upstream call failed api_key=sk-supersecret-token-value "
        "and bearer eyJhbGciOi-debug-token refused"
    )


LONG_PAYLOAD = "9" * 600


@tool
def boom_long() -> str:
    """Always fails with an oversized message carrying a trailing credential."""
    raise ValueError(f"driver exploded {LONG_PAYLOAD} api_key=sk-trailing-secret")


@tool
def long_ok() -> str:
    """Succeeds with an oversized payload that history bounding must clip."""
    return "z" * 16500


class ExplodingRegistry:
    def to_langchain_tools(self):
        return [boom, fine, boom_long, long_ok]

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return {"boom": boom, "fine": fine, "boom_long": boom_long, "long_ok": long_ok}.get(name)


class ApprovingRegistry(ExplodingRegistry):
    def requires_approval(self, name, conversation_id=None, args=None):
        return name == "boom"


def _tool_node_config():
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


def _state(tool_calls, decisions=None):
    return {
        "messages": [AIMessage(content="", tool_calls=tool_calls)],
        "turn_id": "turn-462",
        "conversation_id": "conversation-462",
        "tool_decisions": decisions or {},
    }


def _call(name, call_id):
    return {"name": name, "args": {}, "id": call_id, "type": "tool_call"}


# ---------------------------------------------------------------------------
# Issue #462 test 1: a failing tool among sibling calls must not abort the turn


@pytest.mark.asyncio
async def test_failing_tool_among_siblings_executes_remaining_calls():
    published = []
    node = create_tools_node(ExplodingRegistry(), publisher=published.append)
    output = await node(
        _state([_call("boom", "call-1"), _call("fine", "call-2")]),
        _tool_node_config(),
    )

    results = output["messages"]
    assert [getattr(m, "tool_call_id", None) for m in results] == ["call-1", "call-2"]
    failed = results[0]
    assert isinstance(failed, ToolMessage)
    assert failed.status == "error"
    assert failed.name == "boom"
    succeeded = results[1]
    assert succeeded.status != "error"
    assert succeeded.content == "ok"

    failed_events = [
        event
        for event in published
        if isinstance(event, events.ToolFailed) and event.tool_run_id == "call-1"
    ]
    assert len(failed_events) == 1
    completed_events = [
        event
        for event in published
        if isinstance(event, events.ToolCompleted) and event.tool_run_id == "call-2"
    ]
    assert len(completed_events) == 1


@pytest.mark.asyncio
async def test_failure_reason_is_bounded_summary_not_generic_string():
    published = []
    node = create_tools_node(ExplodingRegistry(), publisher=published.append)
    await node(_state([_call("boom", "call-1")]), _tool_node_config())

    failure = next(
        event for event in published if isinstance(event, events.ToolFailed)
    )
    assert failure.reason != "tool execution failed"
    assert "ValueError" in failure.reason


@pytest.mark.asyncio
async def test_error_text_is_bounded_and_secret_free():
    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("boom", "call-1")]), _tool_node_config())

    failed = output["messages"][0]
    assert failed.tool_call_id == "call-1"
    assert "sk-supersecret-token-value" not in failed.content
    assert "eyJhbGciOi-debug-token" not in failed.content
    assert "<redacted>" in failed.content
    assert "ValueError" in failed.content
    assert len(failed.content) <= 400


@pytest.mark.asyncio
async def test_oversized_error_text_is_truncated():
    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("boom_long", "call-1")]), _tool_node_config())

    failed = output["messages"][0]
    assert len(failed.content) <= 400
    assert failed.content.endswith("...")
    assert "sk-trailing-secret" not in failed.content


@pytest.mark.asyncio
async def test_tool_produced_results_are_bounded_for_history():
    from zara.agent.graph import MODEL_HISTORY_TOOL_RESULT_CHARS

    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("boom", "call-1"), _call("fine", "call-2")]), _tool_node_config())

    for message in output["messages"]:
        assert len(message.content) <= MODEL_HISTORY_TOOL_RESULT_CHARS


@pytest.mark.asyncio
async def test_clipped_tool_results_carry_truncation_metadata():
    from zara.agent.graph import MODEL_HISTORY_TOOL_RESULT_CHARS

    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("long_ok", "call-1")]), _tool_node_config())

    clipped = output["messages"][0]
    assert clipped.additional_kwargs["zara_truncated"] == {
        "shown": MODEL_HISTORY_TOOL_RESULT_CHARS,
        "total": 16500,
    }
    assert clipped.content.endswith("...")


@pytest.mark.asyncio
async def test_unclipped_tool_results_carry_no_truncation_metadata():
    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("fine", "call-1")]), _tool_node_config())

    message = output["messages"][0]
    assert "zara_truncated" not in message.additional_kwargs


@pytest.mark.asyncio
async def test_invalid_executor_result_becomes_error_tool_message(monkeypatch):
    from langgraph.prebuilt import ToolNode as RealToolNode

    class BrokenToolNode(RealToolNode):
        async def ainvoke(self, input, config=None, **kwargs):
            return {"messages": []}

    monkeypatch.setattr("zara.agent.graph.ToolNode", BrokenToolNode)
    node = create_tools_node(ExplodingRegistry(), publisher=lambda event: None)
    output = await node(_state([_call("boom", "call-1")]), _tool_node_config())

    failed = output["messages"][0]
    assert isinstance(failed, ToolMessage)
    assert failed.status == "error"
    assert failed.tool_call_id == "call-1"
    assert "invalid result" in failed.content


@pytest.mark.asyncio
async def test_invalid_tool_call_metadata_becomes_error_result():
    published = []
    node = create_tools_node(ExplodingRegistry(), publisher=published.append)
    output = await node(
        _state([{"name": "boom", "args": {}, "id": None, "type": "tool_call"}]),
        _tool_node_config(),
    )

    assert output["messages"] == []
    assert any(
        isinstance(event, events.ToolFailed) for event in published
    )


# ---------------------------------------------------------------------------
# Issue #462 test 3: approval denial is a denial ToolMessage, not an exception


@pytest.mark.asyncio
async def test_approval_denied_produces_denial_tool_message_and_continues():
    published = []
    node = create_tools_node(
        ApprovingRegistry(),
        publisher=published.append,
        stream_publisher=lambda event: None,
    )
    output = await node(
        _state(
            [_call("boom", "call-1"), _call("fine", "call-2")],
            decisions={"call-1": {"decision": "reject"}},
        ),
        _tool_node_config(),
    )

    results = output["messages"]
    assert results[0].status == "error"
    assert results[0].tool_call_id == "call-1"
    assert "not approved" in results[0].content
    assert results[1].tool_call_id == "call-2"
    assert results[1].status != "error"


# ---------------------------------------------------------------------------
# Genuine user cancellation still unwinds


@pytest.mark.asyncio
async def test_user_cancellation_still_unwinds_without_error_result():
    from langchain_core.tools import tool as lc_tool

    entered = asyncio.Event()

    @lc_tool
    async def slow() -> str:
        """Blocks until cancelled."""
        entered.set()
        await asyncio.Event().wait()

    class SlowRegistry:
        def to_langchain_tools(self):
            return [slow]

        def requires_approval(self, name, conversation_id=None, args=None):
            return False

        def get_tool(self, name):
            return slow

    published = []
    node = create_tools_node(SlowRegistry(), publisher=published.append)
    invocation = asyncio.create_task(
        node(_state([_call("slow", "call-1")]), _tool_node_config())
    )
    entry_task = asyncio.create_task(asyncio.to_thread(entered.wait, 1.0))
    done, _ = await asyncio.wait(
        {entry_task, invocation},
        return_when=asyncio.FIRST_COMPLETED,
    )
    assert invocation not in done, "tool node finished before entering the tool body"
    assert entered.is_set()

    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation

    assert not any(
        isinstance(event, events.ToolFailed) for event in published
    )
    assert any(
        isinstance(event, events.ToolCancelled) for event in published
    )


# ---------------------------------------------------------------------------
# Issue #462 tests 1+2 end to end: the model sees the error and recovers


def chunk(content="", tool_call_chunks=None):
    if tool_call_chunks is None:
        return AIMessageChunk(content=content)
    return AIMessageChunk(content=content, tool_call_chunks=tool_call_chunks)


RECOVERY_TEXT = "The first tool failed; I continued with the fallback and here is the summary."


class RecoveryLLM:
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
        yield AIMessageChunk(content="Let me check both. ")
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {"name": "boom", "args": "{}", "id": "call-1", "index": 0}
            ],
        )
        yield AIMessageChunk(
            content="",
            tool_call_chunks=[
                {"name": "fine", "args": "{}", "id": "call-2", "index": 1}
            ],
        )


@pytest.mark.asyncio
async def test_turn_completes_and_model_recovers_after_tool_failure():
    llm = RecoveryLLM()
    recorder = []
    state = {
        "messages": [HumanMessage(content="run both")],
        "step_count": 0,
        "max_steps": 4,
        "turn_id": "turn-462-e2e",
        "conversation_id": "conv-462-e2e",
    }
    result = await run_conversation_loop(
        llm,
        ExplodingRegistry(),
        state,
        stream_publisher=recorder.append,
    )

    assert llm.calls == 2
    second_call_messages = llm.seen_messages[1]
    error_results = [
        message
        for message in second_call_messages
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ]
    assert len(error_results) == 1
    assert error_results[0].status == "error"
    assert "sk-supersecret-token-value" not in error_results[0].content

    assert result["response"] == RECOVERY_TEXT
    tool_results = result["tool_results"]
    assert [entry["tool"] for entry in tool_results] == ["boom", "fine"]
    assert [entry["success"] for entry in tool_results] == [False, True]

    result_events = [
        event for event in recorder if isinstance(event, ToolResult)
    ]
    assert [event.id for event in result_events] == ["call-1", "call-2"]
