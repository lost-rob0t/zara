import logging

import pytest
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage, SystemMessage, ToolMessage

from zara.agent.graph import add_messages, validate_and_clean_messages


def ai_with_tools(*tool_ids):
    return AIMessage(
        content="",
        tool_calls=[
            {"id": tool_id, "name": f"tool_{tool_id}", "args": {}}
            for tool_id in tool_ids
        ],
    )


def tool_result(tool_id, content=None):
    return ToolMessage(content=content or tool_id, tool_call_id=tool_id)


def test_zero_tool_calls_are_unchanged():
    messages = [HumanMessage(content="hello"), AIMessage(content="hi")]

    assert validate_and_clean_messages(messages) == messages


def test_single_tool_result_is_preserved():
    ai = ai_with_tools("one")
    result = tool_result("one")

    assert validate_and_clean_messages([ai, result]) == [ai, result]


def test_multiple_results_survive_in_call_order():
    ai = ai_with_tools("one", "two", "three")
    results = [tool_result("three"), tool_result("one"), tool_result("two")]

    cleaned = validate_and_clean_messages([ai, *results])

    assert [message.tool_call_id for message in cleaned[1:]] == ["one", "two", "three"]


def test_duplicate_and_unknown_ids_are_dropped(caplog):
    ai = ai_with_tools("one")

    with caplog.at_level(logging.WARNING):
        cleaned = validate_and_clean_messages([
            ai,
            tool_result("one", "kept"),
            tool_result("one", "duplicate"),
            tool_result("unknown"),
        ])

    assert cleaned == [ai, tool_result("one", "kept")]
    assert "duplicate ToolMessage" in caplog.text
    assert "unknown ToolMessage" in caplog.text


def test_orphan_and_cross_turn_results_are_dropped(caplog):
    ai = ai_with_tools("one", "two")
    human = HumanMessage(content="next turn")

    with caplog.at_level(logging.WARNING):
        cleaned = validate_and_clean_messages([
            tool_result("orphan"),
            ai,
            tool_result("one"),
            human,
            tool_result("two"),
        ])

    assert cleaned == [ai, tool_result("one"), human]
    assert caplog.text.count("orphan ToolMessage") == 2


def test_partial_results_preserve_the_matching_subset():
    ai = ai_with_tools("one", "two")
    result = tool_result("two")

    assert validate_and_clean_messages([ai, result]) == [ai, result]


def test_mixed_historical_turns_remain_provider_compatible():
    first_ai = ai_with_tools("first-a", "first-b")
    second_ai = ai_with_tools("second")
    next_user = HumanMessage(content="continue")
    final_ai = AIMessage(content="done")
    messages = [
        HumanMessage(content="start"),
        first_ai,
        tool_result("first-b"),
        tool_result("first-a"),
        next_user,
        second_ai,
        tool_result("second"),
        final_ai,
    ]

    cleaned = validate_and_clean_messages(messages)

    assert cleaned == [
        messages[0],
        first_ai,
        tool_result("first-a"),
        tool_result("first-b"),
        next_user,
        second_ai,
        tool_result("second"),
        final_ai,
    ]


def test_openai_compatible_tool_messages_follow_their_assistant_call():
    ai = ai_with_tools("call-a", "call-b")
    cleaned = validate_and_clean_messages([
        ai,
        tool_result("call-b"),
        tool_result("call-a"),
    ])

    openai_sequence = [
        {"role": "assistant", "tool_calls": [call["id"] for call in ai.tool_calls]},
        *[
            {"role": "tool", "tool_call_id": message.tool_call_id}
            for message in cleaned[1:]
        ],
    ]

    assert openai_sequence == [
        {"role": "assistant", "tool_calls": ["call-a", "call-b"]},
        {"role": "tool", "tool_call_id": "call-a"},
        {"role": "tool", "tool_call_id": "call-b"},
    ]


def test_anthropic_compatible_results_are_one_contiguous_group():
    ai = ai_with_tools("use-a", "use-b")
    human = HumanMessage(content="next")
    cleaned = validate_and_clean_messages([
        ai,
        tool_result("use-b"),
        tool_result("use-a"),
        human,
    ])

    assert isinstance(cleaned[0], AIMessage)
    assert all(isinstance(message, ToolMessage) for message in cleaned[1:3])
    assert isinstance(cleaned[3], HumanMessage)


def test_graph_reducer_still_appends_messages():
    initial = [HumanMessage(content="first")]
    appended = [AIMessage(content="second")]

    assert add_messages(initial, appended) == [*initial, *appended]


# ----------------------------------------------------------------------
# Issue #463: an in-graph tools→agent transition carrying oversized MCP
# tool payloads must surface a typed failure, never a silent abort.


def chunk(content="", tool_call_chunks=None):
    if tool_call_chunks is None:
        return AIMessageChunk(content=content)
    return AIMessageChunk(content=content, tool_call_chunks=tool_call_chunks)


def tool_call(name, call_id, index):
    return {"name": name, "args": "{}", "id": call_id, "index": index}


OVERSIZED_PAYLOAD = "x" * 50_000
WEB_FETCH_RESULT_CHARS = 4000
BATCH_RESULT_CHARS = 20_000


def make_search_tool(name, payload=OVERSIZED_PAYLOAD):
    from langchain_core.tools import tool as lc_tool

    @lc_tool
    def search() -> str:
        """Returns an oversized MCP-style payload."""
        return payload

    search.name = name
    return search


class OversizedRegistry:
    def __init__(self, payload=OVERSIZED_PAYLOAD, tool_count=2):
        self._tools = {
            f"search_{index}": make_search_tool(f"search_{index}", payload)
            for index in range(1, tool_count + 1)
        }

    def to_langchain_tools(self):
        return list(self._tools.values())

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return self._tools.get(name)


class TwoCallLLM:
    def __init__(self, call_count=2):
        self.call_count = call_count
        self.calls = 0
        self.seen_messages = []

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        self.seen_messages.append(list(messages))
        if any(isinstance(message, ToolMessage) for message in messages):
            yield chunk("Here is what I found.")
            return
        for index in range(self.call_count):
            yield chunk(
                "Searching. " if index == 0 else "",
                tool_call_chunks=[
                    tool_call(f"search_{index + 1}", f"call-{index + 1}", index)
                ],
            )


def budget_context_manager(max_tokens):
    from zara.agent.context import ContextConfig, ContextManager

    return ContextManager(
        system_prompt="base",
        config=ContextConfig(
            max_tokens=max_tokens,
            summary_max_tokens=100,
            skill_max_tokens=100,
        ),
    )


def oversized_state():
    return {
        "messages": [
            SystemMessage(content="base", id="context:base"),
            HumanMessage(content="using websearch tell me more"),
        ],
        "step_count": 0,
        "max_steps": 4,
        "turn_id": "turn-463",
        "conversation_id": "conv-463",
    }


@pytest.mark.asyncio
async def test_oversized_tool_results_surface_typed_failure_instead_of_silent_abort(caplog):
    from zara.agent.context import ContextBudgetError, provider_context_scope
    from zara.agent.graph import run_conversation_loop
    from zara.agent.stream_events import Completed, Failed
    from zara.runtime import bridge as runtime_bridge
    from zara.runtime.events import TurnFailed

    llm = TwoCallLLM()
    stream = []
    subscription = runtime_bridge.subscribe()

    def publish_stream(event):
        stream.append(event)

    manager = budget_context_manager(max_tokens=600)
    lease = manager.begin_turn("turn-463")
    with caplog.at_level(logging.ERROR, logger="zara.agent.graph"):
        with pytest.raises(ContextBudgetError):
            with provider_context_scope(manager, lease):
                await run_conversation_loop(
                    llm,
                    OversizedRegistry(),
                    oversized_state(),
                    stream_publisher=publish_stream,
                )

    assert llm.calls == 1, "the second leg must never reach the model"

    failures = [event for event in stream if isinstance(event, Failed)]
    assert len(failures) == 1
    assert failures[0].error_type == "ContextBudgetError"
    assert not any(isinstance(event, Completed) for event in stream)

    bus_events = []
    while True:
        try:
            bus_events.append(subscription.get_nowait().event)
        except Exception:
            break
    turn_failures = [
        event for event in bus_events if isinstance(event, TurnFailed)
    ]
    assert len(turn_failures) == 1
    assert turn_failures[0].turn_id == "turn-463"
    assert turn_failures[0].conversation_id == "conv-463"
    assert "budget" in turn_failures[0].reason

    assert "turn-463" in caplog.text
    assert "ContextBudgetError" in caplog.text


@pytest.mark.asyncio
async def test_oversized_tool_results_truncate_instead_of_abort():
    from zara.agent.context import provider_context_scope
    from zara.agent.graph import (
        MODEL_HISTORY_TOOL_RESULT_CHARS,
        run_conversation_loop,
    )

    llm = TwoCallLLM()
    stream = []
    manager = budget_context_manager(max_tokens=60000)
    lease = manager.begin_turn("turn-463b")
    with provider_context_scope(manager, lease):
        result = await run_conversation_loop(
            llm,
            OversizedRegistry(),
            oversized_state(),
            stream_publisher=stream.append,
        )

    assert llm.calls == 2
    second_call = llm.seen_messages[1]
    bounded_results = [
        message for message in second_call if isinstance(message, ToolMessage)
    ]
    assert [message.tool_call_id for message in bounded_results] == ["call-1", "call-2"]
    for message in bounded_results:
        assert message.content == "x" * (MODEL_HISTORY_TOOL_RESULT_CHARS - 3) + "..."
        assert len(message.content) == MODEL_HISTORY_TOOL_RESULT_CHARS
    assert OVERSIZED_PAYLOAD not in "".join(
        message.content for message in bounded_results
    )
    assert result["response"] == "Here is what I found."
    from zara.agent.stream_events import Completed
    assert any(isinstance(event, Completed) for event in stream)


@pytest.mark.asyncio
async def test_web_fetch_style_result_survives_untruncated_into_model_history():
    from zara.agent.context import provider_context_scope
    from zara.agent.graph import run_conversation_loop

    llm = TwoCallLLM(call_count=1)
    fetch_payload = "y" * WEB_FETCH_RESULT_CHARS
    manager = budget_context_manager(max_tokens=20000)
    lease = manager.begin_turn("turn-463c")
    with provider_context_scope(manager, lease):
        result = await run_conversation_loop(
            llm,
            OversizedRegistry(payload=fetch_payload, tool_count=1),
            oversized_state(),
            stream_publisher=lambda event: None,
        )

    assert llm.calls == 2
    second_call = llm.seen_messages[1]
    tool_results = [
        message for message in second_call if isinstance(message, ToolMessage)
    ]
    assert [message.tool_call_id for message in tool_results] == ["call-1"]
    assert tool_results[0].content == fetch_payload
    assert result["response"] == "Here is what I found."


@pytest.mark.asyncio
async def test_tool_batch_at_total_chars_bound_truncates_at_history_bound():
    from zara.agent.context import provider_context_scope
    from zara.agent.graph import (
        MODEL_HISTORY_TOOL_RESULT_CHARS,
        run_conversation_loop,
    )

    llm = TwoCallLLM(call_count=1)
    batch_payload = "z" * BATCH_RESULT_CHARS
    manager = budget_context_manager(max_tokens=20000)
    lease = manager.begin_turn("turn-463d")
    with provider_context_scope(manager, lease):
        result = await run_conversation_loop(
            llm,
            OversizedRegistry(payload=batch_payload, tool_count=1),
            oversized_state(),
            stream_publisher=lambda event: None,
        )

    assert llm.calls == 2
    second_call = llm.seen_messages[1]
    tool_results = [
        message for message in second_call if isinstance(message, ToolMessage)
    ]
    assert tool_results[0].content == (
        "z" * (MODEL_HISTORY_TOOL_RESULT_CHARS - 3) + "..."
    )
    assert len(tool_results[0].content) == MODEL_HISTORY_TOOL_RESULT_CHARS
    assert result["response"] == "Here is what I found."


@pytest.mark.asyncio
async def test_stale_context_turn_still_drops_silently(caplog):
    from zara.agent.context import StaleContextTurn, provider_context_scope
    from zara.agent.graph import run_conversation_loop
    from zara.agent.stream_events import Failed
    from zara.runtime import bridge as runtime_bridge
    from zara.runtime.events import TurnFailed

    llm = TwoCallLLM()
    stream = []
    subscription = runtime_bridge.subscribe()
    manager = budget_context_manager(max_tokens=20000)
    lease = manager.begin_turn("turn-463-stale")
    manager.cancel_turn("turn-463-stale")

    with caplog.at_level(logging.ERROR, logger="zara.agent.graph"):
        with pytest.raises(StaleContextTurn):
            with provider_context_scope(manager, lease):
                await run_conversation_loop(
                    llm,
                    OversizedRegistry(),
                    oversized_state(),
                    stream_publisher=stream.append,
                )

    assert llm.calls == 0
    assert not any(isinstance(event, Failed) for event in stream)
    bus_events = []
    while True:
        try:
            bus_events.append(subscription.get_nowait().event)
        except Exception:
            break
    assert not any(isinstance(event, TurnFailed) for event in bus_events)
    assert caplog.text == ""
