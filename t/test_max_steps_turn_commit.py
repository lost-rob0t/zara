"""A max_steps-exhausted turn must commit and answer gracefully (issue #481).

When the step budget ends the turn while the model still wants tools, the
final AIMessage carries unanswered tool_calls. Committing that history used
to raise ContextError("incomplete tool-call/result group"), discarding the
whole turn: the user got AgentFailed instead of the graceful stuck-loop
reply. One error ToolMessage per pending call id must be synthesized before
commit so the group is complete.
"""

from __future__ import annotations

import time
from pathlib import Path
import threading

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage, ToolMessage
from langchain_core.tools import tool

from zara.agent import AgentManager
from zara.agent.context import ContextManager
from zara.agent.graph import run_conversation_loop
from zara.agent.stream_events import ToolResult
from zara.principals import PrincipalContext
from zara.runtime import events
from zara.runtime.backend import LangGraphRuntimeBackend
from zara.runtime.commands import SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState


@tool("echo_tool")
def echo_tool() -> str:
    """Always succeeds without approval."""
    return "echo ok"


class EchoToolRegistry:
    def to_langchain_tools(self):
        return [echo_tool]

    def requires_approval(self, _name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return echo_tool if name == "echo_tool" else None


class AlwaysToolLLM:
    """Every response wants the same non-approval tool again."""

    def __init__(self, *, calls_per_response=1):
        self.calls_per_response = calls_per_response
        self.calls = []

    def bind_tools(self, _tools):
        return self

    def _response(self, request_index):
        ids = [
            f"call-{request_index}-{index + 1}"
            for index in range(self.calls_per_response)
        ]
        return AIMessage(
            content="",
            tool_calls=[
                {"name": "echo_tool", "args": {}, "id": call_id, "type": "tool_call"}
                for call_id in ids
            ],
        )

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        return self._response(len(self.calls))


class FinalAnswerLLM(AlwaysToolLLM):
    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        if any(isinstance(message, ToolMessage) for message in messages):
            return AIMessage(content="Here is what I found.")
        return self._response(len(self.calls))


def max_steps_state(max_steps=2):
    return {
        "messages": [
            SystemMessage(content="base", id="context:base"),
            HumanMessage(content="what is 21*2?"),
        ],
        "step_count": 0,
        "max_steps": max_steps,
        "turn_id": "turn-481",
        "conversation_id": "conv-481",
    }


def error_tool_results(messages):
    return [
        message for message in messages
        if isinstance(message, ToolMessage) and message.status == "error"
    ]


@pytest.mark.asyncio
async def test_budget_ended_turn_synthesizes_one_error_result_per_pending_call():
    llm = AlwaysToolLLM()
    published = []
    result = await run_conversation_loop(
        llm,
        EchoToolRegistry(),
        max_steps_state(),
        stream_publisher=published.append,
    )

    assert len(llm.calls) == 2, "the budget must end the turn on the second request"
    synthesized = error_tool_results(result["messages"])
    assert [message.tool_call_id for message in synthesized] == ["call-2-1"]
    for message in synthesized:
        assert message.status == "error"
        assert message.content == "step budget exhausted"
        assert message.name == "echo_tool"
    streamed_results = [
        event for event in published if isinstance(event, ToolResult)
    ]
    assert streamed_results == [
        ToolResult(name="echo_tool", id="call-1-1"),
        ToolResult(name="echo_tool", id="call-2-1"),
    ]


@pytest.mark.asyncio
async def test_budget_ended_turn_with_multiple_pending_calls_closes_each_id():
    llm = AlwaysToolLLM(calls_per_response=2)
    published = []
    result = await run_conversation_loop(
        llm,
        EchoToolRegistry(),
        max_steps_state(),
        stream_publisher=published.append,
    )

    synthesized = error_tool_results(result["messages"])
    assert [message.tool_call_id for message in synthesized] == [
        "call-2-1",
        "call-2-2",
    ]
    streamed_results = [
        event for event in published if isinstance(event, ToolResult)
    ]
    assert streamed_results == [
        ToolResult(name="echo_tool", id="call-1-1"),
        ToolResult(name="echo_tool", id="call-1-2"),
        ToolResult(name="echo_tool", id="call-2-1"),
        ToolResult(name="echo_tool", id="call-2-2"),
    ]


@pytest.mark.asyncio
async def test_budget_ended_group_passes_history_cleanliness_validation():
    llm = AlwaysToolLLM()
    result = await run_conversation_loop(llm, EchoToolRegistry(), max_steps_state())

    cleaned = ContextManager._clean_history(list(result["messages"]))
    assert cleaned == [
        message for message in result["messages"]
        if not isinstance(message, SystemMessage)
    ]


@pytest.mark.asyncio
async def test_budget_ended_turn_returns_graceful_stuck_loop_response():
    llm = AlwaysToolLLM()
    result = await run_conversation_loop(llm, EchoToolRegistry(), max_steps_state())

    assert result["response"] == "I got stuck in a tool loop and had to stop."


@pytest.mark.asyncio
async def test_final_answer_turn_gets_no_synthesized_error_results():
    llm = FinalAnswerLLM()
    result = await run_conversation_loop(llm, EchoToolRegistry(), max_steps_state())

    assert result["response"] == "Here is what I found."
    assert error_tool_results(result["messages"]) == []


class MaxStepsConfig:
    config_dir = Path("/nonexistent-zara-max-steps-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 2},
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
    def __init__(self):
        self.messages = []

    def retrieve(self, _query, k=5):
        return []

    def start_session(self):
        return "session"

    def add_message(self, session, role, text):
        self.messages.append((session, role, text))

    def summarise_session(self, _session):
        pass


class EventRecorder:
    def __init__(self) -> None:
        self.events: list[events.RuntimeEvent] = []
        self.output_ready = threading.Event()

    def __call__(self, event: events.RuntimeEvent):
        self.events.append(event)
        if isinstance(event, events.OutputReady):
            self.output_ready.set()
        return None


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def build_runtime(monkeypatch, llm):
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: llm,
    )
    manager = AgentManager(
        config=MaxStepsConfig(),
        memory_manager=StubMemory(),
        principal=PrincipalContext("test:max-steps", kind="test"),
    )
    manager.tool_registry.register_tool(echo_tool)
    recorder = EventRecorder()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
    )
    return host, recorder, manager


def test_exhausted_turn_completes_with_graceful_reply_and_committed_history(monkeypatch):
    llm = AlwaysToolLLM()
    host, recorder, manager = build_runtime(monkeypatch, llm)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="what is 21*2?", conversation_id="conversation-481")
        ).result(timeout=5)
        assert receipt.turn_id is not None

        deadline = time.monotonic() + 5
        while time.monotonic() < deadline:
            if recorder.output_ready.is_set() or any(
                isinstance(event, events.AgentFailed)
                for event in recorder.events
                if event.turn_id == receipt.turn_id
            ):
                break
            time.sleep(0.05)

        turn_events = [
            event for event in recorder.events
            if event.turn_id == receipt.turn_id
        ]
        failures = [
            event for event in turn_events
            if isinstance(event, events.AgentFailed)
        ]
        assert not failures, f"turn failed instead of completing: {failures[0].reason}"
        assert recorder.output_ready.wait(timeout=5), "no OutputReady"

        responses = [
            event.text for event in turn_events
            if isinstance(event, events.ResponseText)
        ]
        assert responses == ["I got stuck in a tool loop and had to stop."]
        assert any(isinstance(event, events.AgentCompleted) for event in turn_events)

        history = manager.context_manager.history
        assert any(
            isinstance(message, HumanMessage) and message.content == "what is 21*2?"
            for message in history
        )
        callers = [
            message for message in history
            if isinstance(message, AIMessage) and message.tool_calls
        ]
        assert [call["id"] for call in callers[0].tool_calls] == ["call-1-1"]
        assert [call["id"] for call in callers[1].tool_calls] == ["call-2-1"]
        assert [message.tool_call_id for message in error_tool_results(history)] == [
            "call-2-1"
        ]

        cleaned = ContextManager._clean_history(list(history))
        assert cleaned == list(history)
    finally:
        stop_host(host)
