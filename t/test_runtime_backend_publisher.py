from __future__ import annotations

import threading

import pytest

from zara.runtime import events
from zara.runtime.backend import LangGraphRuntimeBackend, RuntimeBackend, RuntimeTurnResult
from zara.runtime.commands import SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState


class PublisherAwareBackend(RuntimeBackend):
    def __init__(self) -> None:
        self.publisher = None
        self.started_after_bind = False

    def bind_event_publisher(self, publisher) -> None:
        self.publisher = publisher

    async def start(self) -> None:
        self.started_after_bind = self.publisher is not None

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
    latency_trace=None,
    regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        self.publisher(
            events.ToolStarted(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label="test-backend",
                tool_run_id="tool-1",
                tool_name="calculator",
            )
        )
        return RuntimeTurnResult(response="done")


class ToolResultManager:
    def __init__(self, tool_results) -> None:
        from t.test_backend_turn_services import FakeConversationManager

        self.conversation_manager = FakeConversationManager()
        self.process_async_result = {"response": "done", "tool_results": tool_results}

    async def process_async(self, text, **kwargs):
        return self.process_async_result


def test_runtime_host_binds_custom_publisher_into_backend():
    backend = PublisherAwareBackend()
    published = []
    output_ready = threading.Event()

    def publisher(event):
        published.append(event)
        if isinstance(event, events.OutputReady):
            output_ready.set()
        return None

    host = RuntimeHost(lambda: backend, publisher=publisher)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="exercise publisher", conversation_id="conversation-1")
        ).result(timeout=5)
        assert receipt.turn_id is not None
        assert output_ready.wait(timeout=5)
        assert backend.publisher is publisher
        assert backend.started_after_bind is True
        assert any(
            isinstance(event, events.ToolStarted)
            and event.turn_id == receipt.turn_id
            and event.tool_name == "calculator"
            for event in published
        )
    finally:
        if host.state not in {
            RuntimeHostState.NEW,
            RuntimeHostState.STOPPED,
            RuntimeHostState.FAILED,
        }:
            host.shutdown("test cleanup").result(timeout=5)
        host.join(timeout=5)


@pytest.mark.asyncio
async def test_langgraph_backend_publishes_bounded_tool_result_payload():
    manager = ToolResultManager(
        [
            {"tool": "calc", "success": True, "result": "4"},
            {"tool": "shell", "success": False, "result": "exit 1"},
            {"tool": "web", "success": True, "result": "x" * 500},
        ]
    )
    backend = LangGraphRuntimeBackend(lambda: manager)
    await backend.start()
    published = []
    backend.bind_event_publisher(published.append)

    result = await backend.submit_turn(
        "run the tools",
        turn_id="turn-tools",
        conversation_id="conversation-tools",
    )

    completions = [event for event in published if isinstance(event, events.ToolCompleted)]
    failures = [event for event in published if isinstance(event, events.ToolFailed)]
    assert [(event.tool_name, event.result) for event in completions] == [
        ("calc", "4"),
        ("web", "x" * 280),
    ]
    assert [(event.tool_name, event.result) for event in failures] == [("shell", "exit 1")]
    assert all(event.turn_id == "turn-tools" for event in published)
    assert all(event.conversation_id == "conversation-tools" for event in published)
    assert result.tool_results[0] == {"tool": "calc", "success": True, "result": "4"}


@pytest.mark.asyncio
async def test_langgraph_backend_without_publisher_ignores_tool_results():
    manager = ToolResultManager([{"tool": "calc", "success": True, "result": "4"}])
    backend = LangGraphRuntimeBackend(lambda: manager)
    await backend.start()

    result = await backend.submit_turn("run the tools", turn_id="turn-tools")

    assert result.response == "done"
    assert result.tool_results[0]["result"] == "4"
