"""Post-cancel completion observation for sync cancellable tools (#484)."""

import asyncio
import logging
import threading
import time
from unittest.mock import Mock

import pytest
from langchain_core.messages import AIMessage
from langchain_core.tools import tool
from langgraph.runtime import ExecutionInfo

from zara.agent import tool_cancellation
from zara.agent.graph import create_tools_node
from zara.agent.tools.registry import ToolRegistry
from zara.plugins import current_tool_cancellation
from zara.runtime import events

TOOL_CANCELLATION_LOGGER = "zara.agent.tool_cancellation"

_STOPPED_CLAIMS = ("stopped", "terminated", "killed", "halted", "aborted")


def _state(name: str, call_id: str, args=None):
    return {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    {
                        "name": name,
                        "args": dict(args or {}),
                        "id": call_id,
                        "type": "tool_call",
                    }
                ],
            )
        ],
        "turn_id": f"turn-{call_id}",
        "conversation_id": f"conversation-{call_id}",
        "tool_decisions": {},
    }


def _cancellable(tool_instance):
    tool_instance.metadata = dict(tool_instance.metadata or {})
    tool_instance.metadata["zara_supports_cancellation"] = True
    return tool_instance


def _tool_node_config():
    """Mirror LangGraph's runtime injection for direct ToolNode tests."""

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


async def _await_entry_or_surface_invocation(entry_wait, invocation):
    """Keep the original entry deadline while surfacing an early invocation failure."""

    entry_task = asyncio.create_task(entry_wait)
    try:
        done, _ = await asyncio.wait(
            {entry_task, invocation},
            return_when=asyncio.FIRST_COMPLETED,
        )
        if invocation in done:
            result = await invocation
            raise AssertionError(
                f"tool invocation completed before body entry: {result!r}"
            )

        entered = await entry_task
        if entered is False:
            raise AssertionError("tool body did not enter before timeout")
    finally:
        if not entry_task.done():
            entry_task.cancel()
            try:
                await entry_task
            except asyncio.CancelledError:
                pass


def _wrapper_log_texts(caplog):
    return [
        record.getMessage()
        for record in caplog.records
        if record.name == TOOL_CANCELLATION_LOGGER
    ]


def _published_cancelled(published, tool_run_id):
    return [
        event
        for event in published
        if getattr(event, "tool_run_id", None) == tool_run_id
        and isinstance(event, events.ToolCancelled)
    ]


def _assert_no_stopped_claim(reason: str) -> None:
    assert reason
    lowered = reason.lower()
    for claim in _STOPPED_CLAIMS:
        assert claim not in lowered


@pytest.mark.asyncio
async def test_blind_sync_tool_completion_after_cancel_is_observed(caplog):
    caplog.set_level(logging.WARNING)
    entered = threading.Event()
    side_effects = []
    secret_arg = "operator-secret-token-484"

    @_cancellable
    @tool("sync_blind")
    def sync_blind(token: str) -> str:
        """Sleep past cancellation without ever polling the signal."""
        entered.set()
        time.sleep(1.2)
        side_effects.append("ran-to-completion")
        return "blind side effect result"

    registry = ToolRegistry()
    registry.register_tool(sync_blind)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    invocation = asyncio.create_task(
        node(
            _state("sync_blind", "blind-1", {"token": secret_arg}),
            _tool_node_config(),
        )
    )

    await _await_entry_or_surface_invocation(
        asyncio.to_thread(entered.wait, 1.0),
        invocation,
    )
    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation

    assert side_effects == ["ran-to-completion"]
    texts = _wrapper_log_texts(caplog)
    observation = [
        text
        for text in texts
        if "detached completion observed after cancellation" in text
    ]
    assert len(observation) == 1
    assert "tool=sync_blind" in observation[0]
    assert "waited_ms=" in observation[0]
    waited_ms = int(observation[0].split("waited_ms=")[1].split()[0])
    assert 900 <= waited_ms < 5000
    sanitized = "\n".join(texts)
    assert secret_arg not in sanitized
    assert "blind side effect result" not in sanitized
    cancelled = _published_cancelled(published, "blind-1")
    assert len(cancelled) == 1
    assert cancelled[0].tool_name == "sync_blind"
    _assert_no_stopped_claim(cancelled[0].reason)


@pytest.mark.asyncio
async def test_watchdog_bounds_blind_join_and_records_abandonment(monkeypatch, caplog):
    caplog.set_level(logging.WARNING)
    monkeypatch.setattr(
        tool_cancellation, "_POST_CANCEL_JOIN_TIMEOUT_S", 0.15, raising=False
    )
    entered = threading.Event()
    finished = threading.Event()
    side_effects = []

    @_cancellable
    @tool("sync_abandoned")
    def sync_abandoned() -> str:
        """Sleep far beyond the watchdog bound without polling the signal."""
        entered.set()
        time.sleep(2.0)
        side_effects.append("late-side-effect")
        finished.set()
        return "late result"

    registry = ToolRegistry()
    registry.register_tool(sync_abandoned)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    invocation = asyncio.create_task(
        node(_state("sync_abandoned", "abandoned-1"), _tool_node_config())
    )

    await _await_entry_or_surface_invocation(
        asyncio.to_thread(entered.wait, 1.0),
        invocation,
    )
    started = time.monotonic()
    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation
    assert time.monotonic() - started < 1.0
    assert side_effects == []
    texts = _wrapper_log_texts(caplog)
    abandoned = [text for text in texts if "abandoned after watchdog" in text]
    assert len(abandoned) == 1
    assert "tool=sync_abandoned" in abandoned[0]
    assert "timeout_ms=150" in abandoned[0]
    cancelled = _published_cancelled(published, "abandoned-1")
    assert len(cancelled) == 1
    _assert_no_stopped_claim(cancelled[0].reason)
    assert await asyncio.to_thread(finished.wait, 4.0)


@pytest.mark.asyncio
async def test_uncancelled_invocation_is_unchanged_and_silent(caplog):
    caplog.set_level(logging.WARNING)

    @_cancellable
    @tool("sync_normal")
    def sync_normal(value: str) -> str:
        """Return without any cancellation."""
        return f"ok:{value}"

    registry = ToolRegistry()
    registry.register_tool(sync_normal)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    output = await node(
        _state("sync_normal", "normal-1", {"value": "model-input"}),
        _tool_node_config(),
    )

    assert len(output["messages"]) == 1
    assert output["messages"][0].content == "ok:model-input"
    assert _wrapper_log_texts(caplog) == []
    assert _published_cancelled(published, "normal-1") == []
    completed = [
        event
        for event in published
        if getattr(event, "tool_run_id", None) == "normal-1"
        and isinstance(event, events.ToolCompleted)
    ]
    assert len(completed) == 1
    assert completed[0].tool_name == "sync_normal"


@pytest.mark.asyncio
async def test_cooperative_cancellation_wording_and_no_false_alarm(caplog):
    caplog.set_level(logging.WARNING)
    entered = threading.Event()
    released = threading.Event()

    @_cancellable
    @tool("sync_cooperative")
    def sync_cooperative() -> str:
        """Honor the cancellation signal and exit without side effects."""
        cancellation = current_tool_cancellation()
        entered.set()
        if cancellation.wait(timeout=2.0):
            released.set()
            return "cancelled"
        return "completed"

    registry = ToolRegistry()
    registry.register_tool(sync_cooperative)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    invocation = asyncio.create_task(
        node(_state("sync_cooperative", "cooperative-1"), _tool_node_config())
    )

    await _await_entry_or_surface_invocation(
        asyncio.to_thread(entered.wait, 1.0),
        invocation,
    )
    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation
    assert await asyncio.to_thread(released.wait, 1.0)

    cancelled = _published_cancelled(published, "cooperative-1")
    assert len(cancelled) == 1
    _assert_no_stopped_claim(cancelled[0].reason)
    texts = _wrapper_log_texts(caplog)
    assert not [
        text
        for text in texts
        if "detached completion observed after cancellation" in text
    ]
    assert not [text for text in texts if "abandoned after watchdog" in text]


@pytest.mark.asyncio
async def test_async_tool_completing_after_cancel_is_observed(caplog):
    caplog.set_level(logging.WARNING)
    entered = asyncio.Event()
    side_effects = []

    @_cancellable
    @tool("async_landed")
    async def async_landed() -> str:
        """Complete after cancellation was delivered."""
        entered.set()
        try:
            await asyncio.Event().wait()
        except asyncio.CancelledError:
            await asyncio.sleep(0.3)
            side_effects.append("landed-after-cancel")
            return "async side effect result"

    registry = ToolRegistry()
    registry.register_tool(async_landed)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    invocation = asyncio.create_task(
        node(_state("async_landed", "landed-1"), _tool_node_config())
    )

    await _await_entry_or_surface_invocation(
        asyncio.wait_for(entered.wait(), timeout=1.0),
        invocation,
    )
    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation

    assert side_effects == ["landed-after-cancel"]
    texts = _wrapper_log_texts(caplog)
    observation = [
        text
        for text in texts
        if "detached completion observed after cancellation" in text
    ]
    assert len(observation) == 1
    assert "tool=async_landed" in observation[0]
    assert "waited_ms=" in observation[0]
    assert "async side effect result" not in "\n".join(texts)
    cancelled = _published_cancelled(published, "landed-1")
    assert len(cancelled) == 1
    _assert_no_stopped_claim(cancelled[0].reason)


@pytest.mark.asyncio
async def test_async_tool_running_past_watchdog_is_recorded_abandoned(
    monkeypatch,
    caplog,
):
    caplog.set_level(logging.WARNING)
    monkeypatch.setattr(
        tool_cancellation, "_POST_CANCEL_JOIN_TIMEOUT_S", 0.15, raising=False
    )
    entered = asyncio.Event()
    side_effects = []

    @_cancellable
    @tool("async_lingering")
    async def async_lingering() -> str:
        """Outlive the watchdog after cancellation was delivered."""
        entered.set()
        try:
            await asyncio.Event().wait()
        except asyncio.CancelledError:
            await asyncio.sleep(0.5)
            side_effects.append("landed-late")
            return "lingering result"

    registry = ToolRegistry()
    registry.register_tool(async_lingering)
    published = []
    node = create_tools_node(registry, publisher=published.append)
    invocation = asyncio.create_task(
        node(_state("async_lingering", "lingering-1"), _tool_node_config())
    )

    await _await_entry_or_surface_invocation(
        asyncio.wait_for(entered.wait(), timeout=1.0),
        invocation,
    )
    started = time.monotonic()
    invocation.cancel()
    with pytest.raises(asyncio.CancelledError):
        await invocation
    assert time.monotonic() - started < 1.0
    texts = _wrapper_log_texts(caplog)
    abandoned = [text for text in texts if "abandoned after watchdog" in text]
    assert len(abandoned) == 1
    assert "tool=async_lingering" in abandoned[0]
    assert "timeout_ms=150" in abandoned[0]
    cancelled = _published_cancelled(published, "lingering-1")
    assert len(cancelled) == 1
    _assert_no_stopped_claim(cancelled[0].reason)
    await asyncio.sleep(0.5)
    assert side_effects == ["landed-late"]
