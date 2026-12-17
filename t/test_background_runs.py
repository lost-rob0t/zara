"""Backgroundable tool runs (#654): detach, complete, insert, cancel.

A running tool call can be backgrounded and keeps running without blocking
the turn. When it finishes, its result is inserted into the conversation for
the agent (bounded like normal tool results), including when the original
turn already ended. Status stays visible through the existing tool event
lifecycle; cancellation works while backgrounded; stale-turn results are
recorded and surfaced, never dropped. The same seam carries subagents (#647).
"""

from __future__ import annotations

import asyncio
import threading

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage
from langchain_core.tools import tool as lc_tool

from zara.agent.background_runs import (
    BACKGROUND_NOTICE_PREFIX,
    BackgroundRunLimitError,
    BackgroundRunManager,
)
from zara.agent.context import ContextConfig, ContextManager
from zara.agent.graph import MODEL_HISTORY_TOOL_RESULT_CHARS, create_tools_node
from zara.runtime import events


class RecordingPublisher:
    def __init__(self):
        self.events = []

    def __call__(self, event) -> None:
        self.events.append(event)

    def of(self, event_type):
        return [event for event in self.events if isinstance(event, event_type)]


class FakeContextOwner:
    """Stand-in for the turn's ContextManager seam."""

    def __init__(self, active_turn_id=None):
        self._active_turn_id = active_turn_id
        self.notices = []

    def active_turn_id(self):
        return self._active_turn_id() if callable(self._active_turn_id) else self._active_turn_id

    def enqueue_background_notice(self, text):
        self.notices.append(text)


def run_manager(**kwargs):
    defaults = dict(publisher=RecordingPublisher())
    defaults.update(kwargs)
    manager = BackgroundRunManager(**defaults)
    return manager, defaults["publisher"]


async def wait_for(condition, timeout=2.0):
    loop = asyncio.get_running_loop()
    deadline = loop.time() + timeout
    while loop.time() < deadline:
        if condition():
            return True
        await asyncio.sleep(0.01)
    return False


def make_work(result_text, wait_on: threading.Event | None = None):
    async def work():
        if wait_on is not None:
            await asyncio.to_thread(wait_on.wait, 5.0)
        return result_text

    return work


def notice_text(outcome) -> str:
    return (
        f"{BACKGROUND_NOTICE_PREFIX} run {outcome.run_id}] {outcome.tool_name} "
        f"finished status={outcome.status}"
        + (" (turn already ended)" if outcome.stale_turn else "")
        + f": {outcome.result_text or outcome.reason}"
    )


# ---------------------------------------------------------------------------
# Manager lifecycle: complete → insert


@pytest.mark.asyncio
async def test_background_run_completes_and_delivers_result_in_turn():
    manager, publisher = run_manager()
    owner = FakeContextOwner(active_turn_id="turn-1")

    manager.start(
        tool_name="slow_search",
        tool_run_id="run-1",
        turn_id="turn-1",
        conversation_id="conv-1",
        work=make_work("found 3 results"),
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
        active_turn_id=owner.active_turn_id,
    )

    assert await wait_for(lambda: len(owner.notices) == 1)
    outcome = manager.snapshot()[-1]
    assert outcome.status == "completed"
    assert outcome.result_text == "found 3 results"
    assert outcome.stale_turn is False

    completed = publisher.of(events.ToolCompleted)
    assert len(completed) == 1
    assert completed[0].tool_run_id == outcome.tool_run_id
    assert completed[0].tool_name == "slow_search"
    assert completed[0].success is True
    assert completed[0].turn_id == "turn-1"
    assert "found 3 results" in owner.notices[0]


@pytest.mark.asyncio
async def test_background_run_delivers_result_after_turn_already_ended():
    manager, publisher = run_manager()
    owner = FakeContextOwner(active_turn_id=None)

    manager.start(
        tool_name="slow_search",
        tool_run_id="run-2",
        turn_id="turn-1",
        conversation_id="conv-1",
        work=make_work("late result"),
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
        active_turn_id=owner.active_turn_id,
    )

    assert await wait_for(lambda: len(owner.notices) == 1)
    outcome = manager.snapshot()[-1]
    assert outcome.status == "completed"
    assert outcome.stale_turn is True
    completed = publisher.of(events.ToolCompleted)
    assert len(completed) == 1, "post-turn results are surfaced, not dropped"
    assert "turn already ended" in owner.notices[0]


@pytest.mark.asyncio
async def test_background_result_is_bounded_like_tool_results():
    manager, _ = run_manager()
    owner = FakeContextOwner()

    manager.start(
        tool_name="dump",
        tool_run_id="run-3",
        turn_id="turn-1",
        conversation_id=None,
        work=make_work("x" * (MODEL_HISTORY_TOOL_RESULT_CHARS * 3)),
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
    )

    assert await wait_for(lambda: manager.snapshot()[-1].status == "completed")
    outcome = manager.snapshot()[-1]
    assert len(outcome.result_text) == MODEL_HISTORY_TOOL_RESULT_CHARS
    assert outcome.result_text.endswith("...")


@pytest.mark.asyncio
async def test_failed_background_run_publishes_tool_failed_and_delivers_reason():
    manager, publisher = run_manager()
    owner = FakeContextOwner()

    async def broken():
        raise ValueError("probe exploded")

    manager.start(
        tool_name="broken_tool",
        tool_run_id="run-4",
        turn_id="turn-1",
        conversation_id=None,
        work=broken,
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
    )

    assert await wait_for(lambda: manager.snapshot()[-1].status == "failed")
    failed = publisher.of(events.ToolFailed)
    assert len(failed) == 1
    assert "probe exploded" in failed[0].reason
    outcome = manager.snapshot()[-1]
    assert "probe exploded" in outcome.reason
    assert "probe exploded" in owner.notices[0]


@pytest.mark.asyncio
async def test_background_run_limit_is_a_structured_denial():
    manager, _ = run_manager(max_active=1)
    release = threading.Event()
    manager.start(
        tool_name="holder",
        tool_run_id="run-h",
        turn_id="turn-1",
        conversation_id=None,
        work=make_work("unused", wait_on=release),
    )
    with pytest.raises(BackgroundRunLimitError):
        manager.start(
            tool_name="second",
            tool_run_id="run-2",
            turn_id="turn-1",
            conversation_id=None,
            work=make_work("unused"),
        )
    release.set()
    await manager.shutdown(timeout=1.0)


# ---------------------------------------------------------------------------
# Cancellation


@pytest.mark.asyncio
async def test_cancel_while_backgrounded_publishes_tool_cancelled_and_stops_work():
    manager, publisher = run_manager()
    owner = FakeContextOwner()
    release = threading.Event()
    started = asyncio.Event()

    async def blocking_work():
        started.set()
        await asyncio.to_thread(release.wait, 5.0)
        return "never"

    manager.start(
        tool_name="long_bash",
        tool_run_id="run-5",
        turn_id="turn-1",
        conversation_id=None,
        work=blocking_work,
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
    )
    await asyncio.wait_for(started.wait(), timeout=2)

    assert manager.cancel("run-5", reason="user cancelled") is True
    assert await wait_for(lambda: manager.snapshot()[-1].status == "cancelled")
    cancelled = publisher.of(events.ToolCancelled)
    assert len(cancelled) == 1
    assert cancelled[0].tool_run_id == "run-5"
    assert cancelled[0].reason == "user cancelled"
    assert "user cancelled" in owner.notices[0]
    assert manager.cancel("run-5") is False, (
        "double cancel is a no-op"
    )
    release.set()


@pytest.mark.asyncio
async def test_cancel_unknown_run_returns_false():
    manager, _ = run_manager()
    assert manager.cancel("missing") is False


# ---------------------------------------------------------------------------
# Shutdown with in-flight background work


@pytest.mark.asyncio
async def test_shutdown_cancels_inflight_runs_with_surfaced_reason():
    manager, publisher = run_manager()
    owner = FakeContextOwner()
    release = threading.Event()

    manager.start(
        tool_name="long_bash",
        tool_run_id="run-6",
        turn_id="turn-1",
        conversation_id=None,
        work=make_work("unused", wait_on=release),
        on_complete=lambda outcome: owner.enqueue_background_notice(notice_text(outcome)),
    )

    cancelled_count = await manager.shutdown(reason="runtime restart", timeout=2.0)
    assert cancelled_count == 1
    cancelled = publisher.of(events.ToolCancelled)
    assert len(cancelled) == 1
    assert cancelled[0].reason == "runtime restart"
    assert all(run.status != "running" for run in manager.snapshot())
    assert owner.notices, "shutdown cancellations are surfaced to the conversation seam"
    release.set()


# ---------------------------------------------------------------------------
# Tools-node integration


class SlowToolRegistry:
    def __init__(self):
        self.release = threading.Event()
        self.seen_args = []

        registry = self

        @lc_tool
        def slow_tool(query: str = "") -> str:
            """A tool that takes a while."""
            registry.seen_args.append(query)
            registry.release.wait(5.0)
            return "slow finished"

        self.tool = slow_tool

    def to_langchain_tools(self):
        return [self.tool]

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return self.tool if name == "slow_tool" else None


class BgOptionLLM:
    """First leg requests the slow tool with the background option; the
    second leg sees the placeholder and ends the turn without tools."""

    def __init__(self):
        self.calls = 0

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        from langchain_core.messages import ToolMessage as _ToolMessage

        self.calls += 1
        if any(isinstance(message, _ToolMessage) for message in messages):
            return AIMessage(content="It is running in the background now.")
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "id": "call-bg-1",
                    "name": "slow_tool",
                    "args": {"query": "needle", "zara_background": True},
                }
            ],
        )


class PlainLLM(BgOptionLLM):
    async def ainvoke(self, messages):
        from langchain_core.messages import ToolMessage as _ToolMessage

        self.calls += 1
        if any(isinstance(message, _ToolMessage) for message in messages):
            return AIMessage(content="Here is what I found.")
        return AIMessage(
            content="",
            tool_calls=[
                {"id": "call-inline-1", "name": "slow_tool", "args": {"query": "q"}}
            ],
        )


def background_state(max_steps=4):
    return {
        "messages": [
            SystemMessage(content="base", id="context:base"),
            HumanMessage(content="run the slow tool"),
        ],
        "step_count": 0,
        "max_steps": max_steps,
        "turn_id": "turn-bg",
        "conversation_id": "conv-bg",
    }


def tool_node_config():
    """Minimal pregel runtime config so direct tools-node calls execute tools."""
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


@pytest.mark.asyncio
async def test_tools_node_backgrounds_reserved_option_call_and_inserts_result():
    from zara.agent.graph import run_conversation_loop

    manager, publisher = run_manager()
    owner = FakeContextOwner(active_turn_id="turn-bg")
    registry = SlowToolRegistry()
    releaser = threading.Timer(0.2, registry.release.set)
    releaser.daemon = True

    state = background_state()
    state["_zara_context_owner"] = owner

    releaser.start()
    try:
        result = await asyncio.wait_for(
            run_conversation_loop(
                BgOptionLLM(),
                registry,
                state,
                background_runs=manager,
                stream_publisher=None,
            ),
            timeout=3.0,
        )
    finally:
        releaser.cancel()
        registry.release.set()

    assert result["response"] == "It is running in the background now."
    placeholders = [
        message
        for message in result["messages"]
        if getattr(message, "tool_call_id", None) == "call-bg-1"
    ]
    assert placeholders and "[backgrounded]" in placeholders[0].content
    assert manager.snapshot(), "the call detached onto the background seam"

    assert await wait_for(
        lambda: manager.snapshot()[-1].status == "completed", timeout=3.0
    )
    outcome = manager.snapshot()[-1]
    assert outcome.tool_name == "slow_tool"
    assert outcome.stale_turn is False
    assert owner.notices and "slow finished" in owner.notices[0]

    terminal = publisher.of(events.ToolCompleted)
    assert terminal and terminal[-1].tool_run_id == "call-bg-1"
    assert registry.seen_args == ["needle"], "the reserved option never reaches the tool"


@pytest.mark.asyncio
async def test_tools_node_normal_call_without_option_is_unchanged():
    from zara.agent.graph import run_conversation_loop

    manager, publisher = run_manager()
    owner = FakeContextOwner()
    registry = SlowToolRegistry()
    registry.release.set()

    state = background_state()
    state["_zara_context_owner"] = owner

    result = await asyncio.wait_for(
        run_conversation_loop(
            PlainLLM(),
            registry,
            state,
            background_runs=manager,
            stream_publisher=None,
        ),
        timeout=3.0,
    )

    assert result["response"] == "Here is what I found."
    inline = [
        message
        for message in result["messages"]
        if getattr(message, "tool_call_id", None) == "call-inline-1"
    ]
    assert inline and inline[0].content == "slow finished"
    assert manager.snapshot() == (), "the normal path never detaches"
    assert owner.notices == []

@pytest.mark.asyncio
async def test_tools_node_approval_required_calls_never_background():
    manager, _ = run_manager()
    owner = FakeContextOwner()

    class ApprovalToolRegistry(SlowToolRegistry):
        def requires_approval(self, name, conversation_id=None, args=None):
            return True

    registry = ApprovalToolRegistry()
    node = create_tools_node(
        registry,
        RecordingPublisher(),
        None,
        background_runs=manager,
        notices=owner.enqueue_background_notice,
    )
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    {
                        "id": "call-appr",
                        "name": "slow_tool",
                        "args": {"query": "q", "zara_background": True},
                    }
                ],
            )
        ],
        "turn_id": "turn-appr",
        "conversation_id": None,
    }

    result = await asyncio.wait_for(
        node(state, {"configurable": {"thread_id": "t:appr"}}), timeout=2.0
    )
    assert result["messages"][0].status == "error"
    assert "not approved" in result["messages"][0].content
    assert manager.snapshot() == ()


@pytest.mark.asyncio
async def test_tools_node_approved_call_with_background_option_stays_inline_with_stripped_args():
    """An approved approval-required call re-checks cleaned args and stays inline.

    The decision gate passing must not bypass the cleaned-args re-check: the
    call executes inline with the reserved option stripped, and nothing ever
    detaches onto the background seam.
    """
    manager, _ = run_manager()
    owner = FakeContextOwner()

    class ApprovalToolRegistry(SlowToolRegistry):
        def requires_approval(self, name, conversation_id=None, args=None):
            return True

    registry = ApprovalToolRegistry()
    registry.release.set()
    node = create_tools_node(
        registry,
        RecordingPublisher(),
        None,
        background_runs=manager,
        notices=owner.enqueue_background_notice,
    )
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    {
                        "id": "call-appr-bg",
                        "name": "slow_tool",
                        "args": {"query": "q", "zara_background": True},
                    }
                ],
            )
        ],
        "tool_decisions": {"call-appr-bg": {"decision": "approve"}},
        "turn_id": "turn-appr-bg",
        "conversation_id": None,
    }

    result = await asyncio.wait_for(
        node(state, tool_node_config()), timeout=2.0
    )
    assert registry.seen_args == ["q"], (
        "the approved inline call runs with the reserved option stripped"
    )
    assert result["messages"][0].content == "slow finished"
    assert manager.snapshot() == (), "approval-required calls never detach"


@pytest.mark.asyncio
async def test_tools_node_seam_fallback_runs_with_stripped_args():
    """When the background seam declines the run, the inline fallback must use
    the cleaned call: the tool never sees the reserved option."""
    manager, _ = run_manager(max_active=1)
    owner = FakeContextOwner()
    registry = SlowToolRegistry()
    registry.release.set()
    holder = threading.Event()

    manager.start(
        tool_name="holder",
        tool_run_id="run-holder",
        turn_id="turn-fb",
        conversation_id="conv-fb",
        work=make_work("unused", wait_on=holder),
    )

    node = create_tools_node(
        registry,
        RecordingPublisher(),
        None,
        background_runs=manager,
        notices=owner.enqueue_background_notice,
    )
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    {
                        "id": "call-fallback",
                        "name": "slow_tool",
                        "args": {"query": "q", "zara_background": True},
                    }
                ],
            )
        ],
        "turn_id": "turn-fb",
        "conversation_id": "conv-fb",
    }

    try:
        result = await asyncio.wait_for(
            node(state, tool_node_config()), timeout=2.0
        )
        assert registry.seen_args == ["q"], (
            "the fallback path executes with the reserved option stripped"
        )
        assert result["messages"][0].content == "slow finished"
        assert len(manager.snapshot()) == 1, (
            "the saturated seam never gained a second run; the call stayed inline"
        )
    finally:
        holder.set()
        await manager.shutdown(timeout=1.0)


def test_approval_preview_excludes_the_reserved_background_option(monkeypatch):
    """The approval preview shows the cleaned args, never the tool-level
    backgrounding request."""
    from zara.agent.graph import create_approval_node

    interrupted = []

    def fake_interrupt(payload):
        interrupted.append(payload)
        return {"decision": "approve"}

    monkeypatch.setattr("zara.agent.graph.interrupt", fake_interrupt)

    class ApprovalToolRegistry(SlowToolRegistry):
        def requires_approval(self, name, conversation_id=None, args=None):
            return True

    node = create_approval_node(ApprovalToolRegistry())
    state = {
        "messages": [
            AIMessage(
                content="",
                tool_calls=[
                    {
                        "id": "call-preview",
                        "name": "slow_tool",
                        "args": {"query": "visible-q", "zara_background": True},
                    }
                ],
            )
        ],
        "conversation_id": "conv-preview",
    }

    decisions = node(state)["tool_decisions"]
    assert decisions == {"call-preview": {"decision": "approve"}}
    assert len(interrupted) == 1
    assert "zara_background" not in interrupted[0]["inputs"], (
        "the reserved option never reaches the approval preview"
    )
    assert "visible-q" in interrupted[0]["inputs"]


# ---------------------------------------------------------------------------
# Conversation notice seam (ContextManager)


def build_context_manager():
    return ContextManager(
        system_prompt="base",
        config=ContextConfig(max_tokens=8000, summary_max_tokens=100, skill_max_tokens=100),
    )


def test_context_owner_accepts_bounded_background_notices():
    owner = build_context_manager()
    assert owner.enqueue_background_notice("[background run r1] done") is True
    assert owner.pending_background_notices() == ("[background run r1] done",)


def test_context_owner_clamps_oversized_notices():
    owner = build_context_manager()
    owner.enqueue_background_notice("y" * (MODEL_HISTORY_TOOL_RESULT_CHARS * 4))
    stored = owner.pending_background_notices()[0]
    assert len(stored) <= MODEL_HISTORY_TOOL_RESULT_CHARS


def test_context_owner_notice_queue_is_bounded_with_drop_oldest():
    owner = build_context_manager()
    for index in range(24):
        owner.enqueue_background_notice(f"notice {index}")
    pending = owner.pending_background_notices()
    assert len(pending) == 8
    assert pending[-1] == "notice 23", "newest results survive"


@pytest.mark.asyncio
async def test_next_turn_context_build_drains_delivered_notices_once():
    owner = build_context_manager()
    owner.enqueue_background_notice("[background run r1] first finished")
    owner.enqueue_background_notice("[background run r2] second finished")

    lease = owner.begin_turn("turn-notice")
    build = await owner.build_messages(lease, "what happened?", transients=())
    rendered = "\n".join(message.content for message in build.messages)
    assert "first finished" in rendered
    assert "second finished" in rendered
    assert any(
        getattr(message, "id", "").startswith("context:transient:background")
        for message in build.messages
    )
    assert owner.pending_background_notices() == ()

    lease2 = owner.begin_turn("turn-notice-2")
    build2 = await owner.build_messages(lease2, "again", transients=())
    rendered2 = "\n".join(message.content for message in build2.messages)
    assert "first finished" not in rendered2


@pytest.mark.asyncio
async def test_failed_build_keeps_notices_queued():
    owner = build_context_manager()
    owner.enqueue_background_notice("[background run r1] precious result")

    lease = owner.begin_turn("turn-fail")
    with pytest.raises(Exception):
        # An oversized user input with no removable history makes the build
        # exceed the tiny budget and fail; notices must survive for retry.
        await owner.build_messages(lease, "z" * 400_000, transients=())
    assert owner.pending_background_notices() == ("[background run r1] precious result",)
