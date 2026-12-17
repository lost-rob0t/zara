"""Bounded subagents (#647) riding the background-run seam (#654).

A subagent is a child conversation with a scoped task that runs with its own
context window through the same submit seam long-horizon tasks use, and
returns a bounded synthesized result + provenance to the parent conversation.
Parallel subagents are bounded and isolated; tool policy is inherited but
restricted (deny-by-default escalation); failure/cancellation propagates as a
structured result, never a silent hang.
"""

from __future__ import annotations

import asyncio
from pathlib import Path

import pytest

from zara.agent.background_runs import BackgroundRunManager
from zara.agent.subagents import (
    SUBAGENT_TOOL_NAMES,
    RestrictedToolRegistry,
    SubagentLimitError,
    SubagentManager,
    SubagentResult,
    SubagentToolPolicy,
)
from zara.runtime import events


class RecordingPublisher:
    def __init__(self):
        self.events = []

    def __call__(self, event) -> None:
        self.events.append(event)

    def of(self, event_type):
        return [event for event in self.events if isinstance(event, event_type)]


class FakeSubmit:
    """TaskRunner-shaped submit seam double."""

    def __init__(self, response="Found 3 matches in the corpus.", delay=0.0):
        self.response = response
        self.delay = delay
        self.calls = []
        self.cancelled = asyncio.Event()

    async def __call__(self, text, *, turn_id, conversation_id, system_context,
                       latency_trace=None, tool_allowlist=None):
        self.calls.append(
            {
                "text": text,
                "turn_id": turn_id,
                "conversation_id": conversation_id,
                "system_context": system_context,
                "tool_allowlist": tool_allowlist,
            }
        )
        if self.delay:
            await asyncio.sleep(self.delay)
        if self.cancelled.is_set():
            raise asyncio.CancelledError
        return type("TurnResult", (), {"response": self.response})()


def build_manager(submit=None, notices=None, **kwargs):
    submit = submit or FakeSubmit()
    publisher = RecordingPublisher()
    background_runs = BackgroundRunManager(publisher=publisher)
    manager = SubagentManager(
        submit_turn=submit,
        allocate_turn_id=FakeTurnIds(),
        cancel_turn=fake_cancel_turn,
        publisher=publisher,
        background_runs=background_runs,
        notices=notices,
        **kwargs,
    )
    return manager, submit, publisher, background_runs


class FakeTurnIds:
    def __init__(self):
        self.counter = 0

    async def __call__(self):
        self.counter += 1
        return f"turn-sub-{self.counter}"


async def fake_cancel_turn(_turn_id):
    return None


# ---------------------------------------------------------------------------
# Lifecycle: spawn → run → result


@pytest.mark.asyncio
async def test_spawn_run_result_lifecycle_delivers_bounded_synthesis_and_provenance():
    manager, submit, _, _ = build_manager(submit=FakeSubmit(response="Found 3 matches."))

    result = await asyncio.wait_for(
        manager.spawn("Search the corpus for X.", parent_turn_id="turn-parent"),
        timeout=2,
    )

    assert isinstance(result, SubagentResult)
    assert result.status == "completed"
    assert "Found 3 matches." in result.result
    assert result.parent_turn_id == "turn-parent"
    assert result.run_id
    assert result.duration_ms >= 0
    assert submit.calls, "the child ran through the submit seam"


@pytest.mark.asyncio
async def test_child_turns_are_isolated_from_parent_conversation():
    manager, submit, _, _ = build_manager()

    first = await manager.spawn("Task one.", parent_turn_id="turn-p")
    second = await manager.spawn("Task two.", parent_turn_id="turn-p")

    assert first.run_id != second.run_id
    assert [call["conversation_id"] for call in submit.calls] == [None, None], (
        "children never attach to the parent conversation history"
    )
    contexts = [call["system_context"] for call in submit.calls]
    assert contexts[0] != contexts[1], "each child gets its own scoped context"
    assert "Task one." in contexts[0] and "Task one." not in contexts[1]
    assert "Task two." in contexts[1]
    assert all(
        "parent conversation history" in context for context in contexts
    ), "each child is told it has no parent history"


@pytest.mark.asyncio
async def test_spawn_passes_tool_allowlist_through_the_seam():
    manager, submit, _, _ = build_manager()

    await manager.spawn(
        "Use web_search only.",
        parent_turn_id="turn-p",
        allowlist=("web_search", "calculator"),
    )

    assert submit.calls[-1]["tool_allowlist"] == ("web_search", "calculator")


@pytest.mark.asyncio
async def test_child_context_declares_the_restricted_allowlist():
    manager, submit, _, _ = build_manager()

    await manager.spawn(
        "Use web_search only.",
        parent_turn_id="turn-p",
        allowlist=("web_search",),
    )

    context = submit.calls[-1]["system_context"]
    assert "web_search" in context
    assert "spawn_subagent" not in context.replace("denied tools: spawn_subagent", "")


# ---------------------------------------------------------------------------
# Parallel bound


@pytest.mark.asyncio
async def test_parallel_subagents_are_bounded():
    release = asyncio.Event()

    class GateSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            await release.wait()
            return await super().__call__(*args, **kwargs)

    manager, _, _, _ = build_manager(submit=GateSubmit(), max_concurrent=1)

    first = asyncio.create_task(
        manager.spawn("First.", parent_turn_id="turn-p")
    )
    await asyncio.sleep(0.02)
    assert manager.active_count() == 1

    with pytest.raises(SubagentLimitError):
        await asyncio.wait_for(
            manager.spawn("Second.", parent_turn_id="turn-p"), timeout=1
        )

    release.set()
    result = await asyncio.wait_for(first, timeout=2)
    assert result.status == "completed"
    await manager.stop()


# ---------------------------------------------------------------------------
# Policy: inherited but restricted, deny-by-default escalation


def test_policy_denies_escalation_and_approval_tools_by_default():
    parent_tools = ["web_search", "shell", "spawn_subagent", "approval_policy_set"]
    policy = SubagentToolPolicy.from_parent(
        parent_tools,
        approval_required=lambda name: name in {"shell", "approval_policy_set"},
    )

    assert policy.permitted("web_search") is True
    assert policy.permitted("shell") is False, "approval-requiring tools never ride a subagent"
    assert policy.permitted("spawn_subagent") is False, "no recursive subagents"
    assert policy.permitted("unknown_tool") is False, "deny by default"


def test_policy_drops_subagent_tool_names_even_when_parent_lists_them():
    policy = SubagentToolPolicy.from_parent(
        list(SUBAGENT_TOOL_NAMES), approval_required=lambda _name: False
    )
    for name in SUBAGENT_TOOL_NAMES:
        assert policy.permitted(name) is False


class ParentRegistry:
    def __init__(self):
        from langchain_core.tools import tool as lc_tool

        @lc_tool
        def web_search(query: str = "") -> str:
            """Search."""
            return "results"

        @lc_tool
        def shell(command: str = "") -> str:
            """Shell."""
            return "output"

        self.web_search = web_search
        self.shell = shell
        self.tools = {"web_search": web_search, "shell": shell}

    def to_langchain_tools(self):
        return [self.web_search, self.shell]

    def get_tool(self, name):
        return self.tools.get(name)

    def requires_approval(self, name, conversation_id=None, args=None):
        return name == "shell"

    async def prepare_async(self):
        return None

    def dynamic_system_context(self):
        return None


def test_restricted_registry_exposes_only_permitted_tools():
    parent = ParentRegistry()
    policy = SubagentToolPolicy.from_parent(
        ["web_search", "shell"], approval_required=parent.requires_approval
    )
    restricted = RestrictedToolRegistry(parent, policy)

    exposed = [tool.name for tool in restricted.to_langchain_tools()]
    assert exposed == ["web_search"]
    assert restricted.get_tool("shell") is None
    assert restricted.get_tool("web_search") is parent.web_search
    assert restricted.requires_approval("web_search") is False


def test_restricted_registry_denies_non_allowlisted_invocations_loudly():
    parent = ParentRegistry()
    policy = SubagentToolPolicy.from_parent(
        ["web_search"], approval_required=parent.requires_approval
    )
    restricted = RestrictedToolRegistry(parent, policy)
    assert restricted.get_tool("shell") is None
    shell_tool = parent.get_tool("shell")
    assert shell_tool is not None


# ---------------------------------------------------------------------------
# Failure and cancellation propagation


@pytest.mark.asyncio
async def test_subagent_failure_propagates_as_structured_result():
    class BrokenSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            await super().__call__(*args, **kwargs)
            raise RuntimeError("provider down")

    manager, _, _, _ = build_manager(submit=BrokenSubmit())

    result = await asyncio.wait_for(
        manager.spawn("Doomed task.", parent_turn_id="turn-p"), timeout=2
    )

    assert result.status == "failed"
    assert "provider down" in result.reason
    assert result.result == ""
    assert manager.active_count() == 0


@pytest.mark.asyncio
async def test_subagent_cancellation_propagates_structured_and_never_hangs():
    started = asyncio.Event()
    delivered: list[SubagentResult] = []

    class SlowSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            started.set()
            await asyncio.sleep(10)
            return await super().__call__(*args, **kwargs)

    manager, _, _, _ = build_manager(
        submit=SlowSubmit(), notices=delivered.append
    )

    task = asyncio.create_task(manager.spawn("Long task.", parent_turn_id="turn-p"))
    await asyncio.wait_for(started.wait(), timeout=1)
    task.cancel()

    with pytest.raises(asyncio.CancelledError):
        await asyncio.wait_for(asyncio.shield(task), timeout=2)

    assert delivered and delivered[0].status == "cancelled"
    assert manager.active_count() == 0
    await manager.stop()


@pytest.mark.asyncio
async def test_subagent_result_is_bounded_not_a_transcript_dump():
    huge = "transcript " * 20_000
    manager, _, _, _ = build_manager(
        submit=FakeSubmit(response=huge), result_max_chars=4000
    )

    result = await asyncio.wait_for(
        manager.spawn("Summarize.", parent_turn_id="turn-p"), timeout=2
    )

    assert len(result.result) <= 4000 + len("...")
    assert result.result.endswith("...")


@pytest.mark.asyncio
async def test_subagents_ride_the_background_run_registry():
    started = asyncio.Event()

    class SlowSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            started.set()
            await asyncio.sleep(0.05)
            return await super().__call__(*args, **kwargs)

    manager, _, publisher, background_runs = build_manager(submit=SlowSubmit())

    task = asyncio.create_task(manager.spawn("Ride the seam.", parent_turn_id="turn-p"))
    await asyncio.wait_for(started.wait(), timeout=1)

    active = background_runs.active()
    assert len(active) == 1
    assert active[0].tool_name == "subagent"
    assert active[0].turn_id == "turn-p"

    result = await asyncio.wait_for(task, timeout=2)
    assert result.status == "completed"
    snapshot = background_runs.snapshot()
    assert snapshot[-1].status == "completed"
    started_events = publisher.of(events.ToolStarted)
    assert started_events, "subagent activity uses the existing tool event lifecycle"


@pytest.mark.asyncio
async def test_spawn_rejects_empty_tasks():
    manager, _, _, _ = build_manager()
    with pytest.raises(ValueError):
        await manager.spawn("   ", parent_turn_id="turn-p")


@pytest.mark.asyncio
async def test_stop_cancels_running_subagents_with_surfaced_reason():
    started = asyncio.Event()

    class SlowSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            started.set()
            await asyncio.sleep(10)
            return await super().__call__(*args, **kwargs)

    manager, _, publisher, background_runs = build_manager(submit=SlowSubmit())
    task = asyncio.create_task(manager.spawn("Shutdown bait.", parent_turn_id="turn-p"))
    await asyncio.wait_for(started.wait(), timeout=1)

    await asyncio.wait_for(manager.stop(reason="runtime restart"), timeout=2)
    cancelled = publisher.of(events.ToolCancelled)
    assert cancelled and cancelled[0].reason == "runtime restart"
    snapshot = background_runs.snapshot()
    assert all(run.status != "running" for run in snapshot)
    try:
        await asyncio.wait_for(asyncio.shield(task), timeout=1)
    except asyncio.CancelledError:
        pass


# ---------------------------------------------------------------------------
# Agent-facing spawn tool and host wiring


def test_spawn_tool_reports_bounded_result_and_uses_bound_parent_turn():
    from zara.agent.subagents import (
        bind_parent_turn,
        current_parent_turn_id,
        reset_parent_turn,
    )
    from zara.agent.tools.builtin_tools import build_subagent_tools

    manager, submit, _, background_runs = build_manager(
        submit=FakeSubmit(response="Subagent answer."),
    )

    tools = {tool.name: tool for tool in build_subagent_tools(manager)}
    assert set(tools) == set(SUBAGENT_TOOL_NAMES)

    token = bind_parent_turn("turn-tool-parent")
    try:
        output = asyncio.run(
            tools["spawn_subagent"].ainvoke({"task": "Summarize the corpus."})
        )
    finally:
        reset_parent_turn(token)

    assert "Subagent answer." in output
    record = background_runs.snapshot()[-1]
    assert record.turn_id == "turn-tool-parent"
    assert current_parent_turn_id() == ""


def test_spawn_tool_denies_recursive_escalation_in_child_context():
    from zara.agent.subagents import SUBAGENT_TOOL_NAMES, SubagentToolPolicy

    policy = SubagentToolPolicy.from_parent(
        ["web_search", *SUBAGENT_TOOL_NAMES], approval_required=lambda _n: False
    )
    assert policy.permitted("web_search")
    assert not policy.permitted("spawn_subagent")


class MaxStepsStyleConfig:
    config_dir = Path("/nonexistent-zara-subagent-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 10},
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {
                "required_tools": [],
                "timeout_seconds": 5.0,
                "max_pending": 4,
            },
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

    def get_tasks_config(self):
        return {"enabled": False}

    def get_subagents_config(self):
        return {"enabled": False}


class SubagentsEnabledConfig(MaxStepsStyleConfig):
    def get_subagents_config(self):
        return {"enabled": True, "max_concurrent": 2, "result_max_chars": 4000}


class _StaticLLM:
    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        from langchain_core.messages import AIMessage

        return AIMessage(content="ok")


def build_agent_manager(monkeypatch, config):
    from zara.agent import AgentManager
    from zara.principals import PrincipalContext

    class StubMemory:
        def retrieve(self, _q, k=5):
            return []

        def start_session(self):
            return "s"

        def add_message(self, *_a):
            pass

        def summarise_session(self, _s):
            pass

    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_a, **_k: [],
    )
    monkeypatch.setattr(
        AgentManager, "_create_llm_client", lambda _self, _c: _StaticLLM()
    )
    return AgentManager(
        config=config,
        memory_manager=StubMemory(),
        principal=PrincipalContext("test:subagents", kind="test"),
    )


@pytest.mark.asyncio
async def test_host_starts_subagent_seam_and_registers_spawn_tool(monkeypatch):
    from zara.runtime.backend import LangGraphRuntimeBackend
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    config = SubagentsEnabledConfig()
    manager = build_agent_manager(monkeypatch, config)
    recorder = RecordingPublisher()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
        config=config,
    )
    try:
        host.start().result(timeout=5)
        assert host.background_runs is not None
        assert host.subagent_manager is not None
        assert manager.tool_registry.get_tool("spawn_subagent") is not None
        assert manager.background_runs is host.background_runs, (
            "the agent rides the host-owned seam, not a second one"
        )
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED}:
            host.shutdown("test cleanup").result(timeout=5)
        host.join(timeout=5)


@pytest.mark.asyncio
async def test_host_leaves_subagents_disabled_by_default(monkeypatch):
    from zara.runtime.backend import LangGraphRuntimeBackend
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    config = MaxStepsStyleConfig()
    manager = build_agent_manager(monkeypatch, config)
    recorder = RecordingPublisher()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
        config=config,
    )
    try:
        host.start().result(timeout=5)
        assert host.subagent_manager is None
        assert manager.tool_registry.get_tool("spawn_subagent") is None
        assert host.background_runs is not None, (
            "the tool-run seam itself is not config-gated"
        )
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED}:
            host.shutdown("test cleanup").result(timeout=5)
        host.join(timeout=5)


@pytest.mark.asyncio
async def test_status_and_cancel_tools_follow_one_run():
    from zara.agent.tools.builtin_tools import build_subagent_tools

    started = asyncio.Event()
    release = asyncio.Event()

    class GatedSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            started.set()
            await release.wait()
            return await super().__call__(*args, **kwargs)

    manager, _, _, background_runs = build_manager(submit=GatedSubmit())
    tools = {
        tool.name: tool for tool in build_subagent_tools(manager)
    }

    unknown = await tools["subagent_status"].ainvoke({"run_id": "missing"})
    assert "No subagent run found" in unknown

    task = asyncio.create_task(
        tools["spawn_subagent"].ainvoke({"task": "Long running task."})
    )
    await asyncio.wait_for(started.wait(), timeout=1)
    run_id = background_runs.active()[0].run_id

    running = await tools["subagent_status"].ainvoke({"run_id": run_id})
    assert "running" in running

    cancelled = await tools["subagent_cancel"].ainvoke({"run_id": run_id})
    assert "cancelled" in cancelled

    again = await tools["subagent_cancel"].ainvoke({"run_id": run_id})
    assert "not running" in again

    release.set()
    try:
        await asyncio.wait_for(asyncio.shield(task), timeout=2)
    except asyncio.CancelledError:
        pass


@pytest.mark.asyncio
async def test_spawn_tool_reports_limit_denial_structured():
    from zara.agent.tools.builtin_tools import build_subagent_tools

    release = asyncio.Event()

    class GatedSubmit(FakeSubmit):
        async def __call__(self, *args, **kwargs):
            await release.wait()
            return await super().__call__(*args, **kwargs)

    manager, _, _, background_runs = build_manager(
        submit=GatedSubmit(), max_concurrent=1
    )
    tools = {tool.name: tool for tool in build_subagent_tools(manager)}

    first = asyncio.create_task(
        tools["spawn_subagent"].ainvoke({"task": "Holder."})
    )
    await asyncio.sleep(0.02)
    denied = await tools["spawn_subagent"].ainvoke({"task": "Second."})
    assert "Subagent denied" in denied
    assert "concurrency limit" in denied

    release.set()
    await asyncio.wait_for(first, timeout=2)
    await manager.stop()
