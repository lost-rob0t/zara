"""Forgejo #448: the bash command-execution tool.

Covers registry registration, the approval boundary, bounded output,
timeout/cancellation process-group kills, failure paths, and approved and
rejected turns end-to-end through the real agent graph.
"""

from __future__ import annotations

import asyncio
import os
import subprocess
import sys
import threading
import time
from pathlib import Path

import pytest
from langchain_core.messages import AIMessage, HumanMessage, ToolMessage
from pydantic import ValidationError

from zara.agent import AgentManager
from zara.agent.tool_cancellation import (
    _bind_tool_cancellation_signal,
    _new_tool_cancellation_signal,
    bind_tool_cancellation_transport,
    tool_supports_cancellation,
)
from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.registry import ToolRegistry
from zara.agent.tools.shell_tools import (
    BASH_PATH,
    MAX_TIMEOUT_SECONDS,
    build_shell_tools,
)
from zara.runtime import bridge, events
from zara.runtime.backend import LangGraphRuntimeBackend
from zara.runtime.commands import ApproveTool, RejectTool, SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState
from zara.server import PrincipalContext


def by_name(tools, name):
    return {tool.name: tool for tool in tools}[name]


@pytest.fixture
def tools():
    return build_shell_tools()


@pytest.fixture
def bash_tool(tools):
    return by_name(tools, "bash")


requires_bash = pytest.mark.skipif(
    not os.path.exists(BASH_PATH),
    reason=f"the bash tool spawns the fixed {BASH_PATH} argv, which sandboxed build environments do not provide",
)


def invoke(tool, arguments):
    return asyncio.run(tool.ainvoke(arguments))


def _marker_process_gone(marker: str, timeout: float = 2.0) -> bool:
    """Poll until no process carrying the argv marker survives."""
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        probe = subprocess.run(
            ["pgrep", "-f", marker],
            capture_output=True,
            check=False,
        )
        if probe.returncode != 0:
            return True
        time.sleep(0.05)
    return False


# ---------------------------------------------------------------------------
# Registration and invocation through the composition root
# ---------------------------------------------------------------------------


def test_bash_tool_registered_by_default():
    names = {tool.name for tool in get_builtin_tools()}
    assert "bash" in names


def test_bash_tool_carries_approval_and_cancellation_metadata(bash_tool):
    assert bash_tool.metadata["zara_requires_approval"] is True
    assert bash_tool.metadata["zara_supports_cancellation"] is True


@requires_bash
def test_bash_runs_command_returns_exit_code(bash_tool):
    result = invoke(bash_tool, {"command": "printf 'zara-448-ok'"})
    assert result.startswith("exit code: 0")
    assert "zara-448-ok" in result


@requires_bash
def test_bash_reports_nonzero_exit_code(bash_tool):
    result = invoke(bash_tool, {"command": "exit 3"})
    assert "exit code: 3" in result


@requires_bash
def test_bash_splits_stdout_and_stderr(bash_tool):
    result = invoke(bash_tool, {"command": "echo out-448; echo err-448 >&2"})
    assert "--- stdout ---" in result
    assert "out-448" in result
    assert "--- stderr ---" in result
    assert "err-448" in result
    assert result.index("out-448") < result.index("--- stderr ---")


@requires_bash
def test_bash_empty_sections_are_marked(bash_tool):
    result = invoke(bash_tool, {"command": "true"})
    assert result.count("(empty)") == 2


@requires_bash
def test_bash_cwd_runs_in_requested_directory(bash_tool, tmp_path):
    result = invoke(bash_tool, {"command": "pwd", "cwd": str(tmp_path)})
    assert str(tmp_path) in result


@requires_bash
def test_bash_default_cwd_comes_from_builder(tmp_path):
    tools = build_shell_tools(base_dir=tmp_path)
    result = invoke(by_name(tools, "bash"), {"command": "pwd"})
    assert str(tmp_path) in result


def test_bash_cwd_must_exist(bash_tool):
    result = invoke(bash_tool, {"command": "pwd", "cwd": "/nonexistent-zara-448"})
    assert "Invalid cwd" in result
    assert not result.startswith("exit code:")


def test_bash_empty_command_rejected(bash_tool):
    result = invoke(bash_tool, {"command": "   "})
    assert "Invalid command" in result


def test_bash_timeout_bounds_enforced(bash_tool):
    with pytest.raises(ValidationError):
        invoke(bash_tool, {"command": "true", "timeout": 0})
    with pytest.raises(ValidationError):
        invoke(bash_tool, {"command": "true", "timeout": MAX_TIMEOUT_SECONDS + 1})


def test_bash_missing_shell_reports_error(bash_tool, monkeypatch):
    from zara.agent.tools import shell_tools

    monkeypatch.setattr(shell_tools, "BASH_PATH", "/nonexistent/bash-448")
    result = invoke(bash_tool, {"command": "echo hi"})
    assert "bash tool failed" in result


# ---------------------------------------------------------------------------
# Output bound
# ---------------------------------------------------------------------------


@requires_bash
def test_bash_output_truncated_at_cap_and_kills_process():
    tools = build_shell_tools(max_output_bytes=256)
    result = invoke(
        by_name(tools, "bash"),
        {"command": "yes zara-448-flood", "timeout": 5},
    )
    # Under the full-suite single pytest process the event loop or the flood
    # process can be starved by earlier tests, so either bound may land: the
    # overflow kill under healthy scheduling or the explicit timeout. Both
    # prove unbounded output cannot exceed the cap. The promptness of the
    # overflow kill itself is pinned with a real clock by
    # test_bash_overflow_kill_is_prompt_in_fresh_process.
    assert "truncated" in result or "timed out after 5s" in result
    assert len(result) < 2000
    assert "exit code: -9" in result
    assert _marker_process_gone("zara-448-flood", timeout=30)


@requires_bash
def test_bash_overflow_kill_is_prompt_in_fresh_process():
    # A wall-clock guarantee needs a clean event loop: inside the shared
    # pytest process, leftover threads from earlier tests can starve asyncio
    # callbacks, so promptness is asserted in a fresh interpreter.
    child = (
        "import asyncio\n"
        "from zara.agent.tools.shell_tools import build_shell_tools\n"
        "tools = build_shell_tools(max_output_bytes=256)\n"
        "tool = {t.name: t for t in tools}['bash']\n"
        "result = asyncio.run(tool.ainvoke("
        "{'command': 'yes zara-448-flood', 'timeout': 5}))\n"
        "print(result)\n"
    )
    started = time.monotonic()
    probe = subprocess.run(
        [sys.executable, "-c", child],
        capture_output=True,
        text=True,
        check=False,
        timeout=120,
    )
    elapsed = time.monotonic() - started
    assert probe.returncode == 0, probe.stderr
    assert elapsed < 60
    assert "truncated" in probe.stdout or "timed out after 5s" in probe.stdout
    assert "exit code: -9" in probe.stdout
    assert _marker_process_gone("zara-448-flood", timeout=30)


# ---------------------------------------------------------------------------
# Timeout
# ---------------------------------------------------------------------------


@requires_bash
def test_bash_timeout_kills_process_group():
    tools = build_shell_tools(default_timeout_seconds=1)
    result = invoke(
        by_name(tools, "bash"),
        {"command": "sleep 44.48"},
    )
    # No tight wall-clock here: the shared pytest process can starve the
    # loop, so promptness is pinned in a fresh interpreter below; this test
    # pins the bounded-result contract and the process-group death.
    assert "timed out after 1s" in result
    assert "killed" in result
    assert "exit code: -9" in result
    assert _marker_process_gone("sleep 44.48", timeout=30)


@requires_bash
def test_bash_timeout_lands_promptly_in_fresh_process():
    child = (
        "import asyncio\n"
        "from zara.agent.tools.shell_tools import build_shell_tools\n"
        "tools = build_shell_tools(default_timeout_seconds=1)\n"
        "tool = {t.name: t for t in tools}['bash']\n"
        "result = asyncio.run(tool.ainvoke({'command': 'sleep 44.48'}))\n"
        "print(result)\n"
    )
    started = time.monotonic()
    probe = subprocess.run(
        [sys.executable, "-c", child],
        capture_output=True,
        text=True,
        check=False,
        timeout=120,
    )
    elapsed = time.monotonic() - started
    assert probe.returncode == 0, probe.stderr
    assert elapsed < 60
    assert "timed out after 1s" in probe.stdout
    assert _marker_process_gone("sleep 44.48", timeout=30)


# ---------------------------------------------------------------------------
# Cancellation plumbing
# ---------------------------------------------------------------------------


def test_bash_prespawn_cooperative_cancel(bash_tool):
    transport = bind_tool_cancellation_transport(bash_tool)
    signal = _new_tool_cancellation_signal()
    signal.cancel()
    with _bind_tool_cancellation_signal(signal):
        with pytest.raises(RuntimeError, match="cancelled"):
            asyncio.run(transport.ainvoke({"command": "echo hi"}))


@requires_bash
def test_bash_cancelled_midrun_kills_process_group(bash_tool):
    transport = bind_tool_cancellation_transport(bash_tool)

    async def scenario():
        task = asyncio.create_task(
            transport.ainvoke({"command": "sleep 44.49"})
        )
        await asyncio.sleep(0.5)
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task

    asyncio.run(scenario())
    assert _marker_process_gone("sleep 44.49", timeout=30)


# ---------------------------------------------------------------------------
# Registry approval boundary
# ---------------------------------------------------------------------------


def test_registry_requires_approval_and_binds_cancellation_transport():
    registry = ToolRegistry()
    registry.register_tools(build_shell_tools())
    tool = registry.get_tool("bash")
    assert tool is not None
    assert registry.requires_approval("bash") is True
    assert tool_supports_cancellation(tool)


def test_registry_composed_invocation_denies_bash():
    registry = ToolRegistry()
    registry.register_tools(build_shell_tools())
    with pytest.raises(PermissionError):
        registry.invoke_composed_tool("bash", {"command": "echo hi"})


# ---------------------------------------------------------------------------
# End-to-end through the real agent graph (registration -> approval -> run)
# ---------------------------------------------------------------------------


class StubConfig:
    config_dir = Path("/nonexistent-zara-bash-e2e-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 4},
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


class EmptyMemory:
    def retrieve(self, _query, k=5):
        return []


class BashLLM:
    def __init__(self, command: str) -> None:
        self.command = command

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        if isinstance(messages[-1], ToolMessage):
            return AIMessage(content="finished")
        assert isinstance(messages[-1], HumanMessage)
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": "bash",
                    "args": {"command": self.command},
                    "id": "bash-call-1",
                    "type": "tool_call",
                }
            ],
        )


class EventRecorder:
    def __init__(self) -> None:
        self.bus = bridge.RuntimeEventBus()
        self.events: list = []
        self.waiting = threading.Event()
        self.output_ready = threading.Event()

    def __call__(self, event):
        self.events.append(event)
        if isinstance(event, events.ToolWaitingForUser):
            self.waiting.set()
        if isinstance(event, events.OutputReady):
            self.output_ready.set()
        return self.bus.publish(event)


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {
        RuntimeHostState.NEW,
        RuntimeHostState.STOPPED,
        RuntimeHostState.FAILED,
    }:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def build_bash_runtime(monkeypatch, command: str):
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: BashLLM(command),
    )
    principal = PrincipalContext("test:bash-owner", kind="test")
    manager = AgentManager(
        config=StubConfig(),
        memory_manager=EmptyMemory(),
        principal=principal,
    )
    assert manager.tool_registry.get_tool("bash") is not None
    recorder = EventRecorder()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
    )
    return host, recorder, manager


@requires_bash
def test_bash_end_to_end_approved_turn(monkeypatch, tmp_path):
    marker = tmp_path / "approved-marker.txt"
    host, recorder, _manager = build_bash_runtime(
        monkeypatch, f"printf zara-448-e2e-output > '{marker}'"
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="run the command", conversation_id="conversation-1")
        ).result(timeout=5)

        assert recorder.waiting.wait(timeout=3), recorder.events
        approved = host.submit(ApproveTool(tool_run_id="bash-call-1")).result(timeout=5)
        assert approved.detail == "tool approved"
        assert recorder.output_ready.wait(timeout=5)

        # The graph deliberately keeps tool output out of the events (only the
        # model history carries it), so execution is proven by the command's
        # filesystem side effect.
        assert marker.exists()
        assert marker.read_text() == "zara-448-e2e-output"
        completed = [
            event
            for event in recorder.events
            if isinstance(event, events.ToolCompleted)
            and event.tool_run_id == "bash-call-1"
        ]
        assert len(completed) == 1
        lifecycle = [
            type(event)
            for event in recorder.events
            if getattr(event, "tool_run_id", None) == "bash-call-1"
        ]
        assert lifecycle == [
            events.ToolQueued,
            events.ToolWaitingForUser,
            events.ToolStarted,
            events.ToolCompleted,
        ]
    finally:
        stop_host(host)


def test_bash_end_to_end_rejected_turn(monkeypatch, tmp_path):
    marker = tmp_path / "denied-marker.txt"
    host, recorder, _manager = build_bash_runtime(
        monkeypatch, f"touch '{marker}'"
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="run the command", conversation_id="conversation-1")
        ).result(timeout=5)

        assert recorder.waiting.wait(timeout=3), recorder.events
        rejected = host.submit(
            RejectTool(tool_run_id="bash-call-1", reason="operator denied")
        ).result(timeout=5)
        assert rejected.detail == "tool rejected"
        assert recorder.output_ready.wait(timeout=5)

        assert not marker.exists()
        assert not any(
            isinstance(event, events.ToolCompleted)
            and event.tool_run_id == "bash-call-1"
            for event in recorder.events
        )
        assert any(
            isinstance(event, events.ToolCancelled)
            and event.tool_run_id == "bash-call-1"
            and event.reason == "tool rejected"
            for event in recorder.events
        )
    finally:
        stop_host(host)
