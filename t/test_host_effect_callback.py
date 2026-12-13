from __future__ import annotations

import json
import subprocess
from urllib.request import Request, urlopen

from langchain_core.tools import StructuredTool

from zara.runtime import events
from zara.runtime.host_effect_callback import HostEffectCallbackServer
from zara.runtime.turn_context import TurnCapabilityLease
from zara.tasks.effect_journal import RepositoryEffectJournal


def _build_server(tmp_path, tool, publisher=None):
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    server = HostEffectCallbackServer(
        {"code_tasks": tool}, RepositoryEffectJournal(tmp_path),
        principal_id="user:test", token="abcdefghijklmnop", generation=7,
        publisher=publisher,
    )
    server.start()
    lease = TurnCapabilityLease("turn-1")
    approval = {
        "id": "approval-1", "name": "code_tasks", "effect": "process",
        "args": {"tasks": [{"task": "fix bug", "project": "work"}]},
        "attempt_id": "attempt-1", "effect_fingerprint": "effect-1",
        "idempotency_key": "key-1", "fingerprint": "authority-1",
    }
    server.register_approval("turn-1", approval, lease)
    request = {
        "protocol": "ZARA-HOST-EFFECT/1", "request_id": "turn-1",
        "tool_call_id": "attempt-1", "generation": 7,
        "attempt_id": "attempt-1", "effect_fingerprint": "effect-1",
        "idempotency_key": "key-1", "name": "code_tasks", "args": approval["args"],
    }

    def post(payload, token="abcdefghijklmnop"):
        with urlopen(Request(server.endpoint, data=json.dumps(payload).encode(),
                             headers={"Authorization": f"Bearer {token}", "Content-Type": "application/json"}), timeout=3) as response:
            return json.load(response)

    return server, approval, request, post, lease


def test_approved_effect_dispatches_once_and_replays(tmp_path):
    calls = []
    tool = StructuredTool.from_function(
        lambda tasks: calls.append(tasks) or "task-123",
        name="code_tasks", description="Start tasks",
    )
    server, _approval, request, post, lease = _build_server(tmp_path, tool)

    try:
        assert post(request)["value"] == {"result": "task-123"}
        assert post(request)["value"] == {"result": "task-123"}
        assert len(calls) == 1
        assert post({**request, "idempotency_key": "wrong"})["status"] == "denied"
        assert post(request, token="wrong")["status"] == "denied"
        lease.invalidate()
        assert post(request)["status"] == "denied"
    finally:
        server.stop()


def test_effect_execution_publishes_lifecycle_events(tmp_path):
    calls = []
    tool = StructuredTool.from_function(
        lambda tasks: calls.append(tasks) or "task-123",
        name="code_tasks", description="Start tasks",
    )
    published: list[events.RuntimeEvent] = []
    server, _approval, request, post, _lease = _build_server(
        tmp_path, tool, publisher=published.append
    )

    try:
        assert post(request)["value"] == {"result": "task-123"}
        assert post(request)["value"] == {"result": "task-123"}
        assert len(calls) == 1
        lifecycle = [(type(event).__name__, event.tool_run_id) for event in published]
        assert lifecycle == [
            ("ToolStarted", "attempt-1"),
            ("ToolCompleted", "attempt-1"),
            ("ToolStarted", "attempt-1"),
            ("ToolCompleted", "attempt-1"),
        ]
        assert published[0].turn_id == "turn-1"
        assert published[0].tool_name == "code_tasks"
        assert published[1].success is True
        assert published[1].result == "task-123"
        # Replay: the cached result is republished without re-execution.
        assert published[3].result == "task-123"
    finally:
        server.stop()


def test_failing_effect_publishes_started_then_failed(tmp_path):
    def explode(tasks):
        raise RuntimeError("worker exploded")

    tool = StructuredTool.from_function(
        explode, name="code_tasks", description="Start tasks",
    )
    published: list[events.RuntimeEvent] = []
    server, _approval, request, post, _lease = _build_server(
        tmp_path, tool, publisher=published.append
    )

    try:
        assert post(request)["status"] == "indeterminate"
        lifecycle = [(type(event).__name__, event.tool_run_id) for event in published]
        assert lifecycle == [
            ("ToolStarted", "attempt-1"),
            ("ToolFailed", "attempt-1"),
        ]
        assert "worker exploded" in published[1].reason
        assert len(published[1].reason) <= 400
    finally:
        server.stop()


def test_effect_server_without_publisher_stays_silent(tmp_path):
    calls = []
    tool = StructuredTool.from_function(
        lambda tasks: calls.append(tasks) or "task-123",
        name="code_tasks", description="Start tasks",
    )
    server, _approval, request, post, _lease = _build_server(tmp_path, tool)

    try:
        assert post(request)["value"] == {"result": "task-123"}
        assert len(calls) == 1
    finally:
        server.stop()
