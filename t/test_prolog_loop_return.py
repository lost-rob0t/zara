"""Slice gate for Forgejo #457: prolog tool turns deterministically return to the loop.

The buffered prolog-rlm approval await must be watchdog-bounded so a hung
sidecar or a lost decision fails the turn (host AgentFailed) instead of
wedging the conversation, and every guarded failure path must log and
continue instead of crashing the turn.
"""

from __future__ import annotations

import asyncio
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import subprocess
from threading import Thread

import pytest
from langchain_core.tools import StructuredTool

from zara.runtime.events import ToolWaitingForUser
from zara.runtime.prolog_rlm import PrologRLMRuntimeBackend, PrologRLMWatchdogTimeout
from zara.runtime.turn_context import TurnCapabilityLease, bind_turn_capability_lease
from zara.agent.tools.file_tools import FileTooling, FileToolingConfig

APPROVAL = {
    "id": "approval-1", "name": "code_tasks", "effect": "process",
    "args": {"tasks": [{"task": "fix bug", "project": "work"}]},
    "fingerprint": "authority-fingerprint", "attempt_id": "attempt-1",
    "effect_fingerprint": "effect-fingerprint", "idempotency_key": "key-1",
}


class Handler(BaseHTTPRequestHandler):
    requests = []
    configured = False
    supports_streaming = False
    generate_script = []
    streaming_script = []
    approval = None
    effect_generation = None
    resume_status = "completed"
    resume_error = None

    def log_message(self, *_args):
        pass

    def do_GET(self):
        body = {"runtimes": [{"id": "prolog-rlm", "protocol": "ZARA-RUNTIME/1", "available": True, "installed": True, "health": "ready", "supports_cancel": True, "supports_host_tools": self.configured, "supports_context_documents": False, "supports_streaming": self.supports_streaming}]}
        self.reply(body)

    def do_POST(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Handler.requests.append((self.path, payload))
        if self.path.endswith("host-config"):
            Handler.configured = True
            self.reply({"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": payload["generation"]})
        elif self.path.endswith("cancel"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "cancel_requested"})
        elif self.path.endswith("events"):
            script = Handler.streaming_script
            response = script.pop(0) if script else {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload.get("request_id"), "status": "failed", "error": {"kind": "runtime_error", "message": "script exhausted"}}
            self.reply(response)
        elif self.path.endswith("generate"):
            script = Handler.generate_script
            if script:
                response = {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], **script.pop(0)}
            elif payload.get("stream"):
                response = {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "streaming"}
            else:
                response = {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "completed", "text": "from prolog"}
            self.reply(response)
        elif self.path.endswith("host-pending"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"], "generation": Handler.effect_generation, "status": "approval_required", "approvals": [Handler.approval]})
        elif self.path.endswith("host-approval"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"], "generation": Handler.effect_generation, "approval_id": Handler.approval["id"], "status": "accepted"})
        elif self.path.endswith("host-approval-status"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"], "generation": Handler.effect_generation, "approval_id": Handler.approval["id"], "status": "completed", "value": {"result": "task-123"}})
        elif self.path.endswith("resume"):
            reply = {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": Handler.resume_status, "text": "I started task-123"}
            if Handler.resume_error is not None:
                reply["error"] = Handler.resume_error
            self.reply(reply)
        else:
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "completed", "text": "from prolog"})

    def reply(self, value):
        body = json.dumps(value).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


@pytest.fixture
def sidecar():
    Handler.requests = []
    Handler.configured = False
    Handler.supports_streaming = False
    Handler.generate_script = []
    Handler.streaming_script = []
    Handler.approval = None
    Handler.effect_generation = None
    Handler.resume_status = "completed"
    Handler.resume_error = None
    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    thread = Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}/zara-runtime/v1"
    finally:
        server.shutdown()
        thread.join()
        server.server_close()


def _approval_backend(sidecar, tmp_path, *, approval_watchdog_seconds=None):
    from zara.tasks.effect_journal import RepositoryEffectJournal

    kwargs = dict(
        read_tooling=FileTooling(FileToolingConfig(base_dir=tmp_path)),
        host_token="abcdefghijklmnop",
        effect_journal=RepositoryEffectJournal(tmp_path),
    )
    if approval_watchdog_seconds is not None:
        kwargs["approval_watchdog_seconds"] = approval_watchdog_seconds
    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice", **kwargs)
    backend.register_tools((StructuredTool.from_function(
        lambda tasks: "task-123", name="code_tasks", description="Start coding tasks"
    ),))
    Handler.approval = APPROVAL
    Handler.effect_generation = backend._generation
    Handler.generate_script = [
        {"status": "approval_required", "generation": backend._generation, "approvals": [APPROVAL]},
    ]
    return backend


def _waiting_publisher(seen, waiting):
    def publish(event):
        seen.append(event)
        if isinstance(event, ToolWaitingForUser):
            waiting.set()
    return publish


def test_prolog_tool_success_then_normal_turn(sidecar):
    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        try:
            first = await backend.submit_turn("solve", turn_id="turn-1", conversation_id="chat-a")
            assert first.response == "from prolog"
            backend.commit_turn_result(first, turn_id="turn-1", conversation_id="chat-a")
            second = await backend.submit_turn("again", turn_id="turn-2", conversation_id="chat-a")
            assert second.response == "from prolog"
            backend.commit_turn_result(second, turn_id="turn-2", conversation_id="chat-a")
            return backend, dict(backend._history)
        finally:
            await backend.stop()

    backend, history = asyncio.run(run())
    assert history["chat-a"] == [
        ("user", "solve"), ("assistant", "from prolog"),
        ("user", "again"), ("assistant", "from prolog"),
    ]
    generate_payloads = [payload for path, payload in Handler.requests if path.endswith("generate")]
    assert generate_payloads[1]["inline_context"] == "user: solve\nassistant: from prolog"


def test_prolog_tool_failure_then_normal_turn(sidecar):
    Handler.generate_script = [
        {"status": "failed", "error": {"message": "prolog tool exploded"}},
    ]

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        try:
            with pytest.raises(RuntimeError, match="prolog tool exploded"):
                await backend.submit_turn("solve", turn_id="turn-fail", conversation_id="chat-a")
            assert backend._history == {}
            followup = await backend.submit_turn("again", turn_id="turn-ok", conversation_id="chat-a")
            assert followup.response == "from prolog"
            backend.commit_turn_result(followup, turn_id="turn-ok", conversation_id="chat-a")
            return dict(backend._history)
        finally:
            await backend.stop()

    history = asyncio.run(run())
    assert history["chat-a"] == [("user", "again"), ("assistant", "from prolog")]


def test_approval_required_then_decision_returns(sidecar, tmp_path):
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)

    async def run():
        backend = _approval_backend(sidecar, tmp_path)
        seen = []
        waiting = asyncio.Event()
        backend.bind_event_publisher(_waiting_publisher(seen, waiting))
        await backend.start()
        try:
            lease = TurnCapabilityLease("turn-approve")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-approve"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                assert not task.done()
                await backend.approve_tool("approval-1")
                result = await asyncio.wait_for(task, timeout=5)
            assert result.response == "I started task-123"
            assert seen[0].tool_run_id == "approval-1"
        finally:
            await backend.stop()

    asyncio.run(run())
    steps = [path.rsplit("/", 1)[-1] for path, _ in Handler.requests]
    assert steps == ["host-config", "generate", "host-pending", "host-approval", "host-approval-status", "resume"]


def test_sidecar_tool_failure_after_resume_fails_the_turn_deterministically(sidecar, tmp_path):
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    Handler.resume_status = "failed"
    Handler.resume_error = {"message": "task worker died"}

    async def run():
        backend = _approval_backend(sidecar, tmp_path)
        seen = []
        waiting = asyncio.Event()
        backend.bind_event_publisher(_waiting_publisher(seen, waiting))
        await backend.start()
        try:
            lease = TurnCapabilityLease("turn-approval-fail")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-approval-fail"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                assert not task.done()
                await backend.approve_tool("approval-1")
                with pytest.raises(RuntimeError, match="task worker died"):
                    await asyncio.wait_for(task, timeout=5)
            assert seen[0].tool_run_id == "approval-1"
            assert backend._pending_approvals == {}
            followup_lease = TurnCapabilityLease("turn-after-fail")
            with bind_turn_capability_lease(followup_lease):
                followup = await backend.submit_turn("plain again", turn_id="turn-after-fail")
            assert followup.response == "from prolog"
        finally:
            await backend.stop()

    asyncio.run(run())
    steps = [path.rsplit("/", 1)[-1] for path, _ in Handler.requests]
    assert steps == [
        "host-config", "generate", "host-pending", "host-approval",
        "host-approval-status", "resume", "generate",
    ]


def test_hung_sidecar_watchdog_fails_the_turn_deterministically(sidecar, tmp_path):
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)

    async def run():
        backend = _approval_backend(sidecar, tmp_path, approval_watchdog_seconds=0.2)
        seen = []
        waiting = asyncio.Event()
        backend.bind_event_publisher(_waiting_publisher(seen, waiting))
        await backend.start()
        try:
            lease = TurnCapabilityLease("turn-watchdog")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-watchdog"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                assert not task.done()
                with pytest.raises(RuntimeError, match="did not respond within 0.2s; turn failed") as captured:
                    await asyncio.wait_for(task, timeout=5)
            assert isinstance(captured.value, PrologRLMWatchdogTimeout)
            assert backend._pending_approvals == {}
            followup_lease = TurnCapabilityLease("turn-after-watchdog")
            with bind_turn_capability_lease(followup_lease):
                followup = await backend.submit_turn("plain again", turn_id="turn-after-watchdog")
            assert followup.response == "from prolog"
        finally:
            await backend.stop()

    asyncio.run(run())


def test_watchdog_sidecar_cancel_failure_is_contained(sidecar, tmp_path, caplog):
    import logging

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    original_do_POST = Handler.do_POST

    def broken_cancel(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Handler.requests.append((self.path, payload))
        if self.path.endswith("cancel"):
            self.send_response(500)
            self.send_header("Content-Length", "0")
            self.end_headers()
            return
        original_do_POST(self)

    async def run():
        backend = _approval_backend(sidecar, tmp_path, approval_watchdog_seconds=0.2)
        seen = []
        waiting = asyncio.Event()
        backend.bind_event_publisher(_waiting_publisher(seen, waiting))
        await backend.start()
        try:
            lease = TurnCapabilityLease("turn-watchdog-cancel")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-watchdog-cancel"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                Handler.do_POST = broken_cancel
                with pytest.raises(PrologRLMWatchdogTimeout):
                    await asyncio.wait_for(task, timeout=5)
            assert backend._background_tasks
            await asyncio.gather(*backend._background_tasks)
            Handler.do_POST = original_do_POST
            followup_lease = TurnCapabilityLease("turn-after-abandon")
            with bind_turn_capability_lease(followup_lease):
                followup = await backend.submit_turn("plain again", turn_id="turn-after-abandon")
            assert followup.response == "from prolog"
        finally:
            Handler.do_POST = original_do_POST
            await backend.stop()

    with caplog.at_level(logging.DEBUG, logger="zara.runtime.prolog_rlm"):
        asyncio.run(run())
    assert any("watchdog-expired" in record.getMessage() for record in caplog.records)


def test_cancel_turn_cancels_a_live_approval_decision(sidecar, tmp_path):
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)

    async def run():
        backend = _approval_backend(sidecar, tmp_path)
        seen = []
        waiting = asyncio.Event()
        backend.bind_event_publisher(_waiting_publisher(seen, waiting))
        await backend.start()
        try:
            lease = TurnCapabilityLease("turn-cancel-live")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-cancel-live"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                await backend.cancel_turn("turn-cancel-live")
                with pytest.raises(asyncio.CancelledError):
                    await asyncio.wait_for(task, timeout=5)
            assert backend._pending_approvals == {}
        finally:
            await backend.stop()

    asyncio.run(run())
    steps = [path.rsplit("/", 1)[-1] for path, _ in Handler.requests]
    assert steps[-1] == "cancel"


def test_approval_watchdog_constructor_rejects_non_positive(sidecar):
    for value in (0, -1, "soon", None):
        with pytest.raises(ValueError, match="watchdog"):
            PrologRLMRuntimeBackend(sidecar, principal_id="user:alice", approval_watchdog_seconds=value)


def test_zara_config_rejects_invalid_approval_watchdog(tmp_path):
    from zara.config import ConfigError, ZaraConfig

    for value in ("0", "-5", '"soon"', "true"):
        path = tmp_path / "config.toml"
        path.write_text(
            '[agent]\nbackend = "prolog_rlm"\n'
            'prolog_rlm_endpoint = "http://127.0.0.1:18765/zara-runtime/v1"\n'
            f'prolog_rlm_approval_watchdog_seconds = {value}\n'
        )
        with pytest.raises(ConfigError, match="prolog_rlm_approval_watchdog_seconds"):
            ZaraConfig(str(path))


def test_zara_config_accepts_approval_watchdog(sidecar, tmp_path):
    from zara.config import ZaraConfig

    path = tmp_path / "config.toml"
    path.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
        'prolog_rlm_approval_watchdog_seconds = 30\n'
    )
    config = ZaraConfig(str(path))
    assert config.get("agent", "prolog_rlm_approval_watchdog_seconds", 120.0) == 30


def test_create_runtime_backend_reads_approval_watchdog():
    from zara.runtime.backend import create_runtime_backend

    class FakeConfig:
        def __init__(self, watchdog):
            self.watchdog = watchdog

        def get(self, section, key, default=None):
            if section == "agent" and key == "backend":
                return "prolog_rlm"
            if section == "agent" and key == "prolog_rlm_approval_watchdog_seconds":
                return self.watchdog
            return default

    backend = create_runtime_backend(FakeConfig(7))
    assert backend._approval_watchdog == 7.0


def test_daemon_factory_passes_approval_watchdog(sidecar, tmp_path):
    from zara.config import ZaraConfig
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    config_file = tmp_path / "config.toml"
    config_file.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
        'prolog_rlm_approval_watchdog_seconds = 42\n'
    )

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query, *args, **kwargs):
            return []

    supervisor = RuntimeSupervisor(config=ZaraConfig(str(config_file)), prolog_factory=lambda _: Prolog())
    host = supervisor._build_default_host(PrincipalContext("user:alice"), RuntimeEventBus())
    backend = host._backend_factory()
    assert backend._approval_watchdog == 42.0


def test_failing_memory_persistence_does_not_break_the_turn(sidecar, caplog):
    import logging

    from zara.principals import PrincipalContext

    class ExplodingMemory:
        def bind_principal(self, principal):
            self.principal = principal
            self.principal_id = principal.principal_id

        def start_session(self):
            return "session-1"

        def add_message(self, session, role, text):
            raise RuntimeError("memory backend unavailable")

        def summarise_session(self, session):
            return ""

    async def run():
        backend = PrologRLMRuntimeBackend(
            sidecar,
            principal_id="user:alice",
            principal=PrincipalContext(principal_id="user:alice", kind="runtime-backend"),
        )
        await backend.start()
        try:
            await backend.bind_memory_provider(ExplodingMemory())
            result = await backend.submit_turn("remember", turn_id="turn-mem")
            assert result.response == "from prolog"
        finally:
            await backend.stop()

    with caplog.at_level(logging.WARNING, logger="zara.runtime.prolog_rlm"):
        asyncio.run(run())
    assert any("Memory persistence failed" in record.getMessage() for record in caplog.records)


def _completed_stream_script(request_id):
    return [
        {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": request_id, "status": "pending", "events": [
            {"seq": 1, "type": "started"},
            {"seq": 2, "type": "delta", "text": "hel"},
            {"seq": 3, "type": "delta", "text": "lo"},
        ]},
        {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": request_id, "status": "completed", "events": [], "reply": {
            "protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": request_id,
            "status": "completed", "text": "hello",
        }},
    ]


def test_failing_publisher_does_not_break_the_streaming_turn(sidecar):
    Handler.supports_streaming = True
    Handler.streaming_script = _completed_stream_script("turn-stream")

    class ExplodingPublisher:
        def __call__(self, event):
            raise RuntimeError("renderer is gone")

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        backend.bind_event_publisher(ExplodingPublisher())
        await backend.start()
        try:
            result = await backend.submit_turn("say hi", turn_id="turn-stream")
            assert result.response == "hello"
        finally:
            await backend.stop()

    asyncio.run(run())
