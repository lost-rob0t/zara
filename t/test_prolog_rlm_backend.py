from __future__ import annotations

import asyncio
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import subprocess
from threading import Thread

import pytest
from langchain_core.tools import StructuredTool

from zara.runtime.prolog_rlm import PrologRLMRuntimeBackend
from zara.runtime.turn_context import TurnCapabilityLease, bind_turn_capability_lease
from zara.agent.tools.file_tools import FileTooling, FileToolingConfig
from zara.agent.approval_policy import ChatApprovalPolicy


class Handler(BaseHTTPRequestHandler):
    requests = []
    authorizations = []
    configured = False
    supports_documents = True
    supports_streaming = True
    streaming_script = []

    def log_message(self, *_args):
        pass

    def do_GET(self):
        body = {"runtimes": [{"id": "prolog-rlm", "protocol": "ZARA-RUNTIME/1", "available": True, "installed": True, "health": "ready", "supports_cancel": True, "supports_host_tools": self.configured, "supports_context_documents": self.supports_documents, "supports_streaming": self.supports_streaming}]}
        self.reply(body)

    def do_POST(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.requests.append((self.path, payload))
        self.authorizations.append(self.headers.get("Authorization"))
        if self.path.endswith("host-config"):
            type(self).configured = True
            self.reply({"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": payload["generation"]})
        elif self.path.endswith("cancel"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "cancel_requested"})
        elif self.path.endswith("events"):
            script = type(self).streaming_script
            response = script.pop(0) if script else {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload.get("request_id"), "status": "failed", "error": {"kind": "runtime_error", "message": "script exhausted"}}
            self.reply(response)
        else:
            if payload.get("stream"):
                self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "streaming"})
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
    Handler.authorizations = []
    Handler.configured = False
    Handler.supports_documents = True
    Handler.supports_streaming = False
    Handler.streaming_script = []
    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    thread = Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}/zara-runtime/v1"
    finally:
        server.shutdown()
        thread.join()
        server.server_close()


def test_clear_tool_always_revokes_through_policy_store(sidecar):
    store = ChatApprovalPolicy(default_enabled=True)
    store.allow_tool_always("c1", "bash", actor="desktop")
    backend = PrologRLMRuntimeBackend(
        sidecar, principal_id="user:alice", approval_policy=store
    )

    assert backend.clear_tool_always("c1", "bash", actor="desktop") == (
        True,
        "ask",
        (),
    )
    assert store.allows_tool("c1", "bash") is False
    assert backend.clear_tool_always("c1", "bash", actor="desktop") == (
        False,
        "ask",
        (),
    )


def test_loopback_protocol_turn_and_cancel(sidecar):
    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        result = await backend.submit_turn("Solve this", turn_id="turn-123", system_context="Use code")
        assert result.response == "from prolog"
        await backend.cancel_turn("turn-123")
        assert backend.principal_id == "user:alice"
    asyncio.run(run())
    path, request = Handler.requests[0]
    assert path.endswith("generate")
    assert request["prompt"] == "Solve this"
    assert request["inline_context"] == "Use code"
    assert request["mode"] == "rlm"
    assert Handler.requests[1][0].endswith("cancel")


def test_operator_selected_sidecar_provider_is_sent_without_credentials(sidecar):
    provider = {"kind": "openai_compatible", "endpoint": "http://127.0.0.1:19876/v1",
                "model": "fixture", "no_credential": True}

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice", provider=provider)
        await backend.start()
        await backend.submit_turn("test", turn_id="turn-provider")
        await backend.stop()

    asyncio.run(run())
    assert Handler.requests[0][1]["provider"] == provider
    with pytest.raises(ValueError, match="provider"):
        PrologRLMRuntimeBackend(sidecar, principal_id="user:alice",
                                provider={**provider, "api_key": "literal-secret"})


def test_read_tool_bootstrap_and_turn_fence(sidecar, tmp_path):
    (tmp_path / "note.txt").write_text("hello")
    tooling = FileTooling(FileToolingConfig(base_dir=tmp_path))

    async def run():
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id="user:alice", read_tooling=tooling, host_token="test-secret"
        )
        await backend.start()
        lease = TurnCapabilityLease("turn-read")
        with bind_turn_capability_lease(lease):
            await backend.submit_turn("read note", turn_id="turn-read")
        await backend.stop()

    asyncio.run(run())
    config_path, config = Handler.requests[0]
    assert config_path.endswith("host-config")
    assert config["endpoint"].startswith("http://127.0.0.1:")
    assert config["tools"][0]["name"] == "file_read"
    assert Handler.requests[1][1]["host_tools"] == ["file_read"]
    assert Handler.authorizations == ["Bearer test-secret", "Bearer test-secret"]


def test_server_resolves_rlm_file_read_from_prolog_repository(sidecar, tmp_path, monkeypatch):
    from zara.config import ZaraConfig
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    repository = tmp_path / "repository"
    repository.mkdir()
    subprocess.run(["git", "init", "-q", str(repository)], check=True)
    config_file = tmp_path / "config.toml"
    config_file.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
        '[tools]\nfile_tools = true\n'
        '[file_tools]\nrepository = "work"\n'
    )

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query):
            if query == "kb_config:file_repository(Alias, Path)":
                return [{"Alias": "work", "Path": str(repository)}]
            if query == "file_skill_resolver:resolved_tool(Skill, Tool)":
                return [{"Skill": "read", "Tool": "read_file"}]
            raise AssertionError(query)

    monkeypatch.setenv("ZARA_RUNTIME_HOST_TOKEN", "test-secret")
    supervisor = RuntimeSupervisor(config=ZaraConfig(str(config_file)), prolog_factory=lambda _: Prolog())
    host = supervisor._build_default_host(PrincipalContext("user:alice"), RuntimeEventBus())
    backend = host._backend_factory()
    assert backend._callback._tooling.base_dir == repository
    assert backend._host_token == "test-secret"


def test_sidecar_requires_loopback():
    for endpoint in (
        "http://example.com:8000/zara-runtime/v1",
        "http://localhost:8000/zara-runtime/v1",
    ):
        with pytest.raises(ValueError, match="127.0.0.1"):
            PrologRLMRuntimeBackend(endpoint, principal_id="user:alice")


def test_rlm_backend_stages_plugin_tools_without_publishing_early(sidecar):
    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    tool = StructuredTool.from_function(
        lambda: "ready", name="code_task_status", description="Read task status"
    )
    backend.register_tools((tool,))
    assert backend._registered_tools == {"code_task_status": tool}
    with pytest.raises(ValueError, match="already registered"):
        backend.register_tools((tool,))
    backend.unregister_tools(("code_task_status",))
    assert backend._registered_tools == {}
    backend.register_tools((tool,))
    asyncio.run(backend.stop())
    assert backend._registered_tools == {}


def test_rlm_backend_finalizes_registered_effect_tools(sidecar, tmp_path):
    from zara.tasks.effect_journal import RepositoryEffectJournal
    from zara.plugins.builtin.code_environment import CodeTasksArgs, CodeTaskLookupArgs

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    tool = StructuredTool.from_function(
        lambda tasks: "task-123", name="code_tasks", description="Start coding tasks",
        metadata={"zara_requires_approval": True}, args_schema=CodeTasksArgs,
    )
    status_tool = StructuredTool.from_function(
        lambda project, task_id: "ready", name="code_task_status",
        description="Read coding task status", args_schema=CodeTaskLookupArgs,
        metadata={"zara_read_only": True},
    )

    async def run():
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id="user:alice", host_token="abcdefghijklmnop",
            effect_journal=RepositoryEffectJournal(tmp_path),
        )
        await backend.start()
        backend.register_tools((tool, status_tool))
        await backend.finalize_tools()
        await backend.stop()

    asyncio.run(run())
    config = [body for path, body in Handler.requests if path.endswith("host-config")]
    assert len(config) == 1
    assert [entry["name"] for entry in config[0]["tools"]] == ["code_task_status", "code_tasks"]
    assert config[0]["tools"][1]["effect"] == "process"
    assert config[0]["effect_endpoint"].endswith("/zara-host-tool/v1/effect")


class KbStubEngine:
    def __init__(self, rows=None, error=None) -> None:
        self.rows = rows if rows is not None else []
        self.error = error
        self.goals: list[str] = []

    def query_all(self, goal, max_solutions=100):
        self.goals.append(goal)
        if self.error is not None:
            raise self.error
        return self.rows


def test_finalize_uses_kb_effect_registry(sidecar, tmp_path):
    import subprocess

    from zara.plugins.builtin.code_environment import CodeTasksArgs, CodeTaskLookupArgs
    from zara.tasks.effect_journal import RepositoryEffectJournal

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    tool = StructuredTool.from_function(
        lambda tasks: "task-123", name="code_tasks", description="Start coding tasks",
        metadata={"zara_requires_approval": True}, args_schema=CodeTasksArgs,
    )
    cancel_tool = StructuredTool.from_function(
        lambda task_id: "cancelled", name="code_task_cancel", description="Cancel tasks",
        metadata={"zara_requires_approval": True}, args_schema=CodeTaskLookupArgs,
    )
    engine = KbStubEngine(rows=[{"Tool": "code_tasks"}])

    async def run():
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id="user:alice", host_token="abcdefghijklmnop",
            effect_journal=RepositoryEffectJournal(tmp_path), prolog_engine=engine,
        )
        await backend.start()
        backend.register_tools((tool, cancel_tool))
        await backend.finalize_tools()
        await backend.stop()

    asyncio.run(run())
    config = [body for path, body in Handler.requests if path.endswith("host-config")]
    assert len(config) == 1
    assert "effecting_tool" in engine.goals[0]
    # The KB flags only code_tasks; the unclassified cancel tool is dropped.
    assert [entry["name"] for entry in config[0]["tools"]] == ["code_tasks"]
    assert config[0]["effect_endpoint"].endswith("/zara-host-tool/v1/effect")


def test_finalize_falls_back_when_kb_consult_fails(sidecar, tmp_path):
    import subprocess

    from zara.plugins.builtin.code_environment import CodeTasksArgs, CodeTaskLookupArgs
    from zara.tasks.effect_journal import RepositoryEffectJournal

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    tool = StructuredTool.from_function(
        lambda tasks: "task-123", name="code_tasks", description="Start coding tasks",
        metadata={"zara_requires_approval": True}, args_schema=CodeTasksArgs,
    )
    cancel_tool = StructuredTool.from_function(
        lambda task_id: "cancelled", name="code_task_cancel", description="Cancel tasks",
        metadata={"zara_requires_approval": True}, args_schema=CodeTaskLookupArgs,
    )
    engine = KbStubEngine(error=RuntimeError("kb unavailable"))

    async def run():
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id="user:alice", host_token="abcdefghijklmnop",
            effect_journal=RepositoryEffectJournal(tmp_path), prolog_engine=engine,
        )
        await backend.start()
        backend.register_tools((tool, cancel_tool))
        await backend.finalize_tools()
        await backend.stop()

    asyncio.run(run())
    config = [body for path, body in Handler.requests if path.endswith("host-config")]
    assert len(config) == 1
    # Built-in fallback set keeps both effect tools configured.
    assert [entry["name"] for entry in config[0]["tools"]] == [
        "code_tasks", "code_task_cancel",
    ]


def test_native_approval_resumes_the_original_rlm_turn(sidecar, tmp_path):
    from zara.runtime.events import ToolWaitingForUser
    from zara.tasks.effect_journal import RepositoryEffectJournal

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)

    original = Handler.do_POST
    approval = {
        "id": "approval-1", "name": "code_tasks", "effect": "process",
        "args": {"tasks": [{"task": "fix bug", "project": "work"}]},
        "fingerprint": "authority-fingerprint", "attempt_id": "attempt-1",
        "effect_fingerprint": "effect-fingerprint", "idempotency_key": "key-1",
    }

    def approval_response(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Handler.requests.append((self.path, payload))
        if self.path.endswith("host-config"):
            Handler.configured = True
            self.reply({"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": payload["generation"]})
        elif self.path.endswith("generate"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm",
                        "request_id": payload["request_id"], "generation": Handler.effect_generation,
                        "status": "approval_required", "approvals": [approval]})
        elif self.path.endswith("host-pending"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation, "status": "approval_required",
                        "approvals": [approval]})
        elif self.path.endswith("host-approval"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation, "approval_id": "approval-1", "status": "accepted"})
        elif self.path.endswith("host-approval-status"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation, "approval_id": "approval-1", "status": "completed",
                        "value": {"result": "task-123"}})
        elif self.path.endswith("resume"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm",
                        "request_id": payload["request_id"], "status": "completed",
                        "text": "I started task-123"})
        else:
            original(self)

    Handler.do_POST = approval_response
    try:
        async def run():
            backend = PrologRLMRuntimeBackend(
                sidecar, principal_id="user:alice",
                read_tooling=FileTooling(FileToolingConfig(base_dir=tmp_path)),
                host_token="abcdefghijklmnop",
                effect_journal=RepositoryEffectJournal(tmp_path),
            )
            backend.register_tools((StructuredTool.from_function(
                lambda tasks: "task-123", name="code_tasks", description="Start coding tasks"
            ),))
            Handler.effect_generation = backend._generation
            seen = []
            waiting = asyncio.Event()

            def publish(event):
                seen.append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            lease = TurnCapabilityLease("turn-approve")
            with bind_turn_capability_lease(lease):
                task = asyncio.create_task(backend.submit_turn("needs approval", turn_id="turn-approve"))
                await asyncio.wait_for(waiting.wait(), timeout=5)
                assert not task.done()
                await backend.approve_tool("approval-1")
                result = await asyncio.wait_for(task, timeout=5)
            assert result.response == "I started task-123"
            assert seen[0].tool_run_id == "approval-1"
            await backend.stop()

        asyncio.run(run())
        assert [path.rsplit("/", 1)[-1] for path, _ in Handler.requests[1:]] == [
            "generate", "host-pending", "host-approval", "host-approval-status", "resume"
        ]
    finally:
        Handler.do_POST = original


def test_sidecar_rejects_protocol_mismatch(sidecar):
    original = Handler.do_GET
    def wrong(self):
        self.reply({"runtimes": [{"id": "prolog-rlm", "protocol": "ZARA-RUNTIME/2", "available": True, "installed": True, "health": "ready"}]})
    Handler.do_GET = wrong
    try:
        with pytest.raises(RuntimeError, match="protocol"):
            asyncio.run(PrologRLMRuntimeBackend(sidecar, principal_id="user:alice").start())
    finally:
        Handler.do_GET = original


def test_sidecar_rejects_mismatched_request_identity(sidecar):
    original = Handler.do_POST
    def wrong(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"] + "-other", "status": "completed", "text": "unsafe"})
    Handler.do_POST = wrong
    try:
        async def run():
            backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
            await backend.start()
            with pytest.raises(RuntimeError, match="identity mismatch"):
                await backend.submit_turn("hello", turn_id="turn-1")
        asyncio.run(run())
    finally:
        Handler.do_POST = original


def test_sidecar_reports_runtime_failure(sidecar):
    original = Handler.do_POST
    def failed(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": payload["request_id"], "status": "failed", "error": {"message": "model unavailable"}})
    Handler.do_POST = failed
    try:
        async def run():
            backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
            await backend.start()
            with pytest.raises(RuntimeError, match="model unavailable"):
                await backend.submit_turn("hello", turn_id="turn-1")
        asyncio.run(run())
    finally:
        Handler.do_POST = original


def test_runtime_host_starts_with_rlm_but_exposes_no_unbridged_host_tools(sidecar, tmp_path):
    from zara.config import ZaraConfig
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
        '[tasks]\nenabled = true\n'
    )
    config = ZaraConfig(str(config_path))
    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    published = []
    host = RuntimeHost(
        lambda: backend,
        config=config,
        publisher=published.append,
    )
    try:
        host.start().result(timeout=10)
        assert host.state is RuntimeHostState.RUNNING
        assert host._task_runner is None
        assert any("task runner startup failed" in event.reason for event in published if hasattr(event, "reason"))
    finally:
        host.shutdown("test cleanup").result(timeout=10)
        host.join(timeout=10)


def test_rlm_config_rejects_non_loopback_endpoint(tmp_path):
    from zara.config import ConfigError, ZaraConfig

    path = tmp_path / "config.toml"
    path.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        'prolog_rlm_endpoint = "http://example.com:18765/zara-runtime/v1"\n'
    )
    with pytest.raises(ConfigError, match="prolog_rlm_endpoint"):
        ZaraConfig(str(path))


def test_history_is_committed_only_after_host_fence(sidecar):
    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        first = await backend.submit_turn("first", turn_id="turn-1", conversation_id="chat-a")
        await backend.submit_turn("stale", turn_id="turn-2", conversation_id="chat-a")
        assert Handler.requests[-1][1]["inline_context"] == ""
        backend.commit_turn_result(first, turn_id="turn-1", conversation_id="chat-a")
        await backend.submit_turn("next", turn_id="turn-3", conversation_id="chat-a")
        context = Handler.requests[-1][1]["inline_context"]
        assert "user: first" in context
        assert "assistant: from prolog" in context
        assert "stale" not in context
        await backend.submit_turn("other", turn_id="turn-4", conversation_id="chat-b")
        assert Handler.requests[-1][1]["inline_context"] == ""
        await backend.submit_turn("task", turn_id="turn-5", conversation_id="chat-a", conversation_history=[])
        assert Handler.requests[-1][1]["inline_context"] == ""
    asyncio.run(run())


def test_conversation_history_has_global_bound(sidecar):
    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        for index in range(33):
            conversation_id = f"chat-{index}"
            result = await backend.submit_turn(
                f"message-{index}", turn_id=f"turn-{index}", conversation_id=conversation_id
            )
            backend.commit_turn_result(
                result, turn_id=f"turn-{index}", conversation_id=conversation_id
            )
        await backend.submit_turn("again", turn_id="turn-new", conversation_id="chat-0")
        assert Handler.requests[-1][1]["inline_context"] == ""
    asyncio.run(run())


def _document_store(principal_id: str = "user:alice"):
    from zara.context import ContextAttachmentStore
    from zara.principals import PrincipalContext

    return ContextAttachmentStore(
        principal=PrincipalContext(principal_id=principal_id, kind="runtime-backend")
    )


def test_uploaded_context_becomes_sidecar_documents(sidecar):
    from zara.context import ContextAttachmentScope, ContextSensitivity

    async def run():
        store = _document_store()
        item = store.acquire_text(
            "uploaded file body",
            conversation_id="conv-docs",
            display_name="notes.txt",
            sensitivity=ContextSensitivity.PRIVATE,
            scope=ContextAttachmentScope.CONVERSATION,
        )
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id=store.principal.principal_id, attachment_store=store
        )
        await backend.start()
        try:
            await backend.submit_turn(
                "summarize", turn_id="turn-docs", conversation_id="conv-docs",
                context_ids=(item.id,),
            )
        finally:
            await backend.stop()

    asyncio.run(run())
    request = Handler.requests[0][1]
    assert request["context_documents"] == [{"name": "notes.txt", "content": "uploaded file body"}]
    assert request["inline_context"] == ""
    assert request["mode"] == "rlm"


def test_secret_context_is_withheld_from_sidecar_documents(sidecar):
    from zara.context import ContextAttachmentScope, ContextSensitivity

    async def run():
        store = _document_store()
        item = store.acquire_text(
            "token hunter2",
            conversation_id="conv-secret",
            display_name="creds.txt",
            sensitivity=ContextSensitivity.SECRET,
            scope=ContextAttachmentScope.CONVERSATION,
        )
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id=store.principal.principal_id, attachment_store=store
        )
        await backend.start()
        try:
            await backend.submit_turn(
                "use it", turn_id="turn-secret", conversation_id="conv-secret",
                context_ids=(item.id,),
            )
        finally:
            await backend.stop()

    asyncio.run(run())
    documents = Handler.requests[0][1]["context_documents"]
    assert documents == [{"name": "creds.txt", "content": "<secret context withheld from model>"}]


def test_rlm_backend_acquires_and_revokes_text_context(sidecar):
    from zara.context import ContextSensitivity

    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    context_id = backend.acquire_text_context(
        "hello", conversation_id="conv-1", display_name="x.txt",
        sensitivity=ContextSensitivity.PRIVATE,
    )
    assert context_id.startswith("ctx-")
    assert backend.revoke_text_context(context_id, conversation_id="conv-1") is True
    assert backend.revoke_text_context(context_id, conversation_id="conv-1") is False


def test_context_store_principal_mismatch_is_rejected(sidecar):
    store = _document_store(principal_id="user:alice")
    with pytest.raises(ValueError, match="principal"):
        PrologRLMRuntimeBackend(sidecar, principal_id="user:other", attachment_store=store)


def test_context_ids_without_store_fail_closed(sidecar):
    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        try:
            with pytest.raises(RuntimeError, match="context"):
                await backend.submit_turn(
                    "go", turn_id="turn-nostore", conversation_id="conv-1",
                    context_ids=("ctx-missing",),
                )
        finally:
            await backend.stop()

    asyncio.run(run())


def test_sidecar_without_document_support_fails_closed(sidecar):
    from zara.context import ContextAttachmentScope, ContextSensitivity

    Handler.supports_documents = False

    async def run():
        store = _document_store()
        item = store.acquire_text(
            "body", conversation_id="conv-old", display_name="n.txt",
            sensitivity=ContextSensitivity.PRIVATE,
            scope=ContextAttachmentScope.CONVERSATION,
        )
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id=store.principal.principal_id, attachment_store=store
        )
        await backend.start()
        try:
            with pytest.raises(RuntimeError, match="context documents"):
                await backend.submit_turn(
                    "go", turn_id="turn-old", conversation_id="conv-old",
                    context_ids=(item.id,),
                )
        finally:
            await backend.stop()

    asyncio.run(run())
    generate = [payload for path, payload in Handler.requests if path.endswith("generate")]
    assert all("context_documents" not in payload for payload in generate)


def test_document_batch_bounds_fail_closed_client_side(sidecar):
    from zara.context import ContextAttachmentScope, ContextSensitivity

    async def run():
        store = _document_store()
        ids = []
        for index in range(17):
            item = store.acquire_text(
                "x", conversation_id="conv-bounds", display_name=f"f{index}.txt",
                sensitivity=ContextSensitivity.PRIVATE,
                scope=ContextAttachmentScope.CONVERSATION,
            )
            ids.append(item.id)
        backend = PrologRLMRuntimeBackend(
            sidecar, principal_id=store.principal.principal_id, attachment_store=store
        )
        await backend.start()
        try:
            with pytest.raises(ValueError, match="document"):
                await backend.submit_turn(
                    "go", turn_id="turn-bounds", conversation_id="conv-bounds",
                    context_ids=tuple(ids),
                )
        finally:
            await backend.stop()

    asyncio.run(run())


def test_daemon_rlm_backend_owns_uploaded_context(sidecar, tmp_path):
    from zara.config import ZaraConfig
    from zara.context import ContextSensitivity
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    config_file = tmp_path / "config.toml"
    config_file.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
    )

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query, *args, **kwargs):
            raise AssertionError(query)

    supervisor = RuntimeSupervisor(config=ZaraConfig(str(config_file)), prolog_factory=lambda _: Prolog())
    principal = PrincipalContext("user:alice")
    host = supervisor._build_default_host(principal, RuntimeEventBus())
    backend = host._backend_factory()
    context_id = backend.acquire_text_context(
        "uploaded body", conversation_id="conv-daemon", display_name="notes.txt",
        sensitivity=ContextSensitivity.PRIVATE,
    )
    assert context_id.startswith("ctx-")
    assert backend.principal_id == "user:alice"
    assert backend._attachment_store.principal == principal
    assert backend.revoke_text_context(context_id, conversation_id="conv-daemon") is True


def _fake_engine(rows=None):
    class FakeEngine:
        def __init__(self):
            self.queries = []

        def query_all(self, goal, max_solutions=1):
            self.queries.append((goal, max_solutions))
            return rows or []

    return FakeEngine()


class _FakeMemory:
    def __init__(self):
        self.bound = []
        self.sessions = []
        self.messages = []
        self.summarised = []
        self._counter = 0

    def bind_principal(self, principal):
        self.bound.append(principal)
        self.principal = principal
        self.principal_id = principal.principal_id

    def start_session(self):
        self._counter += 1
        session = f"session-{self._counter}"
        self.sessions.append(session)
        return session

    def add_message(self, session, role, text):
        self.messages.append((session, role, text))

    def summarise_session(self, session):
        self.summarised.append(session)


def test_query_prolog_delegates_to_bound_engine(sidecar):
    from zara.runtime.backend import UnsupportedRuntimeCommand

    async def run():
        engine = _fake_engine([{"Goal": "ok"}])
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice", prolog_engine=engine)
        await backend.start()
        try:
            solutions = await backend.query_prolog("kb_config:x(Y)", 3)
        finally:
            await backend.stop()
        return engine, solutions

    engine, solutions = asyncio.run(run())
    assert solutions == ({"Goal": "ok"},)
    assert engine.queries == [("kb_config:x(Y)", 3)]


def test_query_prolog_without_engine_is_typed_refusal(sidecar):
    from zara.runtime.backend import UnsupportedRuntimeCommand

    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    with pytest.raises(UnsupportedRuntimeCommand):
        asyncio.run(backend.query_prolog("x(Y)", 1))


def test_memory_provider_binds_and_persists_non_task_turns(sidecar):
    async def run():
        memory = _FakeMemory()
        from zara.principals import PrincipalContext

        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice", principal=PrincipalContext(principal_id="user:alice", kind="runtime-backend"))
        await backend.start()
        try:
            await backend.bind_memory_provider(memory)
            await backend.submit_turn("remember this", turn_id="turn-mem-1")
            await backend.submit_turn(
                "task turn", turn_id="turn-mem-2", conversation_history=[],
                system_context="task",
            )
            await backend.stop()
        except BaseException:
            await backend.stop()
            raise
        return memory

    memory = asyncio.run(run())
    assert len(memory.bound) == 1
    assert memory.sessions == ["session-1"]
    persisted = [(role, text) for _, role, text in memory.messages]
    assert persisted == [("user", "remember this"), ("assistant", "from prolog")]
    assert memory.summarised == ["session-1"]


def test_memory_provider_principal_mismatch_rejected(sidecar):
    from zara.principals import PrincipalContext

    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    other = PrincipalContext(principal_id="user:other", kind="runtime-backend")
    memory = _FakeMemory()
    memory.bind_principal(other)
    with pytest.raises(ValueError, match="principal"):
        asyncio.run(backend.bind_memory_provider(memory))


def test_customization_diagnostics_reports_prolog_backend(sidecar):
    backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
    diagnostics = backend.customization_diagnostics()
    assert diagnostics.hooks_enabled is False
    assert diagnostics.configured_backend == "prolog_rlm"
    assert diagnostics.backend_known is True
    assert diagnostics.override_conflict is False
    assert any(item.name == "prolog_rlm" for item in diagnostics.backends)


def test_daemon_factory_passes_prolog_engine(sidecar, tmp_path):
    from zara.config import ZaraConfig
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    config_file = tmp_path / "config.toml"
    config_file.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
    )

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query, *args, **kwargs):
            if query == "wake_words:enabled(Word)":
                return []
            return [{"Result": "ok"}]

        def query_once(self, query):
            return None

    supervisor = RuntimeSupervisor(config=ZaraConfig(str(config_file)), prolog_factory=lambda _: Prolog())
    host = supervisor._build_default_host(PrincipalContext("user:alice"), RuntimeEventBus())
    backend = host._backend_factory()
    solutions = asyncio.run(backend.query_prolog("kb_config:file_repository(A, P)", 5))
    assert solutions == ({"Result": "ok"},)


def test_file_access_policy_surface(sidecar):
    from zara.agent.tools.file_access import FileAccessMode, FileAccessPolicy

    policy = FileAccessPolicy(default_mode="sandbox", guest_ceiling="readonly")
    backend = PrologRLMRuntimeBackend(
        sidecar, principal_id="user:alice", file_access_policy=policy
    )
    assert backend.file_access_policy is policy
    assert policy.effective_mode("conv-fap").value == "sandbox"
    assert isinstance(policy.set_mode("conv-fap", "readonly", expected_revision=policy.revision("conv-fap"), actor="test"), FileAccessMode)
    assert policy.effective_mode("conv-fap").value == "readonly"


def test_file_access_policy_type_checked(sidecar):
    with pytest.raises(TypeError, match="FileAccessPolicy"):
        PrologRLMRuntimeBackend(
            sidecar, principal_id="user:alice", file_access_policy={"mode": "full"}
        )


def test_read_callback_binds_conversation_scope(tmp_path):
    from zara.agent.tools.file_access import current_file_access_conversation
    from zara.agent.tools.file_tools import FileTooling, FileToolingConfig
    from zara.runtime.host_read_callback import HostReadCallbackServer

    (tmp_path / "note.txt").write_text("hello")
    seen = []
    tooling = FileTooling(FileToolingConfig(
        base_dir=tmp_path,
        mode_provider=lambda: (seen.append(current_file_access_conversation()) or "sandbox"),
    ))
    callback = HostReadCallbackServer(tooling, token="tok", generation=7)
    lease = TurnCapabilityLease("req-scope")
    callback.register_turn("req-scope", lease, conversation_id="conv-scope")
    reply = callback._handle({
        "protocol": "ZARA-HOST-TOOL/1",
        "request_id": "req-scope",
        "tool_call_id": "tc-1",
        "generation": 7,
        "name": "file_read",
        "args": {"path": "note.txt"},
    }, "Bearer tok")
    assert reply["status"] == "ok", reply
    assert seen == ["conv-scope"]
    callback.unregister_turn("req-scope")
    assert callback._handle({
        "protocol": "ZARA-HOST-TOOL/1",
        "request_id": "req-scope",
        "tool_call_id": "tc-2",
        "generation": 7,
        "name": "file_read",
        "args": {"path": "note.txt"},
    }, "Bearer tok")["status"] == "denied"


def test_daemon_factory_builds_file_access_policy(sidecar, tmp_path, monkeypatch):
    from zara.agent.tools.file_access import FileAccessPolicy
    from zara.config import ZaraConfig
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    repository = tmp_path / "repository"
    repository.mkdir()
    subprocess.run(["git", "init", "-q", str(repository)], check=True)
    config_file = tmp_path / "config.toml"
    config_file.write_text(
        '[agent]\nbackend = "prolog_rlm"\n'
        f'prolog_rlm_endpoint = "{sidecar}"\n'
        '[tools]\nfile_tools = true\n'
        '[file_tools]\nrepository = "work"\nmode = "sandbox"\n'
    )

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query, *args, **kwargs):
            if query == "kb_config:file_repository(Alias, Path)":
                return [{"Alias": "work", "Path": str(repository)}]
            if query == "file_skill_resolver:resolved_tool(Skill, Tool)":
                return [{"Skill": "read", "Tool": "read_file"}]
            return []

    supervisor = RuntimeSupervisor(config=ZaraConfig(str(config_file)), prolog_factory=lambda _: Prolog())
    monkeypatch.setenv("ZARA_RUNTIME_HOST_TOKEN", "test-secret")
    host = supervisor._build_default_host(PrincipalContext("user:alice"), RuntimeEventBus())
    backend = host._backend_factory()
    policy = backend.file_access_policy
    assert isinstance(policy, FileAccessPolicy)
    assert policy.effective_mode("any-chat").value == "sandbox"
    assert backend._read_tooling is not None
    assert backend._read_tooling._mode_provider == policy.scoped_mode


class RecordingPublisher:
    def __init__(self):
        self.events = []

    def __call__(self, event):
        self.events.append(event)


def _completed_events_script(request_id):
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


def test_streaming_turn_publishes_deltas(sidecar):
    Handler.supports_streaming = True
    Handler.streaming_script = _completed_events_script("turn-stream-1")

    async def run():
        publisher = RecordingPublisher()
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        backend.bind_event_publisher(publisher)
        await backend.start()
        try:
            return await backend.submit_turn("say hi", turn_id="turn-stream-1"), publisher
        finally:
            await backend.stop()

    result, publisher = asyncio.run(run())
    assert result.response == "hello"
    generate_requests = [payload for path, payload in Handler.requests if path.endswith("generate")]
    assert generate_requests[-1]["stream"] is True
    events_poll = [payload for path, payload in Handler.requests if path.endswith("events")]
    assert events_poll[0] == {"protocol": "ZARA-RUNTIME/1", "request_id": "turn-stream-1", "after": 0}
    assert events_poll[1]["after"] == 3
    kinds = [(type(event).__name__, getattr(event, "text", None)) for event in publisher.events]
    assert kinds == [
        ("AssistantStarted", None),
        ("AssistantDelta", "hel"),
        ("AssistantDelta", "lo"),
        ("AssistantComplete", "hello"),
    ]


def test_streaming_failure_raises_without_completion(sidecar):
    Handler.supports_streaming = True
    Handler.streaming_script = [
        {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": "turn-stream-2", "status": "failed", "events": [], "reply": {
            "protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": "turn-stream-2",
            "status": "failed", "error": {"kind": "runtime_error", "message": "Prolog-RLM did not complete the request"},
        }},
    ]

    publisher = RecordingPublisher()

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        backend.bind_event_publisher(publisher)
        await backend.start()
        try:
            await backend.submit_turn("say hi", turn_id="turn-stream-2")
        finally:
            await backend.stop()

    with pytest.raises(RuntimeError):
        asyncio.run(run())
    assert publisher.events == []


def test_buffered_fallback_when_streaming_unsupported(sidecar):
    Handler.supports_streaming = False

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        try:
            return await backend.submit_turn("plain", turn_id="turn-buf-1")
        finally:
            await backend.stop()

    result = asyncio.run(run())
    assert result.response == "from prolog"
    generate_requests = [payload for path, payload in Handler.requests if path.endswith("generate")]
    assert "stream" not in generate_requests[-1]


def test_streaming_identity_mismatch_is_rejected(sidecar):
    Handler.supports_streaming = True
    Handler.streaming_script = [
        {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": "other-id", "status": "completed", "events": [], "reply": {
            "protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": "other-id",
            "status": "completed", "text": "hi",
        }},
    ]

    async def run():
        backend = PrologRLMRuntimeBackend(sidecar, principal_id="user:alice")
        await backend.start()
        try:
            await backend.submit_turn("say hi", turn_id="turn-stream-3")
        finally:
            await backend.stop()

    with pytest.raises(RuntimeError):
        asyncio.run(run())


def _scripted_effect_handler():
    from zara.runtime.events import ToolWaitingForUser  # noqa: F401

    original = Handler.do_POST
    state = {"name": "code_tasks", "args": {"tasks": "fix bug"}, "current": None, "events": []}

    def approval_for(index):
        return {
            "id": f"approval-{index}", "name": state["name"], "effect": "process",
            "args": state["args"], "fingerprint": f"fp-{index}",
            "attempt_id": f"attempt-{index}", "effect_fingerprint": f"efp-{index}",
            "idempotency_key": f"key-{index}",
        }

    def scripted(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Handler.requests.append((self.path, payload))
        if self.path.endswith("host-config"):
            Handler.configured = True
            self.reply({"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": payload["generation"]})
        elif self.path.endswith("generate"):
            state["current"] = approval_for(sum(1 for path, _ in Handler.requests if path.endswith("generate")))
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm",
                        "request_id": payload["request_id"], "generation": Handler.effect_generation,
                        "status": "approval_required", "approvals": [state["current"]]})
        elif self.path.endswith("host-pending"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation, "status": "approval_required",
                        "approvals": [state["current"]]})
        elif self.path.endswith("host-approval"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation,
                        "approval_id": state["current"]["id"], "status": "accepted"})
        elif self.path.endswith("host-approval-status"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "request_id": payload["request_id"],
                        "generation": Handler.effect_generation,
                        "approval_id": state["current"]["id"], "status": "completed",
                        "value": {"result": "task-123"}})
        elif self.path.endswith("resume"):
            self.reply({"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm",
                        "request_id": payload["request_id"], "status": "completed",
                        "text": "effect resumed"})
        else:
            original(self)

    Handler.do_POST = scripted
    return state, original


def _effect_backend(sidecar, tmp_path, approval_policy=None):
    from zara.tasks.effect_journal import RepositoryEffectJournal

    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    backend = PrologRLMRuntimeBackend(
        sidecar, principal_id="user:alice",
        read_tooling=FileTooling(FileToolingConfig(base_dir=tmp_path)),
        host_token="abcdefghijklmnop",
        effect_journal=RepositoryEffectJournal(tmp_path),
        approval_policy=approval_policy,
    )
    backend.register_tools((StructuredTool.from_function(
        lambda tasks: "task-123", name="code_tasks", description="Start coding tasks"
    ),))
    Handler.effect_generation = backend._generation
    return backend


def test_allow_all_chat_skips_the_sidecar_effect_prompt(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            backend.bind_event_publisher(state["events"].append)
            assert backend.approval_policy is store
            backend.set_chat_approval_policy("chat-allow", "allow_all", actor="test")
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-allow")
                with bind_turn_capability_lease(lease):
                    return await asyncio.wait_for(
                        backend.submit_turn("run it", turn_id="turn-allow", conversation_id="chat-allow"),
                        timeout=5,
                    )
            finally:
                await backend.stop()

        result = asyncio.run(run())
        assert result.response == "effect resumed"
        assert not any(isinstance(event, ToolWaitingForUser) for event in state["events"])
        assert [path.rsplit("/", 1)[-1] for path, _ in Handler.requests[1:]] == [
            "generate", "host-pending", "host-approval", "host-approval-status", "resume",
        ]
        decisions = [payload["decision"] for path, payload in Handler.requests
                     if path.endswith("host-approval")]
        assert decisions == ["approve"]
    finally:
        Handler.do_POST = original


def test_allow_always_memory_skips_the_sidecar_effect_prompt(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            backend.bind_event_publisher(state["events"].append)
            store.allow_tool_always("chat-memory", "code_tasks", actor="test")
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-memory")
                with bind_turn_capability_lease(lease):
                    return await asyncio.wait_for(
                        backend.submit_turn("run it", turn_id="turn-memory", conversation_id="chat-memory"),
                        timeout=5,
                    )
            finally:
                await backend.stop()

        result = asyncio.run(run())
        assert result.response == "effect resumed"
        assert not any(isinstance(event, ToolWaitingForUser) for event in state["events"])
    finally:
        Handler.do_POST = original


def test_ask_chat_still_prompts_the_sidecar_effect(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-ask")
                with bind_turn_capability_lease(lease):
                    task = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-ask", conversation_id="chat-ask"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    assert not task.done()
                    await backend.approve_tool("approval-1")
                    return await asyncio.wait_for(task, timeout=5)
            finally:
                await backend.stop()

        result = asyncio.run(run())
        assert result.response == "effect resumed"
        waiting_events = [event for event in state["events"] if isinstance(event, ToolWaitingForUser)]
        assert len(waiting_events) == 1
        assert waiting_events[0].conversation_id == "chat-ask"
        assert waiting_events[0].tool_name == "code_tasks"
    finally:
        Handler.do_POST = original


def test_sidecar_without_policy_store_still_prompts(sidecar, tmp_path):
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            backend = _effect_backend(sidecar, tmp_path)
            assert backend.approval_policy is None
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-nostore")
                with bind_turn_capability_lease(lease):
                    task = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-nostore", conversation_id="chat-nostore"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    await backend.approve_tool("approval-1")
                    return await asyncio.wait_for(task, timeout=5)
            finally:
                await backend.stop()

        result = asyncio.run(run())
        assert result.response == "effect resumed"
        assert any(isinstance(event, ToolWaitingForUser) for event in state["events"])
    finally:
        Handler.do_POST = original


def test_sidecar_pending_approval_exposes_bounded_inputs_preview(sidecar, tmp_path):
    from zara.agent.approval import MAX_APPROVAL_INPUTS_CHARS, ToolApprovalError
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    secret_arg = f"SECRET-BASH-PIPELINE-{'x' * 600}"
    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-inputs")
                with bind_turn_capability_lease(lease):
                    task = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-inputs", conversation_id="chat-inputs"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    tool_name, preview = backend.approval_inputs("approval-1")
                    await backend.approve_tool("approval-1")
                    await asyncio.wait_for(task, timeout=5)
                with pytest.raises(ToolApprovalError, match="not pending"):
                    backend.approval_inputs("approval-1")
                return tool_name, preview
            finally:
                await backend.stop()

        state["args"] = {"tasks": secret_arg}
        tool_name, preview = asyncio.run(run())
        assert tool_name == "code_tasks"
        assert len(preview) <= MAX_APPROVAL_INPUTS_CHARS
        assert "tasks=" in preview
        assert "SECRET-BASH-PIPELINE" in preview
        assert not any("SECRET-BASH-PIPELINE" in repr(event) for event in state["events"])
    finally:
        Handler.do_POST = original


def test_sidecar_pending_approval_preview_is_bounded_in_bytes(sidecar, tmp_path):
    # #659 MAJOR 2 (approval seam): the approval.inputs.accepted receipt is
    # validated at 1024 BYTES by both the strict codec and the Android peer,
    # so the producer preview must be byte-bounded and codepoint-safe.
    from zara.agent.approval import MAX_APPROVAL_INPUTS_BYTES, ToolApprovalError
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    cjk_arg = "界" * 400
    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-inputs-cjk")
                with bind_turn_capability_lease(lease):
                    task = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-inputs-cjk", conversation_id="chat-inputs-cjk"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    tool_name, preview = backend.approval_inputs("approval-1")
                    await backend.approve_tool("approval-1")
                    await asyncio.wait_for(task, timeout=5)
                return tool_name, preview
            finally:
                await backend.stop()

        state["args"] = {"tasks": cjk_arg}
        tool_name, preview = asyncio.run(run())
        assert tool_name == "code_tasks"
        assert len(preview.encode("utf-8")) <= MAX_APPROVAL_INPUTS_BYTES
        preview.encode("utf-8").decode("utf-8")
        assert "tasks=" in preview
    finally:
        Handler.do_POST = original


def test_sidecar_prompts_despite_allow_all_without_conversation_id(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            backend.set_chat_approval_policy("chat-allow", "allow_all", actor="test")
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-anon")
                with bind_turn_capability_lease(lease):
                    task = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-anon", conversation_id=None))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    assert not task.done()
                    await backend.approve_tool("approval-1")
                    return await asyncio.wait_for(task, timeout=5)
            finally:
                await backend.stop()

        result = asyncio.run(run())
        assert result.response == "effect resumed"
        assert any(
            isinstance(event, ToolWaitingForUser) for event in state["events"]
        )
    finally:
        Handler.do_POST = original


def test_sidecar_unknown_tool_approval_fails_closed_despite_allow_all(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            backend.set_chat_approval_policy("chat-allow", "allow_all", actor="test")
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-unknown")
                with bind_turn_capability_lease(lease):
                    await backend.submit_turn("run it", turn_id="turn-unknown", conversation_id="chat-allow")
            finally:
                await backend.stop()

        state["name"] = "code_rm_rf"
        with pytest.raises(RuntimeError, match="unknown tool approval"):
            asyncio.run(run())
    finally:
        Handler.do_POST = original


def test_allow_tool_always_decision_is_honored_by_later_sidecar_effects(sidecar, tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.events import ToolWaitingForUser

    state, original = _scripted_effect_handler()
    try:
        async def run():
            store = ChatApprovalPolicy(default_enabled=True)
            backend = _effect_backend(sidecar, tmp_path, approval_policy=store)
            waiting = asyncio.Event()

            def publish(event):
                state["events"].append(event)
                if isinstance(event, ToolWaitingForUser):
                    waiting.set()

            backend.bind_event_publisher(publish)
            await backend.start()
            try:
                lease = TurnCapabilityLease("turn-grant-1")
                with bind_turn_capability_lease(lease):
                    first = asyncio.create_task(backend.submit_turn(
                        "run it", turn_id="turn-grant-1", conversation_id="chat-grant"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    await backend.allow_tool_always("chat-grant", "code_tasks", tool_run_id="approval-1")
                    await asyncio.wait_for(first, timeout=5)

                state["events"].clear()
                waiting.clear()
                lease = TurnCapabilityLease("turn-grant-2")
                with bind_turn_capability_lease(lease):
                    second = await asyncio.wait_for(
                        backend.submit_turn("again", turn_id="turn-grant-2", conversation_id="chat-grant"),
                        timeout=5,
                    )
                granted_events = list(state["events"])

                waiting.clear()
                lease = TurnCapabilityLease("turn-other")
                with bind_turn_capability_lease(lease):
                    third = asyncio.create_task(backend.submit_turn(
                        "other chat", turn_id="turn-other", conversation_id="chat-other"))
                    await asyncio.wait_for(waiting.wait(), timeout=5)
                    await backend.approve_tool("approval-3")
                    await asyncio.wait_for(third, timeout=5)
                return second, store, granted_events
            finally:
                await backend.stop()

        second, store, granted_events = asyncio.run(run())
        assert second.response == "effect resumed"
        assert not any(isinstance(event, ToolWaitingForUser) for event in granted_events)
        assert store.allowed_tools("chat-grant") == ("code_tasks",)
        assert len([path for path, _ in Handler.requests if path.endswith("generate")]) == 3
    finally:
        Handler.do_POST = original


def test_create_runtime_backend_binds_per_chat_approval_authority(tmp_path):
    from zara.agent.approval_policy import ChatApprovalPolicy
    from zara.runtime.backend import create_runtime_backend

    class ApprovalConfig:
        def __init__(self, config_dir):
            self.config_dir = config_dir

        def get(self, section, key, default=None):
            if section == "agent" and key == "backend":
                return "prolog_rlm"
            return default

        def get_approval_policy_config(self):
            return {"approvals_enabled": True}

    backend = create_runtime_backend(ApprovalConfig(tmp_path))
    assert isinstance(backend.approval_policy, ChatApprovalPolicy)
    assert backend.approval_policy.policy_for("chat-1") == "ask"
    backend.set_chat_approval_policy("chat-1", "allow_all", actor="test")
    assert backend.approval_policy.policy_for("chat-1") == "allow_all"
    assert (tmp_path / "approval_policies.json").exists()


def test_create_runtime_backend_without_policy_config_prompts(tmp_path):
    from zara.runtime.backend import UnsupportedRuntimeCommand, create_runtime_backend

    class BareConfig:
        config_dir = tmp_path

        def get(self, section, key, default=None):
            if section == "agent" and key == "backend":
                return "prolog_rlm"
            return default

    backend = create_runtime_backend(BareConfig())
    assert backend.approval_policy is None
    with pytest.raises(UnsupportedRuntimeCommand, match="approval policy"):
        backend.set_chat_approval_policy("chat-1", "allow_all")
