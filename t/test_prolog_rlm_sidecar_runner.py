from __future__ import annotations

import asyncio
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from threading import Event, Thread

import pytest

from zara.runtime.prolog_rlm_backend import (
    PrologRLMProtocolError,
    PrologRLMRuntimeBackend,
    PrologRLMRuntimeError,
    PrologRLMSidecarRunner,
    PrologRLMSubprocessRunner,
)


class FakeTool:
    def __init__(self, name: str, description: str = "test tool") -> None:
        self.name = name
        self.description = description
        self.args = {"value": {"type": "integer"}}


class FakeToolRegistry:
    def __init__(self, *, required=()) -> None:
        self._tools = {"double": FakeTool("double")}
        self._required = set(required)
        self.calls = []

    def list_tools(self):
        return list(self._tools)

    def get_tool(self, name):
        return self._tools.get(name)

    def requires_approval(self, name):
        return name in self._required

    def execute_tool(self, name, **kwargs):
        self.calls.append((name, kwargs))
        return str(int(kwargs["value"]) * 2)

    def register_tools(self, tools):
        for tool in tools:
            self._tools[tool.name] = tool

    def unregister_tools(self, names):
        for name in names:
            self._tools.pop(name, None)

    async def prepare_async(self):
        return None

    async def shutdown_async(self):
        return None


class FakeMemory:
    def start_session(self):
        return "session-1"

    def add_message(self, session_id, role, text):
        return None

    def retrieve(self, _query, k=5):
        return []

    def summarise_session(self, _session_id):
        return None


class SidecarConfig:
    def __init__(self, *, prolog_rlm=None, max_steps: int = 4) -> None:
        self._prolog_rlm = dict(prolog_rlm or {})
        self._max_steps = max_steps

    def get(self, section: str, key: str, default=None):
        if section == "agent" and key == "backend":
            return "prolog_rlm"
        return default

    def get_section(self, section: str):
        if section == "agent":
            return {"max_steps": self._max_steps, "conversation_timeout": 60}
        if section == "prolog_rlm":
            return dict(self._prolog_rlm)
        if section == "memory":
            return {"enabled": False, "top_k": 5, "max_chars": 1200}
        if section == "tool_approval":
            return {"required_tools": [], "timeout_seconds": 5.0, "max_pending": 4}
        return {}

    def get_module_search_paths(self):
        return []

    def get_agent_system_prompt(self):
        return "Test Zara system prompt"


def completed(payload: dict, text: str) -> dict:
    return {
        "protocol": "ZARA-RUNTIME/1",
        "runtime_id": "prolog-rlm",
        "request_id": payload["request_id"],
        "status": "completed",
        "text": text,
    }


class SidecarHandler(BaseHTTPRequestHandler):
    requests: list = []
    discovery: dict = {
        "runtimes": [
            {
                "id": "prolog-rlm",
                "protocol": "ZARA-RUNTIME/1",
                "installed": True,
                "available": True,
                "health": "ready",
            }
        ]
    }
    generate_behavior = None
    cancel_seen: Event = Event()

    def log_message(self, *_args):
        pass

    def do_GET(self):
        assert self.path == "/zara-runtime/v1/discover"
        self.requests.append((self.path, None))
        self.reply(SidecarHandler.discovery)

    def do_POST(self):
        payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        self.requests.append((self.path, payload))
        if self.path.endswith("/cancel"):
            SidecarHandler.cancel_seen.set()
            self.reply(
                {
                    "protocol": "ZARA-RUNTIME/1",
                    "runtime_id": "prolog-rlm",
                    "request_id": payload.get("request_id"),
                    "status": "cancel_requested",
                }
            )
            return
        behavior = SidecarHandler.generate_behavior
        body = behavior(payload) if behavior else completed(payload, '{"type":"final","text":"from prolog"}')
        self.reply(body)

    def reply(self, value, *, status: int = 200, content_type: str = "application/json") -> None:
        body = json.dumps(value).encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


@pytest.fixture
def sidecar():
    SidecarHandler.requests = []
    SidecarHandler.discovery = {
        "runtimes": [
            {
                "id": "prolog-rlm",
                "protocol": "ZARA-RUNTIME/1",
                "installed": True,
                "available": True,
                "health": "ready",
            }
        ]
    }
    SidecarHandler.generate_behavior = None
    SidecarHandler.cancel_seen = Event()
    server = ThreadingHTTPServer(("127.0.0.1", 0), SidecarHandler)
    thread = Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}/zara-runtime/v1"
    finally:
        server.shutdown()
        thread.join()
        server.server_close()


def make_runner(endpoint: str, **overrides) -> PrologRLMSidecarRunner:
    section = {"sidecar_endpoint": endpoint, "time_limit": 5.0}
    section.update(overrides)
    return PrologRLMSidecarRunner(SidecarConfig(prolog_rlm=section))


def test_sidecar_endpoint_requires_loopback() -> None:
    for endpoint in (
        "http://example.com:8000/zara-runtime/v1",
        "http://localhost:8000/zara-runtime/v1",
        "http://0.0.0.0:8000/zara-runtime/v1",
    ):
        with pytest.raises(ValueError, match="127.0.0.1"):
            make_runner(endpoint)


def test_sidecar_endpoint_requires_http_zara_runtime_v1() -> None:
    for endpoint in (
        "https://127.0.0.1:18765/zara-runtime/v1",
        "http://127.0.0.1:18765/other",
        "http://user:pass@127.0.0.1:18765/zara-runtime/v1",
        "http://127.0.0.1:18765/zara-runtime/v1?x=1",
        "http://127.0.0.1:18765/zara-runtime/v1#frag",
    ):
        with pytest.raises(ValueError, match="ZARA-RUNTIME/1"):
            make_runner(endpoint)


@pytest.mark.asyncio
async def test_sidecar_start_discovers_runtime(sidecar) -> None:
    runner = make_runner(sidecar)
    await runner.start()
    assert runner._started
    assert SidecarHandler.requests == [("/zara-runtime/v1/discover", None)]
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_start_rejects_protocol_mismatch(sidecar) -> None:
    SidecarHandler.discovery = {
        "runtimes": [
            {
                "id": "prolog-rlm",
                "protocol": "ZARA-RUNTIME/2",
                "installed": True,
                "available": True,
                "health": "ready",
            }
        ]
    }
    runner = make_runner(sidecar)
    with pytest.raises(PrologRLMRuntimeError, match="protocol"):
        await runner.start()


@pytest.mark.asyncio
async def test_sidecar_start_rejects_unavailable_runtime(sidecar) -> None:
    SidecarHandler.discovery = {
        "runtimes": [
            {
                "id": "prolog-rlm",
                "protocol": "ZARA-RUNTIME/1",
                "installed": True,
                "available": False,
                "health": "ready",
            }
        ]
    }
    runner = make_runner(sidecar)
    with pytest.raises(PrologRLMRuntimeError, match="unavailable"):
        await runner.start()


@pytest.mark.asyncio
async def test_sidecar_run_posts_generate_and_parses_final_action(sidecar) -> None:
    runner = make_runner(sidecar)
    action = await runner.run(
        prompt="planner prompt",
        context={"user_input": "hi", "step": 1},
        turn_id="turn-1",
    )
    assert action == {"type": "final", "text": "from prolog"}
    path, payload = SidecarHandler.requests[-1]
    assert path == "/zara-runtime/v1/generate"
    assert payload["protocol"] == "ZARA-RUNTIME/1"
    assert payload["request_id"] == "turn-1"
    assert payload["mode"] == "rlm"
    assert payload["prompt"] == "planner prompt"
    assert json.loads(payload["inline_context"]) == {"user_input": "hi", "step": 1}
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_run_parses_fenced_tool_action(sidecar) -> None:
    SidecarHandler.generate_behavior = lambda payload: completed(
        payload,
        '```json\n{"type":"tool","name":"double","arguments":{"value":3}}\n```',
    )
    runner = make_runner(sidecar)
    action = await runner.run(prompt="p", context={}, turn_id="turn-2")
    assert action == {"type": "tool", "name": "double", "arguments": {"value": 3}}
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_run_rejects_identity_mismatch(sidecar) -> None:
    SidecarHandler.generate_behavior = lambda payload: {
        "protocol": "ZARA-RUNTIME/1",
        "runtime_id": "prolog-rlm",
        "request_id": payload["request_id"] + "-other",
        "status": "completed",
        "text": '{"type":"final","text":"unsafe"}',
    }
    runner = make_runner(sidecar)
    with pytest.raises(PrologRLMRuntimeError, match="identity"):
        await runner.run(prompt="p", context={}, turn_id="turn-3")
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_run_reports_runtime_failure(sidecar) -> None:
    SidecarHandler.generate_behavior = lambda payload: {
        "protocol": "ZARA-RUNTIME/1",
        "runtime_id": "prolog-rlm",
        "request_id": payload["request_id"],
        "status": "failed",
        "error": {"message": "model unavailable"},
    }
    runner = make_runner(sidecar)
    with pytest.raises(PrologRLMRuntimeError, match="model unavailable"):
        await runner.run(prompt="p", context={}, turn_id="turn-4")
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_run_enforces_context_ceiling(sidecar) -> None:
    runner = make_runner(sidecar, context_bytes=1024)
    with pytest.raises(PrologRLMProtocolError, match="ceiling"):
        await runner.run(prompt="p", context={"user_input": "x" * 4096}, turn_id="turn-5")
    assert SidecarHandler.requests == []
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_run_rejects_duplicate_inflight_turn(sidecar) -> None:
    release = Event()

    def hold_until_released(payload: dict) -> dict:
        release.wait(timeout=5.0)
        return completed(payload, '{"type":"final","text":"late"}')

    SidecarHandler.generate_behavior = hold_until_released
    runner = make_runner(sidecar)
    first = asyncio.create_task(runner.run(prompt="p", context={}, turn_id="turn-6"))
    await asyncio.sleep(0.05)
    with pytest.raises(PrologRLMRuntimeError, match="already has a live request"):
        await runner.run(prompt="p", context={}, turn_id="turn-6")
    release.set()
    result = await first
    assert result["type"] == "final"
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_cancel_notifies_and_aborts_run(sidecar) -> None:
    release = Event()

    def hold_then_complete(payload: dict) -> dict:
        release.wait(timeout=5.0)
        return completed(payload, '{"type":"final","text":"discarded"}')

    SidecarHandler.generate_behavior = hold_then_complete
    runner = make_runner(sidecar)
    task = asyncio.create_task(runner.run(prompt="p", context={}, turn_id="turn-7"))
    await asyncio.sleep(0.05)
    await runner.cancel("turn-7")
    assert SidecarHandler.cancel_seen.wait(timeout=2.0)
    release.set()
    with pytest.raises(asyncio.CancelledError):
        await task
    cancel_paths = [path for path, _ in SidecarHandler.requests if path.endswith("/cancel")]
    assert cancel_paths == ["/zara-runtime/v1/cancel"]
    assert SidecarHandler.requests[-1][1]["request_id"] == "turn-7"
    await runner.stop()


@pytest.mark.asyncio
async def test_sidecar_stop_cancels_inflight_requests(sidecar) -> None:
    release = Event()

    def hold_then_complete(payload: dict) -> dict:
        release.wait(timeout=5.0)
        return completed(payload, '{"type":"final","text":"discarded"}')

    SidecarHandler.generate_behavior = hold_then_complete
    runner = make_runner(sidecar)
    task = asyncio.create_task(runner.run(prompt="p", context={}, turn_id="turn-8"))
    await asyncio.sleep(0.05)
    await runner.stop()
    release.set()
    with pytest.raises(asyncio.CancelledError):
        await task
    assert SidecarHandler.cancel_seen.is_set()


def test_backend_selects_sidecar_runner_from_config(sidecar) -> None:
    config = SidecarConfig(
        prolog_rlm={"sidecar_endpoint": sidecar, "time_limit": 5.0}
    )
    backend = PrologRLMRuntimeBackend(config)
    assert isinstance(backend._runner, PrologRLMSidecarRunner)


def test_backend_defaults_to_subprocess_runner_without_sidecar() -> None:
    backend = PrologRLMRuntimeBackend(SidecarConfig())
    assert isinstance(backend._runner, PrologRLMSubprocessRunner)


def test_backend_explicit_runner_wins(sidecar) -> None:
    class Sentinel:
        async def run(self, *, prompt, context, turn_id):
            return {"type": "final", "text": "scripted"}

        async def cancel(self, turn_id):
            return None

        async def stop(self):
            return None

    config = SidecarConfig(prolog_rlm={"sidecar_endpoint": sidecar})
    runner = Sentinel()
    backend = PrologRLMRuntimeBackend(config, runner=runner)
    assert backend._runner is runner


@pytest.mark.asyncio
async def test_agent_loop_executes_canonical_tools_across_sidecar_transport(sidecar) -> None:
    payloads = []
    scripted = [
        '{"type":"tool","name":"double","arguments":{"value":21}}',
        '{"type":"final","text":"42"}',
    ]

    def behavior(payload: dict) -> dict:
        payloads.append(payload)
        return completed(payload, scripted[len(payloads) - 1])

    SidecarHandler.generate_behavior = behavior
    registry = FakeToolRegistry()
    backend = PrologRLMRuntimeBackend(
        SidecarConfig(
            prolog_rlm={"sidecar_endpoint": sidecar, "time_limit": 5.0},
            max_steps=4,
        ),
        tool_registry=registry,
        memory_manager=FakeMemory(),
    )

    await backend.start()
    result = await backend.submit_turn("double 21", turn_id="turn-9")

    assert result.response == "42"
    assert registry.calls == [("double", {"value": 21})]
    assert result.metadata["backend"] == "prolog_rlm"
    assert payloads[0]["mode"] == "rlm"
    replan_context = json.loads(payloads[1]["inline_context"])
    assert replan_context["observations"][0]["result"] == "42"
    await backend.stop()
