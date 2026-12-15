"""Debug-trace emitter wiring (#516 slice 2).

Covers the emitter seams slice 1 deferred: host turn/tool lifecycle,
provider legs, wire-frame codec boundary, gateway route drops, outbound
queue drops, and client hello lifecycle. No audio imports.
"""

from __future__ import annotations

import asyncio
import json
import threading
import time
from collections import deque
from pathlib import Path

import httpx
import openai
import pytest
import zmq
from langchain_core.messages import AIMessage, HumanMessage

from zara import provider_retry
from zara.agent import graph as agent_graph
from zara.debug_trace import DebugTraceSink, configure_sink
from zara.latency import LatencyTrace
from zara.principals import PrincipalContext
from zara.protocol import ProtocolMessage, decode_message, encode_message
from zara.runtime import events
from zara.runtime.backend import RuntimeBackend, RuntimeTurnResult
from zara.runtime.commands import CancelTurn, SubmitTurn
from zara.runtime.host import RuntimeHost
from zara.zmq_transport import (
    TransportConfig,
    ZaraZmqGateway,
    _GatewayOutbound,
    _RouteState,
)

TRACE_RECORD_KEYS = {"schema_version", "event", "trace_id", "turn_id", "at"}
PROSE_KEYS = {"text", "prompt", "messages", "content", "body", "reason", "result"}


@pytest.fixture(autouse=True)
def _isolated_module_sink():
    configure_sink(None)
    yield
    configure_sink(None)


class ImmediateBackend(RuntimeBackend):
    def __init__(self, response: str = "done") -> None:
        self.response = response
        self.cancelled: list[str] = []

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
        return RuntimeTurnResult(
            response=f"{self.response}:{text}",
            tool_results=({"tool": "echo", "result": "ok"},),
        )

    def commit_turn_result(self, result, *, turn_id, conversation_id=None) -> None:
        pass

    async def cancel_turn(self, turn_id: str) -> None:
        self.cancelled.append(turn_id)


class BlockingBackend(ImmediateBackend):
    def __init__(self) -> None:
        super().__init__()
        self.entered = threading.Event()

    async def submit_turn(self, text, *, turn_id, conversation_id=None,
                          context_ids=(), latency_trace=None,
                          regenerate_of_turn=None) -> RuntimeTurnResult:
        self.entered.set()
        try:
            await asyncio.Event().wait()
        except asyncio.CancelledError:
            return RuntimeTurnResult(response="STALE RESULT")
        return RuntimeTurnResult(response="unreachable")


class FailingSubmitBackend(ImmediateBackend):
    async def submit_turn(self, text, *, turn_id, conversation_id=None,
                          context_ids=(), latency_trace=None,
                          regenerate_of_turn=None) -> RuntimeTurnResult:
        raise RuntimeError("provider boom")


class CommitFailureBackend(ImmediateBackend):
    def commit_turn_result(self, result, *, turn_id, conversation_id=None) -> None:
        raise RuntimeError("commit boom")


class InvalidResultBackend(ImmediateBackend):
    async def submit_turn(self, text, *, turn_id, conversation_id=None,
                          context_ids=(), latency_trace=None,
                          regenerate_of_turn=None):
        return "not a RuntimeTurnResult"


class RecordingPublisher:
    def __init__(self) -> None:
        self.events: list[events.RuntimeEvent] = []
        self.output_ready = threading.Event()

    def __call__(self, event: events.RuntimeEvent):
        self.events.append(event)
        if isinstance(event, events.OutputReady):
            self.output_ready.set()


def stop_host(host: RuntimeHost) -> None:
    try:
        host.shutdown("test cleanup").result(timeout=5)
    except Exception:
        pass
    host.join(timeout=5)


def use_trace(tmp_path: Path) -> Path:
    configure_sink(DebugTraceSink(tmp_path / "trace.pl", tmp_path / "trace.jsonl"))
    return tmp_path / "trace.jsonl"


def records(mirror: Path) -> list[dict]:
    if not mirror.exists():
        return []
    return [json.loads(line) for line in mirror.read_text(encoding="utf-8").splitlines()]


def assert_no_prose(record: dict) -> None:
    assert not (set(record) & PROSE_KEYS), record


def wait_for_event(publisher: RecordingPublisher, event_type, timeout: float) -> bool:
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if any(isinstance(event, event_type) for event in publisher.events):
            return True
        time.sleep(0.01)
    return False


# --- host turn lifecycle ------------------------------------------------------------


def test_host_turn_emits_started_and_completed_facts(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: ImmediateBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        assert publisher.output_ready.wait(timeout=5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_completed"]
    started, completed = turn_records
    assert started["trace_id"]
    assert started["trace_id"] == completed["trace_id"]
    assert started["backend"] == "ImmediateBackend"
    assert completed["steps"] == 1
    assert completed["duration_ms"] >= 0
    for record in turn_records:
        assert_no_prose(record)
        assert set(record) <= TRACE_RECORD_KEYS | {"backend", "duration_ms", "steps"}


def test_host_turn_failure_emits_error_kind_not_prose(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: FailingSubmitBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert wait_for_event(publisher, events.AgentFailed, 5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_failed"]
    failed = turn_records[1]
    assert failed["reason_kind"] == "RuntimeError"
    assert failed["duration_ms"] >= 0
    assert_no_prose(failed)


def test_host_commit_failure_emits_commit_failed_kind(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: CommitFailureBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert wait_for_event(publisher, events.AgentFailed, 5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_failed"]
    assert turn_records[1]["reason_kind"] == "commit_failed"


def test_host_invalid_result_emits_invalid_result_kind(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: InvalidResultBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert wait_for_event(publisher, events.AgentFailed, 5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_failed"]
    assert turn_records[1]["reason_kind"] == "invalid_turn_result"


def test_host_cancel_emits_cancelled_fact_with_turn_trace_id(tmp_path):
    mirror = use_trace(tmp_path)
    backend = BlockingBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert backend.entered.wait(timeout=5)
        host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
        assert wait_for_event(publisher, events.TurnCancelled, 5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_cancelled"]
    cancelled = turn_records[1]
    assert cancelled["reason_kind"] == "cancel_command"
    assert cancelled["trace_id"] == turn_records[0]["trace_id"]
    assert_no_prose(cancelled)


class TransientBackend(ImmediateBackend):
    async def submit_turn(self, text, *, turn_id, conversation_id=None,
                          context_ids=(), latency_trace=None,
                          regenerate_of_turn=None) -> RuntimeTurnResult:
        raise _status_error(openai.RateLimitError, 429)


def test_host_degraded_turn_emits_completed_with_real_duration(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: TransientBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert publisher.output_ready.wait(timeout=5)
    finally:
        stop_host(host)

    turn_records = [r for r in records(mirror) if r["turn_id"] == receipt.turn_id]
    assert [r["event"] for r in turn_records] == ["turn_started", "turn_completed"]
    completed = turn_records[1]
    assert completed["duration_ms"] is not None
    assert completed["duration_ms"] >= 0
    assert completed["steps"] == 0


def test_publish_delivers_even_when_trace_observer_raises(tmp_path):
    use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: ImmediateBackend(), publisher=publisher)

    def exploding(event):
        raise RuntimeError("trace observer boom")

    try:
        host.start().result(timeout=5)
        monkey_check = host
        monkey_check._trace_runtime_event = exploding
        host._publisher(events.ToolCompleted(
            turn_id="turn-1", tool_run_id="run-1", tool_name="echo", success=True,
        ))
        host._publisher(events.ToolStarted(
            turn_id="turn-1", tool_run_id="run-1", tool_name="echo",
        ))
    finally:
        stop_host(host)

    delivered = [
        event for event in publisher.events if isinstance(event, events.ToolCompleted)
    ]
    assert len(delivered) == 1


def test_enabled_trace_wraps_publisher_bound_into_backend(tmp_path):
    mirror = use_trace(tmp_path)

    class BindingBackend(RuntimeBackend):
        def __init__(self) -> None:
            self.publisher = None

        def bind_event_publisher(self, publisher) -> None:
            self.publisher = publisher

        async def submit_turn(self, text, *, turn_id, conversation_id=None,
                              context_ids=(), latency_trace=None,
                              regenerate_of_turn=None) -> RuntimeTurnResult:
            self.publisher(events.ToolStarted(
                turn_id=turn_id,
                tool_run_id="tool-1",
                tool_name="calculator",
                label="binding-backend",
            ))
            return RuntimeTurnResult(response="done")

    backend = BindingBackend()
    delivered: list[events.RuntimeEvent] = []
    output_ready = threading.Event()

    def publisher(event: events.RuntimeEvent) -> None:
        delivered.append(event)
        if isinstance(event, events.OutputReady):
            output_ready.set()

    host = RuntimeHost(lambda: backend, publisher=publisher)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        assert output_ready.wait(timeout=5)
    finally:
        stop_host(host)

    assert backend.publisher is not publisher
    assert any(
        isinstance(event, events.ToolStarted) and event.tool_name == "calculator"
        for event in delivered
    )
    tool_records = [r for r in records(mirror) if r["event"] == "tool_started"]
    assert tool_records[0]["tool_run_id"] == "tool-1"
    started_records = [r for r in records(mirror) if r["event"] == "turn_started"]
    assert tool_records[0]["trace_id"] == started_records[0]["trace_id"]
    assert tool_records[0]["trace_id"]


def test_host_disabled_trace_emits_nothing(tmp_path):
    mirror = tmp_path / "trace.jsonl"
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: ImmediateBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert publisher.output_ready.wait(timeout=5)
    finally:
        stop_host(host)

    assert not mirror.exists()
    assert not (tmp_path / "trace.pl").exists()


# --- host tool lifecycle --------------------------------------------------------------


def test_host_publisher_emits_tool_lifecycle_facts(tmp_path):
    mirror = use_trace(tmp_path)
    backend = BlockingBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello")).result(timeout=5)
        assert backend.entered.wait(timeout=5)

        publish = host._publisher
        common = {"turn_id": receipt.turn_id, "conversation_id": "conversation-1"}
        publish(events.ToolQueued(label="add_todo", tool_run_id="run-1",
                                  tool_name="add_todo", **common))
        publish(events.ToolStarted(label="add_todo", tool_run_id="run-1",
                                   tool_name="add_todo", **common))
        publish(events.ToolCompleted(label="add_todo", tool_run_id="run-1",
                                     tool_name="add_todo", success=True, **common))
        publish(events.ToolFailed(label="rm", tool_run_id="run-2", tool_name="rm",
                                  reason="tool exploded in detail prose", **common))
        host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
    finally:
        stop_host(host)

    tool_records = [r for r in records(mirror) if r["event"].startswith("tool_")]
    assert [r["event"] for r in tool_records] == [
        "tool_queued",
        "tool_started",
        "tool_completed",
        "tool_failed",
    ]
    for record in tool_records:
        assert record["trace_id"]
        assert_no_prose(record)
    assert tool_records[0]["tool_run_id"] == "run-1"
    assert tool_records[0]["tool_name"] == "add_todo"
    assert tool_records[2]["success"] is True
    assert "duration_ms" in tool_records[2]
    assert tool_records[3]["tool_run_id"] == "run-2"


def test_host_tool_event_without_turn_has_no_trace_id(tmp_path):
    mirror = use_trace(tmp_path)
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: ImmediateBackend(), publisher=publisher)

    try:
        host.start().result(timeout=5)
        host._publisher(events.ToolCompleted(
            turn_id="orphan-turn",
            tool_run_id="run-9",
            tool_name="echo",
            success=True,
        ))
    finally:
        stop_host(host)

    tool_records = [r for r in records(mirror) if r["event"] == "tool_completed"]
    assert len(tool_records) == 1
    assert tool_records[0]["turn_id"] == "orphan-turn"
    assert tool_records[0]["tool_name"] == "echo"


# --- wire frames ------------------------------------------------------------------


def test_encode_emits_wire_frame_sent_fact(tmp_path):
    mirror = use_trace(tmp_path)
    message = ProtocolMessage(type="pong", id="m1", timestamp_ns=1, payload_count=0)

    frames = encode_message(message)

    sent = records(mirror)
    assert len(sent) == 1
    record = sent[0]
    assert record["event"] == "wire_frame_sent"
    assert record["frame_type"] == "pong"
    assert "seq" not in record
    assert record["body_bytes"] == len(frames[1])
    assert set(record) <= TRACE_RECORD_KEYS | {"frame_type", "seq", "body_bytes"}
    assert_no_prose(record)


def test_round_trip_emits_sent_then_received(tmp_path):
    mirror = use_trace(tmp_path)
    message = ProtocolMessage(type="pong", id="m2", timestamp_ns=1, payload_count=0)

    frames = encode_message(message)
    decode_message(frames)

    mirrored = records(mirror)
    assert [r["event"] for r in mirrored] == ["wire_frame_sent", "wire_frame_received"]
    received = mirrored[1]
    assert received["frame_type"] == "pong"
    assert received["body_bytes"] == len(frames[1])


def test_wire_frame_seq_recorded_when_present(tmp_path):
    mirror = use_trace(tmp_path)
    chunk = ProtocolMessage(
        type="audio.output.chunk", id="m3", timestamp_ns=2,
        payload_count=1, seq=7, turn_id="turn-trace-1", stream_id="stream-1",
        content_type="audio/pcm;codec=pcm_s16le",
    )

    frames = encode_message(chunk, payloads=[b"\x00\x00"])

    record = records(mirror)[0]
    assert record["seq"] == 7
    assert record["body_bytes"] == len(frames[1]) + 2


def test_wire_frames_are_silent_when_disabled(tmp_path):
    message = ProtocolMessage(type="pong", id="m4", timestamp_ns=1, payload_count=0)
    frames = encode_message(message)
    decode_message(frames)

    assert not (tmp_path / "trace.pl").exists()
    assert not (tmp_path / "trace.jsonl").exists()


# --- gateway transport ----------------------------------------------------------------


class StubSocket:
    def __init__(self) -> None:
        self.sent: list[list[bytes]] = []

    def send_multipart(self, frames, flags=0):
        self.sent.append(list(frames))


def make_gateway() -> tuple[ZaraZmqGateway, zmq.Context]:
    context = zmq.Context()
    gateway = ZaraZmqGateway(
        "inproc://trace-emitter-gateway",
        supervisor=object(),
        principal=PrincipalContext("user:local"),
        context=context,
        config=TransportConfig(linger_ms=0, event_queue_size=2),
    )
    return gateway, context


def teardown_gateway(gateway, context) -> None:
    try:
        gateway.close(timeout=0.1)
    except Exception:
        pass
    context.term()


def test_route_drop_emits_route_dropped_fact(tmp_path):
    mirror = use_trace(tmp_path)
    gateway, context = make_gateway()
    try:
        route = b"route-drop-1"
        gateway._routes[route] = _RouteState(
            session_id="sess-1", principal_id="user:local"
        )
        gateway._turn_routes[("user:local", "turn-1")] = route

        gateway._drop_route(route)
        gateway._drop_route(route)

        drops = [r for r in records(mirror) if r["event"] == "route_dropped"]
        assert len(drops) == 1
        assert drops[0]["active_turns"] == 1
        assert drops[0]["principal_id"] == "user:local"
        disconnected = [
            r for r in records(mirror) if r["event"] == "client_disconnected"
        ]
        assert len(disconnected) == 1
        assert disconnected[0]["session_id"] == "sess-1"
        assert disconnected[0]["reason_kind"] == "route_lost"
        assert_no_prose(drops[0])
    finally:
        teardown_gateway(gateway, context)


def test_outbound_overflow_emits_queue_drop_fact(tmp_path):
    mirror = use_trace(tmp_path)
    gateway, context = make_gateway()
    try:
        route = b"route-overflow-1"
        gateway._routes[route] = _RouteState(
            session_id="sess-2", principal_id="user:local"
        )
        outbound: deque = deque()
        for index in range(2):
            outbound.append(_GatewayOutbound(message=ProtocolMessage(
                type="runtime.status.ok", id=f"q{index}", timestamp_ns=1,
                payload_count=0,
            )))
        gateway._route_outbound[route] = outbound

        accepted = gateway._enqueue_outbound(route, ProtocolMessage(
            type="pong", id="fresh", timestamp_ns=1, payload_count=0,
        ))

        assert accepted is True
        assert len(gateway._route_outbound[route]) == 2
        drops = [r for r in records(mirror) if r["event"] == "event_queue_dropped"]
        assert len(drops) == 1
        assert drops[0]["queue_maxsize"] == 2
        assert drops[0]["dropped_total"] == 1
        assert drops[0]["evicted_event"] == "runtime.status.ok"
        assert drops[0]["principal_id"] == "user:local"
        assert "evicted_sequence" not in drops[0]
        assert_no_prose(drops[0])
    finally:
        teardown_gateway(gateway, context)


def test_hello_emits_client_connected_and_rehandshake(tmp_path):
    mirror = use_trace(tmp_path)
    gateway, context = make_gateway()
    try:
        socket = StubSocket()
        hello = ProtocolMessage(
            type="hello", id="h1", timestamp_ns=1, payload_count=0,
            body={"versions": [1]},
        )
        gateway._handle_hello(socket, b"route-hello-1", hello)
        gateway._handle_hello(socket, b"route-hello-1", hello)

        envelope = json.loads(socket.sent[-1][2])
        assert envelope["type"] == "hello.ok"

        lifecycle = [
            r for r in records(mirror) if r["event"].startswith("client_")
        ]
        assert [r["event"] for r in lifecycle] == [
            "client_connected",
            "client_disconnected",
            "client_connected",
        ]
        first, disconnect, second = lifecycle
        assert first["principal_id"] == "user:local"
        assert first["session_id"]
        assert disconnect["session_id"] == first["session_id"]
        assert disconnect["reason_kind"] == "route_lost"
        assert second["session_id"] != first["session_id"]
        for record in lifecycle:
            assert_no_prose(record)
    finally:
        teardown_gateway(gateway, context)


def test_gateway_trace_silent_when_disabled(tmp_path):
    gateway, context = make_gateway()
    try:
        route = b"route-silent"
        gateway._routes[route] = _RouteState(
            session_id="sess-3", principal_id="user:local"
        )
        gateway._drop_route(route)
        socket = StubSocket()
        gateway._handle_hello(socket, b"route-silent", ProtocolMessage(
            type="hello", id="h9", timestamp_ns=1, payload_count=0,
            body={"versions": [1]},
        ))

        assert not (tmp_path / "trace.pl").exists()
        assert not (tmp_path / "trace.jsonl").exists()
    finally:
        teardown_gateway(gateway, context)


# --- provider legs ----------------------------------------------------------------------


def _request() -> httpx.Request:
    return httpx.Request("POST", "https://provider.unit/v1/chat/completions")


def _status_error(error_cls, status: int):
    response = httpx.Response(status, request=_request())
    return error_cls(f"Error code: {status}", response=response, body=None)


class SleepRecorder:
    def __init__(self) -> None:
        self.delays: list[float] = []

    async def __call__(self, delay: float) -> None:
        self.delays.append(delay)


class FakeLLM:
    def __init__(self, outcomes) -> None:
        self.outcomes = list(outcomes)
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        self.calls += 1
        outcome = self.outcomes.pop(0) if len(self.outcomes) > 1 else self.outcomes[0]
        if isinstance(outcome, BaseException):
            raise outcome
        return outcome


class FakeRegistry:
    def to_langchain_tools(self):
        return []


def _turn_state() -> dict:
    return {
        "messages": [HumanMessage("hi")],
        "turn_id": "turn-trace-1",
        "conversation_id": "conversation-1",
        "step_count": 0,
        "provider_retries": 0,
    }


@pytest.mark.asyncio
async def test_agent_node_emits_llm_request_retry_response_facts(tmp_path, monkeypatch):
    mirror = use_trace(tmp_path)
    monkeypatch.setattr(provider_retry, "sleep", SleepRecorder())
    llm = FakeLLM([_status_error(openai.RateLimitError, 429), AIMessage("hello there")])
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, None)

    result = await node(_turn_state(), None)

    assert result["messages"][-1].content == "hello there"
    leg_records = [r for r in records(mirror) if r["event"].startswith("llm_")]
    assert [r["event"] for r in leg_records] == [
        "llm_request",
        "llm_retry",
        "llm_response",
    ]
    request, retry, response = leg_records
    assert request["provider"] == "FakeLLM"
    assert request["request_index"] == 0
    assert request["turn_id"] == "turn-trace-1"
    assert request["trace_id"] == ""
    assert retry["retry_index"] == 1
    assert retry["delay_ms"] == 500.0
    assert retry["error_kind"] == "RateLimitError"
    assert response["duration_ms"] >= 0
    assert response["output_chars"] == len("hello there")
    for record in leg_records:
        assert_no_prose(record)


@pytest.mark.asyncio
async def test_agent_node_emits_llm_failed_fact_without_response(tmp_path, monkeypatch):
    mirror = use_trace(tmp_path)
    monkeypatch.setattr(provider_retry, "sleep", SleepRecorder())
    llm = FakeLLM([
        _status_error(openai.AuthenticationError, 401),
        AIMessage("never"),
    ])
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, None)

    with pytest.raises(openai.AuthenticationError):
        await node(_turn_state(), None)

    leg_records = [r for r in records(mirror) if r["event"].startswith("llm_")]
    assert [r["event"] for r in leg_records] == ["llm_request", "llm_failed"]
    failed = leg_records[-1]
    assert failed["error_kind"] == "AuthenticationError"
    assert failed["request_index"] == 0


@pytest.mark.asyncio
async def test_latency_trace_id_flows_into_llm_leg_facts(tmp_path, monkeypatch):
    mirror = use_trace(tmp_path)
    monkeypatch.setattr(provider_retry, "sleep", SleepRecorder())
    llm = FakeLLM([AIMessage("done")])
    trace = LatencyTrace(trace_id="turn-abc-trace")
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, trace)

    await node(_turn_state(), None)

    request = [r for r in records(mirror) if r["event"] == "llm_request"][0]
    assert request["trace_id"] == "turn-abc-trace"
