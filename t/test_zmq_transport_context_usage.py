from __future__ import annotations

import concurrent.futures
import time

import pytest
import zmq

from zara.agent.context import ContextUsageSnapshot
from zara.protocol import ProtocolMessage, decode_message, encode_message
from zara.runtime import bridge
from zara.runtime.commands import (
    CompactContext,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchContextUsage,
    SetContextAutoCompact,
)
from zara.runtime.backend import UnsupportedRuntimeCommand
from zara.server import PrincipalContext
from zara.zmq_transport import (
    RUNTIME_REQUEST_TYPES,
    TransportConfig,
    ZaraZmqGateway,
    ZmqZaraClient,
    apply_socket_options,
)


SNAPSHOT = ContextUsageSnapshot(
    used_tokens=1234,
    budget_tokens=8000,
    auto_compact=True,
    auto_compact_threshold=0.5,
    compaction_supported=True,
    active_conversation_id="conv-7",
)


class ContextSupervisor:
    def __init__(self, *, fail_compact: bool = False) -> None:
        self.bus = bridge.RuntimeEventBus()
        self.commands = []
        self.fail_compact = fail_compact

    def subscribe(self, principal, *, maxsize=0):
        assert isinstance(principal, PrincipalContext)
        return self.bus.subscribe(maxsize=maxsize)

    def submit(self, principal, command):
        self.commands.append(command)
        future = concurrent.futures.Future()
        request_id = command.request_id
        if isinstance(command, FetchContextUsage):
            future.set_result(ContextUsageReceipt(request_id=request_id, snapshot=SNAPSHOT))
        elif isinstance(command, CompactContext):
            if self.fail_compact:
                future.set_exception(
                    UnsupportedRuntimeCommand(
                        "context compaction is not available in this runtime backend"
                    )
                )
            else:
                future.set_result(ContextCompactedReceipt(
                    request_id=request_id,
                    snapshot=SNAPSHOT,
                    changed=True,
                    before_tokens=9000,
                    after_tokens=1234,
                ))
        elif isinstance(command, SetContextAutoCompact):
            future.set_result(ContextAutoCompactReceipt(
                request_id=request_id,
                snapshot=type(SNAPSHOT)(
                    used_tokens=SNAPSHOT.used_tokens,
                    budget_tokens=SNAPSHOT.budget_tokens,
                    auto_compact=command.enabled,
                    auto_compact_threshold=SNAPSHOT.auto_compact_threshold,
                    compaction_supported=SNAPSHOT.compaction_supported,
                    active_conversation_id=SNAPSHOT.active_conversation_id,
                ),
            ))
        else:
            future.set_exception(AssertionError(f"unexpected command {command!r}"))
        return future


@pytest.fixture
def zmq_context():
    context = zmq.Context()
    try:
        yield context
    finally:
        context.term()


def _config() -> TransportConfig:
    return TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
        event_queue_size=8,
        pending_request_limit=8,
    )


def test_context_usage_commands_are_runtime_requests():
    assert {"context.usage", "context.compact", "context.compaction"} <= RUNTIME_REQUEST_TYPES


def _start_pair(zmq_context, supervisor):
    endpoint = f"inproc://context-usage-{time.time_ns()}"
    config = _config()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=config)
    client.start().result(timeout=1.0)
    return gateway, client


def test_usage_fetch_round_trips_the_snapshot(zmq_context):
    supervisor = ContextSupervisor()
    gateway, client = _start_pair(zmq_context, supervisor)
    try:
        receipt = client.submit(FetchContextUsage(conversation_id="conv-7")).result(timeout=1.0)
        assert isinstance(receipt, ContextUsageReceipt)
        assert receipt.snapshot == SNAPSHOT
        command = supervisor.commands[-1]
        assert isinstance(command, FetchContextUsage)
        assert command.conversation_id == "conv-7"
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_compact_round_trip_reports_change_counts(zmq_context):
    supervisor = ContextSupervisor()
    gateway, client = _start_pair(zmq_context, supervisor)
    try:
        receipt = client.submit(CompactContext(conversation_id="conv-7")).result(timeout=1.0)
        assert isinstance(receipt, ContextCompactedReceipt)
        assert receipt.changed is True
        assert receipt.before_tokens == 9000
        assert receipt.after_tokens == 1234
        assert receipt.snapshot == SNAPSHOT
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_auto_compact_toggle_round_trips_state(zmq_context):
    supervisor = ContextSupervisor()
    gateway, client = _start_pair(zmq_context, supervisor)
    try:
        receipt = client.submit(SetContextAutoCompact(enabled=False)).result(timeout=1.0)
        assert isinstance(receipt, ContextAutoCompactReceipt)
        assert receipt.snapshot.auto_compact is False
        assert receipt.snapshot.active_conversation_id == "conv-7"
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_unsupported_compaction_surfaces_a_protocol_error(zmq_context):
    supervisor = ContextSupervisor(fail_compact=True)
    gateway, client = _start_pair(zmq_context, supervisor)
    try:
        with pytest.raises(Exception) as error:
            client.submit(CompactContext(conversation_id="conv-7")).result(timeout=1.0)
        assert "runtime command failed" in str(error.value) or "not available" in str(error.value)
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_gateway_replies_carry_the_closed_snapshot_body(zmq_context):
    supervisor = ContextSupervisor()
    endpoint = f"inproc://context-usage-body-{time.time_ns()}"
    config = _config()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=config,
    )
    gateway.start().result(timeout=1.0)
    dealer = zmq_context.socket(zmq.DEALER)
    poller = zmq.Poller()
    poller.register(dealer, zmq.POLLIN)

    def receive(timeout_ms=1000):
        assert dict(poller.poll(timeout_ms)).get(dealer) == zmq.POLLIN
        return decode_message(dealer.recv_multipart()).message

    try:
        dealer.setsockopt(zmq.IDENTITY, b"route-context-usage")
        apply_socket_options(dealer, config, router=False)
        dealer.connect(endpoint)
        dealer.send_multipart(encode_message(ProtocolMessage(
            type="hello", id="hello-1", timestamp_ns=1, payload_count=0,
            body={"versions": [1]},
        )))
        hello = receive()
        assert hello.type == "hello.ok"
        session_id = hello.session_id
        dealer.send_multipart(encode_message(ProtocolMessage(
            type="context.usage",
            id="manual-1",
            session_id=session_id,
            conversation_id="conv-7",
            timestamp_ns=1,
            payload_count=0,
        )))
        response = receive()
        assert response.type == "context.usage.ok"
        assert response.reply_to == "manual-1"
        assert response.body == {
            "used_tokens": 1234,
            "budget_tokens": 8000,
            "auto_compact": True,
            "auto_compact_threshold_pct": 50,
            "compaction_supported": True,
            "active_conversation_id": "conv-7",
        }
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_secure_gateway_authorizes_the_meter_for_enrolled_desktops(zmq_context):
    from t.test_plugin_catalog_gateway import (
        DESKTOP_CAPABILITIES,
        connect_client,
        make_secure_gateway,
    )
    from zara.protocol import ProtocolMessage, encode_message
    from zara.security import Capability

    supervisor = ContextSupervisor()
    gateway, dealer, hello = connect_client(
        zmq_context,
        _config(),
        capabilities=DESKTOP_CAPABILITIES,
        supervisor=supervisor,
    )
    assert hello is not None and hello.type == "hello.ok"
    try:
        dealer.send_multipart(encode_message(ProtocolMessage(
            type="context.usage",
            id="secure-usage-1",
            session_id=hello.session_id,
            conversation_id="conv-7",
            timestamp_ns=1,
            payload_count=0,
        )))
        poller = zmq.Poller()
        poller.register(dealer, zmq.POLLIN)
        assert dict(poller.poll(1500)).get(dealer) == zmq.POLLIN
        response = decode_message(dealer.recv_multipart()).message
        assert response.type == "context.usage.ok"
        assert supervisor.commands[-1].conversation_id == "conv-7"
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_secure_gateway_denies_compaction_without_operator_capability(zmq_context):
    from t.test_plugin_catalog_gateway import connect_client
    from zara.protocol import ProtocolMessage, encode_message
    from zara.security import Capability

    supervisor = ContextSupervisor()
    gateway, dealer, hello = connect_client(
        zmq_context,
        _config(),
        capabilities={Capability.SESSION_BASIC, Capability.RUNTIME_STATUS},
        supervisor=supervisor,
    )
    assert hello is not None and hello.type == "hello.ok"
    try:
        dealer.send_multipart(encode_message(ProtocolMessage(
            type="context.compact",
            id="secure-compact-1",
            session_id=hello.session_id,
            conversation_id="conv-7",
            timestamp_ns=1,
            payload_count=0,
        )))
        poller = zmq.Poller()
        poller.register(dealer, zmq.POLLIN)
        assert dict(poller.poll(1500)).get(dealer) == zmq.POLLIN
        response = decode_message(dealer.recv_multipart()).message
        assert response.type == "protocol.error"
        assert supervisor.commands == []
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)
