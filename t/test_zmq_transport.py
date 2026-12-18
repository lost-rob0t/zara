from __future__ import annotations

import concurrent.futures
import queue
import time

import pytest
import zmq
import zmq.asyncio

from zara import zmq_transport as transport
from zara.client import ZaraClientState
from zara.protocol import ProtocolMessage, decode_message, encode_message
from zara.runtime import bridge, events
from zara.runtime.commands import (
    ApproveTool,
    CancelTurn,
    CommandReceipt,
    PluginCatalogReceipt,
    PrologQueryReceipt,
    RejectTool,
    RequestPluginCatalog,
    RunPrologQuery,
    SubmitTurn,
)
from zara.server import PrincipalContext, ServerState
from zara.zmq_transport import (
    ClientNotReady,
    TransportConfig,
    ZaraZmqGateway,
    ZmqZaraClient,
    apply_socket_options,
)


class FakeSupervisor:
    def __init__(self) -> None:
        self.state = ServerState.READY
        self.commands = []
        self.bus = bridge.RuntimeEventBus()

    def submit(self, principal, command):
        assert isinstance(principal, PrincipalContext)
        self.commands.append((principal, command))
        future = concurrent.futures.Future()
        if isinstance(command, SubmitTurn):
            future.set_result(CommandReceipt(request_id=command.request_id, turn_id="turn-canonical"))
        elif isinstance(command, CancelTurn):
            future.set_result(CommandReceipt(request_id=command.request_id, turn_id=command.turn_id))
        elif isinstance(command, (ApproveTool, RejectTool)):
            future.set_result(CommandReceipt(request_id=command.request_id))
        elif isinstance(command, RunPrologQuery):
            future.set_result(
                PrologQueryReceipt(
                    request_id=command.request_id,
                    solutions=({"X": "alpha"}, {"X": "beta"}),
                )
            )
        elif isinstance(command, RequestPluginCatalog):
            from zara.plugins import PluginDiagnostic, PluginState
            from zara.plugins.catalog import build_plugin_catalog

            catalog = build_plugin_catalog(
                PluginDiagnostic(
                    name="weather",
                    version="1.0",
                    plugin_type="service",
                    state=PluginState.RUNNING,
                    tools=("weather_lookup",),
                ),
                configuration_provider=lambda name: {
                    "enabled": True,
                    "compose_capabilities": (),
                    "token": "secret-value",
                },
            )
            future.set_result(
                PluginCatalogReceipt(
                    request_id=command.request_id,
                    entries=catalog.entries,
                    truncated=False,
                )
            )
        else:
            future.set_exception(AssertionError(f"unexpected command: {command!r}"))
        return future

    def subscribe(self, principal, *, maxsize=0):
        assert isinstance(principal, PrincipalContext)
        return self.bus.subscribe(maxsize=maxsize)


class BlockingSupervisor(FakeSupervisor):
    def __init__(self) -> None:
        super().__init__()
        self.blocked = []

    def submit(self, principal, command):
        assert isinstance(principal, PrincipalContext)
        self.commands.append((principal, command))
        if isinstance(command, SubmitTurn):
            future = concurrent.futures.Future()
            self.blocked.append(future)
            return future
        return super().submit(principal, command)


@pytest.fixture
def zmq_context():
    context = zmq.Context()
    try:
        yield context
    finally:
        context.term()


@pytest.fixture
def transport_config():
    return TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
    )


def unique_endpoint(prefix: str) -> str:
    return f"inproc://{prefix}-{time.time_ns()}"


def receive_message(socket: zmq.Socket, *, timeout_ms: int = 1000):
    poller = zmq.Poller()
    poller.register(socket, zmq.POLLIN)
    assert dict(poller.poll(timeout_ms)).get(socket) == zmq.POLLIN
    return decode_message(socket.recv_multipart()).message


def test_socket_options_are_finite_and_router_mandatory_is_server_only(zmq_context, transport_config):
    router = zmq_context.socket(zmq.ROUTER)
    dealer = zmq_context.socket(zmq.DEALER)
    try:
        apply_socket_options(router, transport_config, router=True)
        apply_socket_options(dealer, transport_config, router=False)

        assert router.getsockopt(zmq.SNDHWM) == 8
        assert router.getsockopt(zmq.RCVHWM) == 8
        assert router.getsockopt(zmq.MAXMSGSIZE) == 1024 * 1024
        assert router.getsockopt(zmq.LINGER) == 0

        assert dealer.getsockopt(zmq.SNDHWM) == 8
        assert dealer.getsockopt(zmq.RCVHWM) == 8
        assert dealer.getsockopt(zmq.MAXMSGSIZE) == 1024 * 1024
        assert dealer.getsockopt(zmq.LINGER) == 0

        router.bind(unique_endpoint("mandatory-option"))
        with pytest.raises(zmq.ZMQError) as error:
            router.send_multipart([b"missing-route", b"payload"], flags=zmq.NOBLOCK)
        assert error.value.errno == zmq.EHOSTUNREACH
    finally:
        router.close(0)
        dealer.close(0)


def test_client_requires_handshake_before_submit(zmq_context, transport_config):
    client = ZmqZaraClient(
        unique_endpoint("not-bound"),
        context=zmq_context,
        config=transport_config,
    )
    with pytest.raises(ClientNotReady):
        client.submit(SubmitTurn(text="no handshake"))
    assert client.state is ZaraClientState.NEW
    client.close(timeout=0.1)
    assert client.state is ZaraClientState.STOPPED


def test_gateway_rejects_command_before_hello(zmq_context, transport_config):
    endpoint = unique_endpoint("handshake-required")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-test")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)

    dealer = zmq_context.socket(zmq.DEALER)
    apply_socket_options(dealer, transport_config, router=False)
    dealer.connect(endpoint)
    dealer.send_multipart(
        encode_message(
            ProtocolMessage(
                type="ping",
                id="ping-before-hello",
                timestamp_ns=1,
                payload_count=0,
            )
        )
    )
    decoded = receive_message(dealer)
    assert decoded.type == "protocol.error"
    assert decoded.reply_to == "ping-before-hello"
    assert decoded.body == {
        "code": "handshake_required",
        "message": "handshake required",
        "retryable": True,
    }
    assert supervisor.commands == []

    dealer.close(0)
    gateway.close(timeout=1.0)


def test_client_handshake_ping_conversation_submit_cancel_and_runtime_event(
    zmq_context,
    transport_config,
):
    endpoint = unique_endpoint("roundtrip")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-owner")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)

    client = ZmqZaraClient(
        endpoint,
        context=zmq_context,
        config=transport_config,
    )
    subscription = client.subscribe(maxsize=8)
    client.start().result(timeout=1.0)
    assert client.state is ZaraClientState.READY
    assert client.session_id

    pong = client.ping().result(timeout=1.0)
    assert pong.type == "pong"

    conversation_id = client.open_conversation("conversation-a").result(timeout=1.0)
    assert conversation_id == "conversation-a"

    receipt = client.submit(
        SubmitTurn(
            request_id="request-submit",
            text="hello",
            conversation_id=conversation_id,
            context_ids=("ctx-a",),
        )
    ).result(timeout=1.0)
    assert receipt == CommandReceipt(request_id="request-submit", turn_id="turn-canonical")
    submitted = supervisor.commands[-1]
    assert submitted[0] == principal
    assert submitted[1] == SubmitTurn(
        request_id="request-submit",
        text="hello",
        conversation_id="conversation-a",
        context_ids=("ctx-a",),
    )

    cancel_receipt = client.submit(
        CancelTurn(request_id="request-cancel", turn_id="turn-canonical")
    ).result(timeout=1.0)
    assert cancel_receipt == CommandReceipt(request_id="request-cancel", turn_id="turn-canonical")
    assert supervisor.commands[-1][1] == CancelTurn(
        request_id="request-cancel",
        turn_id="turn-canonical",
    )

    query = RunPrologQuery(
        request_id="request-query",
        goal="member(X, [alpha,beta])",
        max_solutions=2,
    )
    query_receipt = client.submit(query).result(timeout=1.0)
    assert query_receipt == PrologQueryReceipt(
        request_id="request-query",
        solutions=({"X": "alpha"}, {"X": "beta"}),
    )
    assert supervisor.commands[-1] == (principal, query)

    catalog_command = RequestPluginCatalog(request_id="request-catalog")
    catalog_receipt = client.submit(catalog_command).result(timeout=1.0)
    assert catalog_receipt.request_id == "request-catalog"
    assert catalog_receipt.truncated is False
    weather = catalog_receipt.entries[0]
    assert weather.name == "weather"
    assert weather.capabilities == ("weather_lookup",)
    assert "secret-value" not in repr(catalog_receipt)
    assert supervisor.commands[-1][1].health is None
    assert supervisor.commands[-1][0] == principal

    supervisor.bus.publish(
        events.ResponseText(
            turn_id="turn-canonical",
            conversation_id="conversation-a",
            text="world",
            truncated=False,
        )
    )
    envelope = subscription.get(timeout=1.0)
    assert envelope.event == events.ResponseText(
        turn_id="turn-canonical",
        conversation_id="conversation-a",
        text="world",
        truncated=False,
    )

    client.close(timeout=1.0)
    gateway.close(timeout=1.0)
    assert client.state is ZaraClientState.STOPPED


@pytest.mark.parametrize(
    "command",
    [
        ApproveTool(request_id="approve-request", tool_run_id="tool-call-1"),
        RejectTool(
            request_id="reject-request",
            tool_run_id="tool-call-1",
            reason="not now",
        ),
    ],
)
def test_client_submits_tool_decisions_through_runtime_boundary(
    zmq_context,
    transport_config,
    command,
):
    endpoint = unique_endpoint("tool-decision")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-owner")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    subscription = client.subscribe(maxsize=8)
    client.start().result(timeout=1.0)

    try:
        turn = client.submit(SubmitTurn(text="prepare approval")).result(timeout=1.0)
        supervisor.bus.publish(
            events.ToolWaitingForUser(
                turn_id=turn.turn_id,
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                prompt="Approve reviewed_effect?",
            )
        )
        waiting = subscription.get(timeout=1.0)
        assert waiting.event.tool_run_id == "tool-call-1"

        receipt = client.submit(command).result(timeout=1.0)

        assert receipt == CommandReceipt(request_id=command.request_id)
        assert supervisor.commands[-1] == (principal, command)
    finally:
        subscription.close()
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_two_routes_do_not_receive_each_others_runtime_events(zmq_context, transport_config):
    endpoint = unique_endpoint("route-isolation")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)

    first = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    second = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    first_events = first.subscribe(maxsize=8)
    second_events = second.subscribe(maxsize=8)
    first.start().result(timeout=1.0)
    second.start().result(timeout=1.0)

    first.open_conversation("conversation-first").result(timeout=1.0)
    second.open_conversation("conversation-second").result(timeout=1.0)

    supervisor.bus.publish(
        events.ResponseText(
            turn_id="turn-first",
            conversation_id="conversation-first",
            text="only first",
            truncated=False,
        )
    )
    assert first_events.get(timeout=1.0).event.text == "only first"
    with pytest.raises(queue.Empty):
        second_events.get(timeout=0.1)

    first.close(timeout=1.0)
    second.close(timeout=1.0)
    gateway.close(timeout=1.0)


def test_gateway_restart_forgets_route_handshake_state(zmq_context, transport_config):
    endpoint = unique_endpoint("gateway-reset")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)

    dealer = zmq_context.socket(zmq.DEALER)
    dealer.setsockopt(zmq.IDENTITY, b"stable-route")
    apply_socket_options(dealer, transport_config, router=False)
    dealer.connect(endpoint)
    dealer.send_multipart(
        encode_message(
            ProtocolMessage(
                type="hello",
                id="hello-before-restart",
                timestamp_ns=1,
                payload_count=0,
                body={"versions": [1]},
            )
        )
    )
    assert receive_message(dealer).type == "hello.ok"
    dealer.close(0)

    gateway.close(timeout=1.0)
    gateway.start().result(timeout=1.0)

    dealer = zmq_context.socket(zmq.DEALER)
    dealer.setsockopt(zmq.IDENTITY, b"stable-route")
    apply_socket_options(dealer, transport_config, router=False)
    dealer.connect(endpoint)
    dealer.send_multipart(
        encode_message(
            ProtocolMessage(
                type="ping",
                id="ping-after-restart",
                timestamp_ns=2,
                payload_count=0,
            )
        )
    )
    response = receive_message(dealer)
    assert response.type == "protocol.error"
    assert response.body["code"] == "handshake_required"

    dealer.close(0)
    gateway.close(timeout=1.0)


def test_duplicate_stable_submit_id_replays_receipt_without_second_side_effect(
    zmq_context,
    transport_config,
):
    endpoint = unique_endpoint("duplicate-submit")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    client.start().result(timeout=1.0)

    command = SubmitTurn(request_id="stable-request", text="do once")
    first = client.submit(command).result(timeout=1.0)
    second = client.submit(command).result(timeout=1.0)

    assert first == second
    submitted = [item for _, item in supervisor.commands if isinstance(item, SubmitTurn)]
    assert submitted == [command]

    client.close(timeout=1.0)
    gateway.close(timeout=1.0)


def test_pending_request_cap_fails_before_unbounded_future_growth(zmq_context):
    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
        pending_request_limit=2,
    )
    endpoint = unique_endpoint("pending-cap")
    supervisor = BlockingSupervisor()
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

    client.submit(SubmitTurn(request_id="pending-1", text="one"))
    client.submit(SubmitTurn(request_id="pending-2", text="two"))
    with pytest.raises(transport.ClientBackpressureError):
        client.submit(SubmitTurn(request_id="pending-3", text="three"))

    deadline = time.monotonic() + 1.0
    while len(supervisor.blocked) < 2 and time.monotonic() < deadline:
        time.sleep(0.005)
    assert len(supervisor.blocked) == 2
    submitted_ids = [
        command.request_id
        for _, command in supervisor.commands
        if isinstance(command, SubmitTurn)
    ]
    assert submitted_ids == ["pending-1", "pending-2"]

    for future in supervisor.blocked:
        future.set_result(CommandReceipt(request_id="released", turn_id="turn-released"))
    client.close(timeout=1.0)
    gateway.close(timeout=1.0)


def test_blocked_runtime_future_does_not_starve_other_client_control(zmq_context, transport_config):
    endpoint = unique_endpoint("fairness")
    supervisor = BlockingSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    blocked = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    healthy = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    blocked.start().result(timeout=1.0)
    healthy.start().result(timeout=1.0)

    blocked.submit(SubmitTurn(request_id="blocked-turn", text="wait"))
    pong = healthy.ping().result(timeout=1.0)
    assert pong.type == "pong"

    for future in supervisor.blocked:
        future.set_result(CommandReceipt(request_id="blocked-turn", turn_id="turn-blocked"))
    blocked.close(timeout=1.0)
    healthy.close(timeout=1.0)
    gateway.close(timeout=1.0)


def test_client_rehandshakes_after_gateway_restart_with_new_session(zmq_context, transport_config):
    endpoint = unique_endpoint("rehandshake")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    client.start().result(timeout=1.0)
    first_session = client.session_id

    gateway.close(timeout=1.0)
    gateway.start().result(timeout=1.0)
    client.reconnect().result(timeout=1.0)

    assert client.state is ZaraClientState.READY
    assert client.session_id
    assert client.session_id != first_session
    assert client.ping().result(timeout=1.0).type == "pong"

    client.close(timeout=1.0)
    gateway.close(timeout=1.0)


def test_owner_threads_are_dead_after_close_and_objects_can_restart(zmq_context, transport_config):
    endpoint = unique_endpoint("restart-owners")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)

    gateway.start().result(timeout=1.0)
    client.start().result(timeout=1.0)
    first_session = client.session_id
    client.close(timeout=1.0)
    gateway.close(timeout=1.0)
    assert not client.is_alive
    assert not gateway.is_alive

    gateway.start().result(timeout=1.0)
    client.start().result(timeout=1.0)
    assert client.session_id != first_session
    assert client.ping().result(timeout=1.0).type == "pong"
    client.close(timeout=1.0)
    gateway.close(timeout=1.0)
    assert not client.is_alive
    assert not gateway.is_alive


def test_outbound_queue_overflow_drops_oldest_message_not_the_route(zmq_context):
    endpoint = unique_endpoint("overflow")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-owner")
    config = TransportConfig(event_queue_size=2, request_timeout=1.0)
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=config,
    )
    gateway.start().result(timeout=1.0)
    try:
        route = b"overflow-route"
        state = transport._RouteState(
            session_id="session-1",
            principal_id=principal.principal_id,
            ready=True,
            audio_output=False,
        )
        gateway._routes[route] = state

        def make(message_type):
            return transport._GatewayOutbound(
                message=ProtocolMessage(
                    type=message_type,
                    id=transport._message_id(),
                    timestamp_ns=transport._now_ns(),
                    payload_count=0,
                    body={},
                ),
                payloads=(),
            )

        gateway._enqueue_outbound(route, make("first").message)
        gateway._enqueue_outbound(route, make("second").message)
        gateway._enqueue_outbound(route, make("third").message)

        assert gateway._routes.get(route) is state
        queued = gateway._route_outbound[route]
        assert [item.message.type for item in queued] == ["second", "third"]
    finally:
        gateway.close(timeout=1.0)


def test_permanent_send_error_drops_route_and_warns_about_orphaned_turns(zmq_context, caplog):
    endpoint = unique_endpoint("send-error")
    supervisor = FakeSupervisor()
    principal = PrincipalContext("local-owner")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
    )
    route = b"permanent-error-route"
    gateway._routes[route] = transport._RouteState(
        session_id="session-1",
        principal_id=principal.principal_id,
        ready=True,
        audio_output=False,
    )
    gateway._turn_routes[(principal.principal_id, "turn-orphaned")] = route

    import logging as _logging

    class StubSocket:
        def send_multipart(self, frames, flags=0):
            raise zmq.ZMQError(zmq.EHOSTUNREACH)

    with caplog.at_level(_logging.WARNING, logger="zara.zmq_transport"):
        message = ProtocolMessage(
            type="turn.started",
            id=transport._message_id(),
            timestamp_ns=transport._now_ns(),
            payload_count=0,
            body={},
        )
        sent = gateway._send(StubSocket(), route, message)

    assert sent is False
    assert route not in gateway._routes
    assert route not in gateway._route_outbound
    assert "outbound send failed" in caplog.text
    assert "ZMQError" in caplog.text
    assert "active turn(s)" in caplog.text
    assert "turn-orphaned" in caplog.text
    assert route.decode("ascii") not in caplog.text


def test_heartbeat_defaults_tolerate_loaded_hosts():
    config = TransportConfig()
    assert config.heartbeat_interval_ms >= 10_000
    assert config.heartbeat_timeout_ms >= 30_000


# ---------------------------------------------------------------------------
# Handshake-window submit queue (issue #475): user actions taken between
# start() and hello.ok must be delivered once the handshake completes, not
# lost with ClientNotReady.
# ---------------------------------------------------------------------------


def receive_routed(socket: zmq.Socket, *, timeout_ms: int = 1000):
    poller = zmq.Poller()
    poller.register(socket, zmq.POLLIN)
    assert dict(poller.poll(timeout_ms)).get(socket) == zmq.POLLIN
    frames = socket.recv_multipart()
    return frames[0], decode_message(frames[1:]).message


def test_assistant_thought_is_held_until_turn_accept_and_released_in_fifo_order(
    zmq_context,
    transport_config,
):
    # #659 punch item 9: the turn.accepted barrier holds pre-accept turn
    # events (assistant.thought included) and releases them in FIFO order —
    # pinned here end-to-end instead of resting on construction alone.
    class ThoughtBeforeAcceptSupervisor(FakeSupervisor):
        def submit(self, principal, command):
            if isinstance(command, SubmitTurn):
                self.bus.publish(
                    events.ReasoningDelta(
                        turn_id="turn-canonical",
                        conversation_id=command.conversation_id,
                        text="weighing it",
                    )
                )
                self.bus.publish(
                    events.ResponseText(
                        turn_id="turn-canonical",
                        conversation_id=command.conversation_id,
                        text="done",
                        truncated=False,
                    )
                )
            return super().submit(principal, command)

    endpoint = unique_endpoint("thought-fifo")
    supervisor = ThoughtBeforeAcceptSupervisor()
    principal = PrincipalContext("local-owner")
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=principal,
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    subscription = client.subscribe(maxsize=8)
    client.start().result(timeout=1.0)
    try:
        conversation_id = client.open_conversation("conversation-fifo").result(timeout=1.0)
        receipt = client.submit(
            SubmitTurn(
                request_id="request-thought",
                text="think",
                conversation_id=conversation_id,
            )
        ).result(timeout=1.0)
        assert receipt == CommandReceipt(
            request_id="request-thought", turn_id="turn-canonical"
        )

        first = subscription.get(timeout=1.0)
        second = subscription.get(timeout=1.0)
        assert first.event == events.ReasoningDelta(
            turn_id="turn-canonical",
            conversation_id="conversation-fifo",
            text="weighing it",
        )
        assert second.event == events.ResponseText(
            turn_id="turn-canonical",
            conversation_id="conversation-fifo",
            text="done",
            truncated=False,
        )
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def test_submit_during_handshake_is_delivered_after_ready(zmq_context, transport_config):
    endpoint = unique_endpoint("handshake-queue")
    router = zmq_context.socket(zmq.ROUTER)
    apply_socket_options(router, transport_config, router=True)
    router.bind(endpoint)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    client.start()
    try:
        assert client.state is ZaraClientState.STARTING

        future = client.submit(
            SubmitTurn(
                request_id="queued-submit",
                text="early",
                conversation_id="conversation-a",
            )
        )
        assert not future.done()

        route, hello = receive_routed(router)
        assert hello.type == "hello"
        router.send_multipart(
            [
                route,
                *encode_message(
                    ProtocolMessage(
                        type="hello.ok",
                        id="hello-ok",
                        reply_to=hello.id,
                        session_id="session-1",
                        timestamp_ns=2,
                        payload_count=0,
                        body={
                            "audio_output_format": dict(
                                transport._DEFAULT_AUDIO_OUTPUT_FORMAT
                            )
                        },
                    )
                ),
            ]
        )

        submitted_route, submitted = receive_routed(router)
        assert submitted.type == "turn.submit"
        assert submitted.session_id == "session-1"
        assert submitted.conversation_id == "conversation-a"
        assert submitted.body == {"text": "early", "context_ids": []}
        router.send_multipart(
            [
                submitted_route,
                *encode_message(
                    ProtocolMessage(
                        type="turn.accepted",
                        id="accepted-1",
                        reply_to="queued-submit",
                        session_id="session-1",
                        conversation_id="conversation-a",
                        turn_id="turn-early",
                        timestamp_ns=4,
                        payload_count=0,
                    )
                ),
            ]
        )

        receipt = future.result(timeout=1.0)
        assert receipt == CommandReceipt(request_id="queued-submit", turn_id="turn-early")
        assert client.state is ZaraClientState.READY
    finally:
        client.close(timeout=1.0)
        router.close(0)


def test_queued_submit_and_cancel_replay_in_fifo_order_after_ready(zmq_context, transport_config):
    endpoint = unique_endpoint("handshake-queue-order")
    router = zmq_context.socket(zmq.ROUTER)
    apply_socket_options(router, transport_config, router=True)
    router.bind(endpoint)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=transport_config)
    client.start()
    try:
        submit_future = client.submit(
            SubmitTurn(
                request_id="queued-submit",
                text="early",
                conversation_id="conversation-a",
            )
        )
        cancel_future = client.submit(
            CancelTurn(request_id="queued-cancel", turn_id="turn-early")
        )
        assert not submit_future.done()
        assert not cancel_future.done()

        route, hello = receive_routed(router)
        assert hello.type == "hello"
        router.send_multipart(
            [
                route,
                *encode_message(
                    ProtocolMessage(
                        type="hello.ok",
                        id="hello-ok",
                        reply_to=hello.id,
                        session_id="session-1",
                        timestamp_ns=2,
                        payload_count=0,
                        body={
                            "audio_output_format": dict(
                                transport._DEFAULT_AUDIO_OUTPUT_FORMAT
                            )
                        },
                    )
                ),
            ]
        )

        submitted_route, submitted = receive_routed(router)
        assert submitted.type == "turn.submit"
        assert submitted.body == {"text": "early", "context_ids": []}
        cancelled_route, cancelled = receive_routed(router)
        assert cancelled.type == "turn.cancel"
        assert cancelled.turn_id == "turn-early"

        router.send_multipart(
            [
                submitted_route,
                *encode_message(
                    ProtocolMessage(
                        type="turn.accepted",
                        id="accepted-1",
                        reply_to="queued-submit",
                        session_id="session-1",
                        conversation_id="conversation-a",
                        turn_id="turn-early",
                        timestamp_ns=4,
                        payload_count=0,
                    )
                ),
            ]
        )
        router.send_multipart(
            [
                cancelled_route,
                *encode_message(
                    ProtocolMessage(
                        type="turn.cancel.accepted",
                        id="cancel-ok",
                        reply_to="queued-cancel",
                        session_id="session-1",
                        conversation_id="conversation-a",
                        turn_id="turn-early",
                        timestamp_ns=5,
                        payload_count=0,
                    )
                ),
            ]
        )

        assert submit_future.result(timeout=1.0) == CommandReceipt(
            request_id="queued-submit", turn_id="turn-early"
        )
        assert cancel_future.result(timeout=1.0) == CommandReceipt(
            request_id="queued-cancel", turn_id="turn-early"
        )
    finally:
        client.close(timeout=1.0)
        router.close(0)


def test_submit_during_handshake_fails_typed_when_handshake_expires(zmq_context):
    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        linger_ms=0,
        request_timeout=0.2,
        poll_interval_ms=5,
    )
    endpoint = unique_endpoint("handshake-expiry")
    router = zmq_context.socket(zmq.ROUTER)
    router.setsockopt(zmq.LINGER, 0)
    router.bind(endpoint)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=config)
    client.start()
    try:
        future = client.submit(SubmitTurn(request_id="queued-expiry", text="early"))
        assert not future.done()
        with pytest.raises(ClientNotReady, match="handshake"):
            future.result(timeout=2.0)
        assert client.state is ZaraClientState.FAILED
    finally:
        client.close(timeout=1.0)
        router.close(0)


def test_handshake_queue_overflows_with_backpressure(zmq_context):
    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        linger_ms=0,
        request_timeout=5.0,
        poll_interval_ms=5,
        pending_request_limit=1,
    )
    endpoint = unique_endpoint("handshake-overflow")
    router = zmq_context.socket(zmq.ROUTER)
    router.setsockopt(zmq.LINGER, 0)
    router.bind(endpoint)
    client = ZmqZaraClient(endpoint, context=zmq_context, config=config)
    client.start()
    try:
        queued = client.submit(SubmitTurn(request_id="queued-first", text="one"))
        assert not queued.done()
        with pytest.raises(transport.ClientBackpressureError, match="handshake queue"):
            client.submit(SubmitTurn(request_id="queued-second", text="two"))
        assert client.state is ZaraClientState.STARTING
    finally:
        client.close(timeout=1.0)
        router.close(0)


# ---------------------------------------------------------------------------
# ZARA/1 protocol version 2 negotiation: turn-event wait budgets.
#
# Backwards compatibility contract:
#   - a v1-only client gets hello.ok version=1 with no extension fields;
#   - the turn_event_wait_ms extension only appears when version 2 is
#     negotiated, so strict old clients never observe unknown keys;
#   - invalid client offers are ignored, never fatal.
# ---------------------------------------------------------------------------


def _negotiate_hello(zmq_context, transport_config, versions, wait_ms=None):
    endpoint = unique_endpoint("gateway-negotiate")
    supervisor = FakeSupervisor()
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=transport_config,
    )
    gateway.start().result(timeout=1.0)
    dealer = zmq_context.socket(zmq.DEALER)
    try:
        dealer.setsockopt(zmq.IDENTITY, f"route-{versions}".encode())
        apply_socket_options(dealer, transport_config, router=False)
        dealer.connect(endpoint)
        body: dict = {"versions": list(versions)}
        if wait_ms is not None:
            body["turn_event_wait_ms"] = wait_ms
        dealer.send_multipart(
            encode_message(
                ProtocolMessage(
                    type="hello",
                    id="hello-negotiate",
                    timestamp_ns=1,
                    payload_count=0,
                    body=body,
                )
            )
        )
        return receive_message(dealer)
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_hello_negotiates_version_two_and_echoes_turn_event_wait(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2], wait_ms=45_000)
    assert reply.type == "hello.ok"
    assert reply.body["version"] == 2
    assert reply.body["turn_event_wait_ms"] == 45_000


def test_hello_negotiates_version_three_with_turn_event_wait(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2, 3], wait_ms=45_000)
    assert reply.type == "hello.ok"
    assert reply.body["version"] == 3
    assert reply.body["turn_event_wait_ms"] == 45_000


def test_hello_negotiates_version_four(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2, 3, 4])
    assert reply.type == "hello.ok"
    assert reply.body["version"] == 4
    assert "turn_event_wait_ms" not in reply.body


def test_hello_version_two_without_offer_omits_the_extension(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2])
    assert reply.type == "hello.ok"
    assert reply.body["version"] == 2
    assert "turn_event_wait_ms" not in reply.body


def test_hello_clamps_excessive_turn_event_wait(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2], wait_ms=10**9)
    assert reply.body["version"] == 2
    assert reply.body["turn_event_wait_ms"] == transport.MAX_TURN_EVENT_WAIT_MS


def test_hello_ignores_invalid_turn_event_wait(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1, 2], wait_ms="soon")
    assert reply.body["version"] == 2
    assert "turn_event_wait_ms" not in reply.body


def test_hello_version_one_stays_free_of_extension_fields(zmq_context, transport_config):
    reply = _negotiate_hello(zmq_context, transport_config, [1])
    assert reply.type == "hello.ok"
    assert reply.body["version"] == 1
    assert "turn_event_wait_ms" not in reply.body
