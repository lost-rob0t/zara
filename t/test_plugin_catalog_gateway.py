"""Gateway authorization for the daemon-backed desktop plugin catalog (#530).

The desktop Plugins page queries the runtime catalog through ZARA/1
``plugin.catalog`` when no embedded host seam exists. The secure gateway must
classify that read-only projection request under an enrolled desktop
principal's existing capabilities instead of denying it as an unknown message
type, while still denying unenrolled keys and principals that lack the
capability.
"""

from __future__ import annotations

import concurrent.futures
import socket as net_socket

import pytest
import zmq

from zara.protocol import ProtocolMessage, decode_message, encode_message
from zara.runtime import bridge
from zara.runtime.commands import CommandReceipt, PluginCatalogReceipt, RequestPluginCatalog
from zara.security import (
    Capability,
    SecurityAuditLog,
    SecurityLimits,
    SecurityRegistry,
)
from zara.security_gateway import SecureZaraZmqGateway
from zara.security_transport import (
    CurveClientConfig,
    CurveServerConfig,
    configure_curve_client_socket,
)
from zara.server import PrincipalContext, ServerState
from zara.zmq_transport import TransportConfig, apply_socket_options

DESKTOP_CAPABILITIES = {
    Capability.RUNTIME_STATUS,
    Capability.SESSION_BASIC,
    Capability.TOOL_APPROVE,
    Capability.TURN_CANCEL,
    Capability.TURN_SUBMIT,
}


class CatalogSupervisor:
    def __init__(self, receipt: CommandReceipt) -> None:
        self.state = ServerState.READY
        self.commands: list[tuple[PrincipalContext, object]] = []
        self.bus = bridge.RuntimeEventBus()
        self._receipt = receipt

    def submit(self, principal, command):
        self.commands.append((principal, command))
        future = concurrent.futures.Future()
        future.set_result(self._receipt)
        return future

    def subscribe(self, principal, *, maxsize=0):
        return self.bus.subscribe(maxsize=maxsize)


def plugin_catalog_request(request_id: str, session_id: str) -> ProtocolMessage:
    return ProtocolMessage(
        type="plugin.catalog",
        id=request_id,
        session_id=session_id,
        timestamp_ns=2,
        payload_count=0,
        body={},
    )


def catalog_denial_body() -> dict[str, object]:
    return {
        "code": "authorization_denied",
        "message": "request is not authorized",
        "retryable": False,
    }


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
        poll_interval_ms=5,
        event_queue_size=8,
        pending_request_limit=8,
    )


def keypair() -> tuple[str, str]:
    public, secret = zmq.curve_keypair()
    return public.decode("ascii"), secret.decode("ascii")


def tcp_endpoint() -> str:
    with net_socket.socket(net_socket.AF_INET, net_socket.SOCK_STREAM) as probe:
        probe.bind(("127.0.0.1", 0))
        port = probe.getsockname()[1]
    return f"tcp://127.0.0.1:{port}"


def receive_message(socket: zmq.Socket, *, timeout_ms: int = 1500) -> ProtocolMessage:
    poller = zmq.Poller()
    poller.register(socket, zmq.POLLIN)
    assert dict(poller.poll(timeout_ms)).get(socket) == zmq.POLLIN
    return decode_message(socket.recv_multipart()).message


def secure_dealer(
    context: zmq.Context,
    endpoint: str,
    transport_config: TransportConfig,
    *,
    client_public: str,
    client_secret: str,
    server_public: str,
) -> zmq.Socket:
    dealer = context.socket(zmq.DEALER)
    apply_socket_options(dealer, transport_config, router=False)
    configure_curve_client_socket(
        dealer,
        CurveClientConfig(
            public_key=client_public,
            secret_key=client_secret,
            server_public_key=server_public,
        ),
    )
    dealer.connect(endpoint)
    return dealer


def make_secure_gateway(
    context: zmq.Context,
    endpoint: str,
    transport_config: TransportConfig,
    *,
    supervisor,
    registry: SecurityRegistry,
    server_public: str,
    server_secret: str,
) -> SecureZaraZmqGateway:
    return SecureZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        context=context,
        config=transport_config,
        security_registry=registry,
        curve_server=CurveServerConfig(
            public_key=server_public,
            secret_key=server_secret,
            zap_domain="zara",
        ),
        security_limits=SecurityLimits(),
        audit_log=SecurityAuditLog(),
    )


def connect_client(
    zmq_context,
    transport_config,
    *,
    capabilities: set[Capability],
    supervisor,
    principal_name: str = "user:desktop",
    device_id: str = "desktop-workstation",
    enroll: bool = True,
) -> tuple[SecureZaraZmqGateway, zmq.Socket, ProtocolMessage | None]:
    endpoint = tcp_endpoint()
    server_public, server_secret = keypair()
    client_public, client_secret = keypair()
    registry = SecurityRegistry()
    if enroll:
        registry.enroll(
            client_public,
            principal=PrincipalContext(principal_name, kind="authenticated"),
            device_id=device_id,
            capabilities=capabilities,
        )
    gateway = make_secure_gateway(
        zmq_context,
        endpoint,
        transport_config,
        supervisor=supervisor,
        registry=registry,
        server_public=server_public,
        server_secret=server_secret,
    )
    gateway.start().result(timeout=1.0)
    dealer = secure_dealer(
        zmq_context,
        endpoint,
        transport_config,
        client_public=client_public,
        client_secret=client_secret,
        server_public=server_public,
    )
    try:
        dealer.send_multipart(
            encode_message(
                ProtocolMessage(
                    type="hello",
                    id=f"hello-{device_id}",
                    timestamp_ns=1,
                    payload_count=0,
                    body={"versions": [1]},
                )
            )
        )
        poller = zmq.Poller()
        poller.register(dealer, zmq.POLLIN)
        if dict(poller.poll(1500)).get(dealer) != zmq.POLLIN:
            return gateway, dealer, None
        return gateway, dealer, decode_message(dealer.recv_multipart()).message
    except BaseException:
        dealer.close(0)
        gateway.close(timeout=1.0)
        raise


def expect_silence(dealer: zmq.Socket, *, timeout_ms: int = 700) -> None:
    poller = zmq.Poller()
    poller.register(dealer, zmq.POLLIN)
    assert dict(poller.poll(timeout_ms)).get(dealer) != zmq.POLLIN


def test_capability_table_classifies_plugin_catalog_as_session_basic():
    assert (
        SecureZaraZmqGateway._capability_for("plugin.catalog") is Capability.SESSION_BASIC
    )


def test_runtime_dispatch_whitelist_has_capability_mappings():
    from zara.security import AuthorizationDenied
    from zara.zmq_transport import RUNTIME_REQUEST_TYPES

    assert "plugin.catalog" in RUNTIME_REQUEST_TYPES
    for message_type in RUNTIME_REQUEST_TYPES:
        try:
            SecureZaraZmqGateway._capability_for(message_type)
        except AuthorizationDenied as error:
            raise AssertionError(
                f"message type {message_type!r} is dispatched through "
                "_dispatch_runtime but has no gateway capability mapping"
            ) from error


def test_plugin_catalog_reaches_runtime_for_enrolled_desktop_principal(
    zmq_context,
    transport_config,
):
    supervisor = CatalogSupervisor(
        PluginCatalogReceipt(request_id="catalog-1", detail="0 plugins")
    )
    gateway, dealer, hello = connect_client(
        zmq_context,
        transport_config,
        capabilities=DESKTOP_CAPABILITIES,
        supervisor=supervisor,
    )
    try:
        assert hello.type == "hello.ok"
        dealer.send_multipart(
            encode_message(plugin_catalog_request("catalog-1", hello.session_id))
        )
        completed = receive_message(dealer)
        assert completed.type == "plugin.catalog.completed"
        assert completed.reply_to == "catalog-1"
        assert completed.body == {"entries": [], "truncated": False}
        assert supervisor.commands == [
            (
                PrincipalContext("user:desktop", kind="authenticated"),
                RequestPluginCatalog(request_id="catalog-1"),
            )
        ]
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_plugin_catalog_completed_carries_redacted_catalog_receipt(
    zmq_context,
    transport_config,
):
    from zara.plugins.catalog import PluginCatalogEntry, PluginCatalogHealth

    receipt = PluginCatalogReceipt(
        request_id="catalog-2",
        detail="1 plugins",
        entries=(
            PluginCatalogEntry(
                name="zara-aidot",
                version="1.2.3",
                plugin_type="service",
                source="user",
                health=PluginCatalogHealth.READY,
                enabled=True,
                capabilities=("tools",),
                composable_capabilities=("memory.read",),
                config_key="[plugins.zara-aidot]",
                diagnostic="",
            ),
        ),
        truncated=False,
    )
    supervisor = CatalogSupervisor(receipt)
    gateway, dealer, hello = connect_client(
        zmq_context,
        transport_config,
        capabilities=DESKTOP_CAPABILITIES,
        supervisor=supervisor,
    )
    try:
        assert hello.type == "hello.ok"
        dealer.send_multipart(
            encode_message(plugin_catalog_request("catalog-2", hello.session_id))
        )
        completed = receive_message(dealer)
        assert completed.type == "plugin.catalog.completed"
        entries = completed.body["entries"]
        assert len(entries) == 1
        assert entries[0]["name"] == "zara-aidot"
        assert entries[0]["health"] == "ready"
        assert completed.body["truncated"] is False
        assert "token" not in completed.body
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_plugin_catalog_still_denied_for_unenrolled_key(
    zmq_context,
    transport_config,
):
    supervisor = CatalogSupervisor(
        CommandReceipt(request_id="catalog-3", turn_id="turn-catalog")
    )
    gateway, dealer, hello = connect_client(
        zmq_context,
        transport_config,
        capabilities=DESKTOP_CAPABILITIES,
        supervisor=supervisor,
        enroll=False,
        device_id="stranger-device",
    )
    try:
        assert hello is None
        expect_silence(dealer)
        assert supervisor.commands == []
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_plugin_catalog_still_denied_without_session_basic(
    zmq_context,
    transport_config,
):
    supervisor = CatalogSupervisor(
        CommandReceipt(request_id="catalog-4", turn_id="turn-catalog")
    )
    gateway, dealer, hello = connect_client(
        zmq_context,
        transport_config,
        capabilities={Capability.RUNTIME_STATUS},
        supervisor=supervisor,
        principal_name="user:restricted",
        device_id="restricted-pad",
    )
    try:
        assert hello is not None and hello.type == "protocol.error"
        assert hello.body == catalog_denial_body()
        dealer.send_multipart(
            encode_message(plugin_catalog_request("catalog-4", "never-opened"))
        )
        denied = receive_message(dealer)
        assert denied.type == "protocol.error"
        assert denied.body == catalog_denial_body()
        assert supervisor.commands == []
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)
