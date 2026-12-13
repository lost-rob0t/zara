"""RED-first contract for remote chat visibility (issue #569).

Chat records live on a file-backed seam addressed per principal/device, the
ZARA/1 protocol gains list/read of a connected peer's chats, and the desktop
gets a browsing surface. Additive to the SQLite ConversationStore, never a
replacement.
"""

from __future__ import annotations

import json
import os
import stat
from pathlib import Path

import pytest

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")


from zara.chat_records import (
    ChatMessage,
    ChatRecord,
    ChatRecordError,
    ChatRecordStore,
    ChatSummary,
    project_conversation,
)
from zara.desktop.conversation.service import ConversationService
from zara.desktop.conversation.store import ConversationStore
from zara.protocol import ProtocolMessage, encode_message
from zara.protocol_runtime import (
    RuntimeCodecError,
    chat_list_body,
    chat_list_from_wire,
    chat_record_body,
    chat_record_from_wire,
    command_from_message,
)
from zara.runtime.commands import (
    ChatListReceipt,
    ChatRecordReceipt,
    ListPeerChats,
    ReadPeerChat,
)
from zara.security import Capability


def record(
    conversation_id: str = "conv-1",
    principal_id: str = "user:alice",
    device_id: str = "phone",
    updated_at: str = "2026-12-12T10:00:00+00:00",
    messages: int = 2,
) -> ChatRecord:
    return ChatRecord(
        conversation_id=conversation_id,
        title=f"Chat {conversation_id}",
        principal_id=principal_id,
        device_id=device_id,
        started_at="2026-12-12T09:00:00+00:00",
        updated_at=updated_at,
        messages=tuple(
            ChatMessage(
                role="user" if index % 2 == 0 else "assistant",
                text=f"message {index}",
                timestamp="2026-12-12T09:00:00+00:00",
            )
            for index in range(messages)
        ),
    )


# --- file-backed record seam -------------------------------------------------


def test_chat_record_round_trip_is_lossless(tmp_path: Path):
    store = ChatRecordStore(tmp_path)
    store.save(record())

    loaded = store.read("conv-1", principal_id="user:alice")

    assert loaded == record()


def test_chat_records_are_addressed_per_principal(tmp_path: Path):
    store = ChatRecordStore(tmp_path)
    store.save(record(conversation_id="conv-1", principal_id="user:alice"))
    store.save(record(conversation_id="conv-1", principal_id="user:bob"))

    alice = store.read("conv-1", principal_id="user:alice")
    bob = store.read("conv-1", principal_id="user:bob")

    assert alice is not None and bob is not None
    assert alice.principal_id == "user:alice"
    assert bob.principal_id == "user:bob"
    assert [item.principal_id for item in store.list_chats("user:alice")] == [
        "user:alice"
    ]
    assert [item.principal_id for item in store.list_chats("user:bob")] == [
        "user:bob"
    ]


def test_chat_records_filter_by_device(tmp_path: Path):
    store = ChatRecordStore(tmp_path)
    store.save(record(conversation_id="phone-chat", device_id="phone"))
    store.save(record(conversation_id="wear-chat", device_id="wear"))

    phone = store.list_chats("user:alice", device_id="phone")
    wear = store.list_chats("user:alice", device_id="wear")

    assert [item.conversation_id for item in phone] == ["phone-chat"]
    assert [item.conversation_id for item in wear] == ["wear-chat"]


def test_chat_record_listing_is_bounded_and_newest_first(tmp_path: Path):
    store = ChatRecordStore(tmp_path)
    for index in range(5):
        store.save(
            record(
                conversation_id=f"conv-{index}",
                updated_at=f"2026-12-12T0{index}:00:00+00:00",
            )
        )

    listed = store.list_chats("user:alice", limit=3)

    assert [item.conversation_id for item in listed] == [
        "conv-4",
        "conv-3",
        "conv-2",
    ]


def test_corrupt_chat_record_degrades_listing_but_fails_read_loudly(
    tmp_path: Path, caplog
):
    store = ChatRecordStore(tmp_path)
    store.save(record(conversation_id="good"))
    principal_dir = next(
        child for child in tmp_path.iterdir() if child.is_dir()
    )
    corrupt = principal_dir / "corrupt-conv.json"
    corrupt.write_text("{not json", encoding="utf-8")

    listed = store.list_chats("user:alice")
    assert [item.conversation_id for item in listed] == ["good"]

    with pytest.raises(ChatRecordError):
        store.read("corrupt-conv", principal_id="user:alice")


def test_missing_chat_record_reads_as_none(tmp_path: Path):
    store = ChatRecordStore(tmp_path)

    assert store.read("absent", principal_id="user:alice") is None


def test_chat_record_files_are_private(tmp_path: Path):
    store = ChatRecordStore(tmp_path)

    store.save(record())

    principal_dir = next(
        child for child in tmp_path.iterdir() if child.is_dir()
    )
    assert stat.S_IMODE(principal_dir.stat().st_mode) & 0o077 == 0
    chat_file = next(principal_dir.glob("conv-1.json"))
    assert stat.S_IMODE(chat_file.stat().st_mode) & 0o077 == 0


def test_chat_record_rejects_unbounded_content():
    with pytest.raises(ValueError, match="bounded length"):
        ChatMessage(role="user", text="x" * 10000, timestamp="t")
    with pytest.raises(ValueError, match="bounded message count"):
        ChatRecord(
            conversation_id="conv-overflow",
            title="Overflow",
            principal_id="user:alice",
            device_id="phone",
            started_at="2026-12-12T09:00:00+00:00",
            updated_at="2026-12-12T10:00:00+00:00",
            messages=tuple(
                ChatMessage(role="user", text="ok", timestamp="t")
                for _ in range(501)
            ),
        )


def test_project_conversation_seeds_the_seam_from_the_conversation_store(
    tmp_path: Path,
):
    service = ConversationService(
        ConversationStore(principal=None, db=_sqlite(tmp_path))
    )
    state = service.create_conversation("Synced chat")
    service.add_user_message(state.conversation.id, "hello there", request_id="r1")

    seeded = project_conversation(
        service.store, state.conversation.id, device_id="desktop"
    )

    assert seeded.title == "Synced chat"
    assert seeded.device_id == "desktop"
    assert [message.text for message in seeded.messages] == ["hello there"]

    seam = ChatRecordStore(tmp_path / "seam")
    seam.save(seeded)
    assert seam.read(seeded.conversation_id, principal_id=seeded.principal_id) is not None


def _sqlite(tmp_path: Path):
    from zara.database import DatabaseManager

    return DatabaseManager(tmp_path / "conversations.db")


# --- ZARA/1 protocol surface -------------------------------------------------


def chats_message(message_type, body=None):
    return ProtocolMessage(
        type=message_type,
        id="req-chats",
        session_id="session-1",
        timestamp_ns=1_000,
        payload_count=0,
        body=body,
    )


def chat_summary_entry():
    return {
        "conversation_id": "conv-1",
        "title": "Chat conv-1",
        "principal_id": "user:alice",
        "device_id": "phone",
        "started_at": "2026-12-12T09:00:00+00:00",
        "updated_at": "2026-12-12T10:00:00+00:00",
        "message_count": 2,
    }


def chat_entry(messages=None):
    entries = [chat_message_entry()] if messages is None else messages
    return {
        **chat_summary_entry(),
        "message_count": len(entries),
        "messages": entries,
    }


def chat_message_entry():
    return {
        "role": "user",
        "text": "message 0",
        "timestamp": "2026-12-12T09:00:00+00:00",
    }


def test_chats_wire_messages_round_trip_through_the_codec():
    list_request = chats_message("chats.list", body={})
    assert command_from_message(list_request) == ListPeerChats(
        request_id="req-chats"
    )
    encode_message(list_request)

    read_request = chats_message("chats.read", body={"conversation_id": "conv-1"})
    assert command_from_message(read_request) == ReadPeerChat(
        request_id="req-chats", conversation_id="conv-1"
    )
    encode_message(read_request)

    list_completed = ProtocolMessage(
        type="chats.list.completed",
        id="resp-1",
        reply_to="req-chats",
        session_id="session-1",
        timestamp_ns=2_000,
        payload_count=0,
        body={"chats": [chat_summary_entry()], "truncated": False},
    )
    encode_message(list_completed)
    summaries = chat_list_from_wire(list_completed.body)
    assert summaries[0].conversation_id == "conv-1"
    assert summaries[0].device_id == "phone"

    read_completed = ProtocolMessage(
        type="chats.read.completed",
        id="resp-2",
        reply_to="req-chats",
        session_id="session-1",
        timestamp_ns=2_000,
        payload_count=0,
        body={"chat": chat_entry()},
    )
    encode_message(read_completed)
    decoded = chat_record_from_wire(read_completed.body)
    assert decoded.conversation_id == "conv-1"
    assert decoded.messages[0].role == "user"
    assert decoded.messages[0].text == "message 0"


@pytest.mark.parametrize(
    "message_type,body",
    [
        ("chats.list", {"limit": "many"}),
        ("chats.read", {}),
        ("chats.read", {"conversation_id": ""}),
        ("chats.read", {"conversation_id": "conv-1", "extra": 1}),
        ("chats.list.completed", {"chats": []}),
        (
            "chats.read.completed",
            {"chat": {"conversation_id": "conv-1", "messages": []}},
        ),
    ],
)
def test_chats_wire_rejects_ambiguous_bodies(message_type, body):
    is_response = message_type.endswith(".completed")
    message = ProtocolMessage(
        type=message_type,
        id="resp-1",
        reply_to="req-chats" if is_response else None,
        session_id="session-1",
        timestamp_ns=1_000,
        payload_count=0,
        body=body,
    )
    with pytest.raises(Exception):
        encode_message(message)


def test_chats_receipts_encode_to_bounded_wire_bodies():
    summary = ChatSummary(
        conversation_id="conv-1",
        title="Chat conv-1",
        principal_id="user:alice",
        device_id="phone",
        started_at="2026-12-12T09:00:00+00:00",
        updated_at="2026-12-12T10:00:00+00:00",
        message_count=2,
    )
    body = chat_list_body(
        ChatListReceipt(request_id="req-chats", chats=(summary,), truncated=True)
    )
    assert body == {"chats": [chat_summary_entry()], "truncated": True}

    chat_record = ChatRecord(
        conversation_id="conv-1",
        title="Chat conv-1",
        principal_id="user:alice",
        device_id="phone",
        started_at="2026-12-12T09:00:00+00:00",
        updated_at="2026-12-12T10:00:00+00:00",
        messages=(ChatMessage(role="user", text="message 0", timestamp="2026-12-12T09:00:00+00:00"),),
    )
    record_body = chat_record_body(
        ChatRecordReceipt(request_id="req-chats", record=chat_record)
    )
    assert record_body == {"chat": chat_entry()}

def test_chats_commands_reject_unbounded_conversation_ids():
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            chats_message("chats.read", body={"conversation_id": "x" * 200})
        )


# --- runtime host serving ----------------------------------------------------


def test_runtime_host_lists_and_reads_chats_from_the_seam(tmp_path: Path):
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    store = ChatRecordStore(tmp_path)
    store.save(record())
    host = RuntimeHost(_stub_backend(), chat_records=store)

    try:
        host.start().result(timeout=5.0)
        assert host.state is RuntimeHostState.RUNNING

        listing = host.submit(ListPeerChats(request_id="r-list")).result(timeout=5.0)
        assert isinstance(listing, ChatListReceipt)
        assert listing.truncated is False
        assert [item.conversation_id for item in listing.chats] == ["conv-1"]
        assert listing.chats[0].device_id == "phone"

        reading = host.submit(
            ReadPeerChat(request_id="r-read", conversation_id="conv-1")
        ).result(timeout=5.0)
        assert isinstance(reading, ChatRecordReceipt)
        assert reading.record.conversation_id == "conv-1"
        assert [message.text for message in reading.record.messages] == [
            "message 0",
            "message 1",
        ]
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
            host.shutdown("test cleanup").result(timeout=5.0)
        host.join(timeout=5.0)


def test_runtime_host_without_chat_records_refuses_loudly():
    from zara.runtime.backend import UnsupportedRuntimeCommand
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    host = RuntimeHost(_stub_backend())
    try:
        host.start().result(timeout=5.0)
        for command in (
            ListPeerChats(request_id="r-list"),
            ReadPeerChat(request_id="r-read", conversation_id="conv-1"),
        ):
            with pytest.raises(
                UnsupportedRuntimeCommand, match="chat records are unavailable"
            ):
                host.submit(command).result(timeout=5.0)
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
            host.shutdown("test cleanup").result(timeout=5.0)
        host.join(timeout=5.0)


def _stub_backend():
    from zara.runtime.backend import RuntimeBackend

    class Backend(RuntimeBackend):
        pass

    return Backend


# --- security authorization --------------------------------------------------


def test_chats_messages_require_memory_read_capability():
    from zara.security_gateway import SecureZaraZmqGateway

    assert (
        SecureZaraZmqGateway._capability_for("chats.list") is Capability.MEMORY_READ
    )
    assert (
        SecureZaraZmqGateway._capability_for("chats.read") is Capability.MEMORY_READ
    )


# --- gateway/client round trip ----------------------------------------------


class ChatSupervisor:
    def __init__(self, store: ChatRecordStore, conversations=None) -> None:
        self.store = store
        self.conversations = conversations
        self.commands = []

    def submit(self, principal, command):
        import concurrent.futures

        from zara.runtime.host import RuntimeHost

        self.commands.append((principal, command))
        host = RuntimeHost(
            _stub_backend(), chat_records=self.store, conversations=self.conversations
        )
        if isinstance(command, ListPeerChats):
            receipt = host._chat_list_receipt(command)
        elif isinstance(command, ReadPeerChat):
            receipt = host._chat_record_receipt(command)
        else:
            raise AssertionError(f"unexpected command: {command!r}")
        future = concurrent.futures.Future()
        future.set_result(receipt)
        return future

    def subscribe(self, principal, *, maxsize=0):
        from zara.runtime import bridge

        return bridge.RuntimeEventBus().subscribe(maxsize=maxsize)


def test_client_lists_and_reads_peer_chats_through_the_gateway(tmp_path: Path):
    import time

    import zmq

    from zara.client import ZaraClientState
    from zara.server import PrincipalContext
    from zara.zmq_transport import TransportConfig, ZaraZmqGateway, ZmqZaraClient

    store = ChatRecordStore(tmp_path)
    store.save(record())
    supervisor = ChatSupervisor(store)

    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
    )
    endpoint = f"inproc://chats-{time.time_ns()}"
    context = zmq.Context()
    try:
        gateway = ZaraZmqGateway(
            endpoint,
            supervisor=supervisor,
            principal=PrincipalContext("local-owner"),
            context=context,
            config=config,
        )
        gateway.start().result(timeout=1.0)
        client = ZmqZaraClient(endpoint, context=context, config=config)
        client.start().result(timeout=1.0)
        assert client.state is ZaraClientState.READY

        listing = client.submit(
            ListPeerChats(request_id="request-list")
        ).result(timeout=1.0)
        assert [item.conversation_id for item in listing.chats] == ["conv-1"]

        reading = client.submit(
            ReadPeerChat(request_id="request-read", conversation_id="conv-1")
        ).result(timeout=1.0)
        assert reading.record.principal_id == "user:alice"
        assert reading.record.messages[0].text == "message 0"

        client.close(timeout=1.0)
        gateway.close(timeout=1.0)
    finally:
        context.term()


def test_scoped_listing_enforces_per_record_ownership(tmp_path: Path):
    store = ChatRecordStore(tmp_path)
    store.save(record(conversation_id="conv-alice"))
    alice_dir = next(child for child in tmp_path.iterdir() if child.is_dir())
    planted = {
        "conversation_id": "conv-planted",
        "title": "Planted foreign chat",
        "principal_id": "user:bob",
        "device_id": "phone",
        "started_at": "2026-12-12T09:00:00+00:00",
        "updated_at": "2026-12-12T11:00:00+00:00",
        "messages": [
            {"role": "user", "text": "foreign", "timestamp": "2026-12-12T11:00:00+00:00"}
        ],
    }
    (alice_dir / "conv-planted.json").write_text(json.dumps(planted), encoding="utf-8")

    listed = store.list_chats("user:alice")

    assert [item.conversation_id for item in listed] == ["conv-alice"]
    with pytest.raises(ChatRecordError):
        store.read("conv-planted", principal_id="user:alice")

    unscoped = store.list_chats()

    assert [item.conversation_id for item in unscoped] == ["conv-alice"]


def test_security_gateway_denies_chats_without_memory_read_capability(tmp_path: Path):
    import socket as net_socket
    import time

    import zmq

    from zara.security import SecurityLimits, SecurityRegistry
    from zara.security_gateway import SecureZaraZmqGateway
    from zara.security_transport import (
        CurveClientConfig,
        CurveServerConfig,
        configure_curve_client_socket,
    )
    from zara.server import PrincipalContext
    from zara.zmq_transport import TransportConfig, apply_socket_options

    def keypair() -> tuple[str, str]:
        public, secret = zmq.curve_keypair()
        return public.decode("ascii"), secret.decode("ascii")

    def tcp_endpoint() -> str:
        with net_socket.socket(net_socket.AF_INET, net_socket.SOCK_STREAM) as probe:
            probe.bind(("127.0.0.1", 0))
            return f"tcp://127.0.0.1:{probe.getsockname()[1]}"

    def receive(socket: zmq.Socket) -> ProtocolMessage:
        poller = zmq.Poller()
        poller.register(socket, zmq.POLLIN)
        assert dict(poller.poll(1500)).get(socket) == zmq.POLLIN
        from zara.protocol import decode_message

        return decode_message(socket.recv_multipart()).message

    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
    )
    store = ChatRecordStore(tmp_path)
    store.save(record())
    supervisor = ChatSupervisor(store)
    context = zmq.Context()
    try:
        for granted, expect_dispatch in (
            (frozenset({Capability.SESSION_BASIC}), False),
            (frozenset({Capability.SESSION_BASIC, Capability.MEMORY_READ}), True),
        ):
            server_public, server_secret = keypair()
            client_public, client_secret = keypair()
            principal = PrincipalContext("user:alice", kind="authenticated")
            registry = SecurityRegistry()
            registry.enroll(
                client_public,
                principal=principal,
                device_id="alice-phone",
                capabilities=granted,
            )
            endpoint = tcp_endpoint()
            gateway = SecureZaraZmqGateway(
                endpoint,
                supervisor=supervisor,
                context=context,
                config=config,
                security_registry=registry,
                curve_server=CurveServerConfig(
                    public_key=server_public,
                    secret_key=server_secret,
                    zap_domain="zara",
                ),
                security_limits=SecurityLimits(),
            )
            gateway.start().result(timeout=1.0)
            dealer = context.socket(zmq.DEALER)
            apply_socket_options(dealer, config, router=False)
            configure_curve_client_socket(
                dealer,
                CurveClientConfig(
                    public_key=client_public,
                    secret_key=client_secret,
                    server_public_key=server_public,
                ),
            )
            dealer.connect(endpoint)
            try:
                dealer.send_multipart(
                    encode_message(
                        ProtocolMessage(
                            type="hello",
                            id="hello-chats",
                            timestamp_ns=1,
                            payload_count=0,
                            body={"versions": [1]},
                        )
                    )
                )
                hello = receive(dealer)
                assert hello.type == "hello.ok"

                dealer.send_multipart(
                    encode_message(
                        ProtocolMessage(
                            type="chats.list",
                            id="chats-list-request",
                            session_id=hello.session_id,
                            timestamp_ns=2,
                            payload_count=0,
                            body={},
                        )
                    )
                )
                response = receive(dealer)
                if expect_dispatch:
                    assert response.type == "chats.list.completed"
                    chats_commands = [
                        command
                        for _, command in supervisor.commands
                        if isinstance(command, ListPeerChats)
                    ]
                    assert len(chats_commands) == 1
                else:
                    assert response.type == "protocol.error"
                    assert response.body == {
                        "code": "authorization_denied",
                        "message": "request is not authorized",
                        "retryable": False,
                    }
                    assert supervisor.commands == []

                    dealer.send_multipart(
                        encode_message(
                            ProtocolMessage(
                                type="chats.read",
                                id="chats-read-request",
                                session_id=hello.session_id,
                                timestamp_ns=3,
                                payload_count=0,
                                body={"conversation_id": "conv-1"},
                            )
                        )
                    )
                    read_response = receive(dealer)
                    assert read_response.type == "protocol.error"
                    assert read_response.body["code"] == "authorization_denied"
                    assert supervisor.commands == []
            finally:
                dealer.close(0)
                gateway.close(timeout=1.0)
    finally:
        context.term()


# --- desktop browsing surface ------------------------------------------------


def test_remote_chats_dialog_lists_and_reads_peer_chats():
    from PySide6.QtWidgets import QApplication, QListWidget

    from zara.desktop.windows.remote_chats import RemoteChatsDialog

    app = QApplication.instance() or QApplication([])
    summary = ChatSummary(
        conversation_id="conv-1",
        title="Phone chat",
        principal_id="user:alice",
        device_id="phone",
        started_at="2026-12-12T09:00:00+00:00",
        updated_at="2026-12-12T10:00:00+00:00",
        message_count=2,
    )
    chat_record = record(conversation_id="conv-1")
    listing = ChatListReceipt(request_id="r", chats=(summary,), truncated=False)

    dialog = RemoteChatsDialog(
        chat_list_provider=lambda: listing,
        chat_read_provider=lambda conversation_id: ChatRecordReceipt(
            request_id="r", record=chat_record
        ),
    )
    dialog.refresh()

    list_widget = dialog.findChild(QListWidget)
    assert list_widget is not None
    assert "Phone chat" in list_widget.item(0).text()
    assert "phone" in list_widget.item(0).text()

    list_widget.setCurrentRow(0)
    rendered = dialog.messages_view.toPlainText()
    assert "message 0" in rendered
    assert "user:" in rendered or "user" in rendered
    dialog.close()


def test_remote_chats_dialog_surfaces_provider_failures():
    from PySide6.QtWidgets import QApplication, QLabel

    from zara.desktop.windows.remote_chats import RemoteChatsDialog

    app = QApplication.instance() or QApplication([])

    def broken_provider():
        raise TimeoutError("peer did not answer")

    dialog = RemoteChatsDialog(
        chat_list_provider=broken_provider,
        chat_read_provider=lambda conversation_id: pytest.fail(
            "read must not run when listing fails"
        ),
    )
    dialog.refresh()

    status = dialog.findChild(QLabel)
    assert status is not None
    assert "peer did not answer" in status.text()
    dialog.close()


# --- live population (slice 44) ----------------------------------------------


def _conversation_db(tmp_path: Path):
    from zara.database import DatabaseManager

    return DatabaseManager(tmp_path / "conversations.db")


def _stop_host(host) -> None:
    from zara.runtime.host import RuntimeHostState

    if host.state not in {
        RuntimeHostState.NEW,
        RuntimeHostState.STOPPED,
        RuntimeHostState.FAILED,
    }:
        # Cleanup-only budget: on the 2-GiB Forgejo runners this shutdown
        # raced past 5s under load (CI runs 17791 + rerun, issue #383 slow
        # runner class) while every assertion had already passed. 30s stays
        # bounded and generous; RuntimeHost shutdown semantics untouched.
        host.shutdown("test cleanup").result(timeout=30.0)
    host.join(timeout=30.0)


def test_in_process_host_serves_live_conversations_after_exchange(tmp_path: Path):
    from zara.runtime.host import RuntimeHost

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    store.bind_chat_records(seam)
    service = ConversationService(store)
    state = service.create_conversation("Synced live chat")
    service.add_user_message(state.conversation.id, "first live message", request_id="r1")
    service.add_user_message(state.conversation.id, "second live message", request_id="r2")

    host = RuntimeHost(_stub_backend(), chat_records=seam, conversations=store)
    try:
        host.start().result(timeout=5.0)
        listing = host.submit(ListPeerChats(request_id="live-list")).result(timeout=5.0)
        assert [chat.title for chat in listing.chats] == ["Synced live chat"]
        assert listing.chats[0].message_count == 2
        assert listing.chats[0].device_id == seam.device_id

        reading = host.submit(
            ReadPeerChat(request_id="live-read", conversation_id=state.conversation.id)
        ).result(timeout=5.0)
        assert [message.text for message in reading.record.messages] == [
            "first live message",
            "second live message",
        ]
    finally:
        _stop_host(host)


def test_chat_list_reconciles_conversations_written_without_the_sync_hook(
    tmp_path: Path,
):
    from zara.runtime.host import RuntimeHost

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    bound = ConversationStore(db)
    bound.bind_chat_records(seam)
    bound_service = ConversationService(bound)
    synced = bound_service.create_conversation("Locally synced chat")
    bound_service.add_user_message(synced.conversation.id, "synced", request_id="r1")

    foreign = ConversationStore(db)
    foreign_service = ConversationService(foreign)
    other = foreign_service.create_conversation("Other process chat")
    foreign_service.add_user_message(other.conversation.id, "written by another process", request_id="r2")

    host = RuntimeHost(_stub_backend(), chat_records=seam, conversations=foreign)
    try:
        host.start().result(timeout=5.0)
        listing = host.submit(ListPeerChats(request_id="reconcile-list")).result(timeout=5.0)
        titles = {chat.title for chat in listing.chats}
        assert {"Locally synced chat", "Other process chat"} <= titles
        other_summary = next(
            chat for chat in listing.chats if chat.title == "Other process chat"
        )
        assert other_summary.message_count == 1
    finally:
        _stop_host(host)


def test_second_principal_conversations_stay_separately_owned(tmp_path: Path):
    from zara.conversation_schema import PORTABLE_LOCAL_PRINCIPAL_ID
    from zara.runtime.host import RuntimeHost
    from zara.server import PrincipalContext

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    local = ConversationStore(db)
    local.bind_chat_records(seam)
    remote = ConversationStore(
        db, principal=PrincipalContext("user:bob", kind="authenticated")
    )
    remote.bind_chat_records(seam)
    local_service = ConversationService(local)
    bob_service = ConversationService(remote)
    mine = local_service.create_conversation("Mine")
    local_service.add_user_message(mine.conversation.id, "my message", request_id="m1")
    theirs = bob_service.create_conversation("Theirs")
    bob_service.add_user_message(theirs.conversation.id, "their message", request_id="b1")

    host = RuntimeHost(_stub_backend(), chat_records=seam, conversations=local)
    try:
        host.start().result(timeout=5.0)
        listing = host.submit(ListPeerChats(request_id="owned-list")).result(timeout=5.0)
        ownership = {
            chat.principal_id: chat.conversation_id for chat in listing.chats
        }
        assert ownership[PORTABLE_LOCAL_PRINCIPAL_ID] == mine.conversation.id
        assert ownership["user:bob"] == theirs.conversation.id

        assert [chat.conversation_id for chat in seam.list_chats("user:bob")] == [
            theirs.conversation.id
        ]
        assert [
            chat.conversation_id for chat in seam.list_chats(PORTABLE_LOCAL_PRINCIPAL_ID)
        ] == [mine.conversation.id]
        assert seam.read_any(theirs.conversation.id).principal_id == "user:bob"
        assert seam.read_any(mine.conversation.id).principal_id == PORTABLE_LOCAL_PRINCIPAL_ID
    finally:
        _stop_host(host)


def test_reconcile_skips_unchanged_projection_records(tmp_path: Path):
    from zara.runtime.host import RuntimeHost

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    service = ConversationService(store)
    for index in range(3):
        state = service.create_conversation(f"Skip chat {index}")
        service.add_user_message(
            state.conversation.id, f"body {index}", request_id=f"r{index}"
        )

    # First reconcile projects every conversation; the second must not
    # rewrite what it already projected (issue #383: every ListPeerChats
    # dispatch re-projected and re-fsynced up to 200 records on the runtime
    # loop thread, and the loaded Forgejo runner turned that fixed write
    # churn into a >30s stall at the first submit).
    assert seam.reconcile(store) == 3
    snapshots = {
        path: (path.stat().st_mtime_ns, path.stat().st_size)
        for path in sorted((tmp_path / "seam").rglob("*.json"))
    }
    assert len(snapshots) == 3

    assert seam.reconcile(store) == 3
    after = {
        path: (path.stat().st_mtime_ns, path.stat().st_size)
        for path in snapshots
    }
    assert after == snapshots

    # A genuinely changed conversation still gets rewritten.
    service.add_user_message(
        state.conversation.id, "new body", request_id="r-new"
    )
    assert seam.reconcile(store) == 3
    changed = seam._record_path(
        store.storage_principal_id, state.conversation.id
    )
    assert changed.stat().st_mtime_ns != snapshots[changed][0]
    assert seam.read_any(state.conversation.id).message_count == 2


def test_projection_writes_never_fsync_per_record(tmp_path: Path, monkeypatch):
    from zara.runtime.host import RuntimeHost

    fsync_calls = []
    real_fsync = os.fsync

    def counting_fsync(fd):
        fsync_calls.append(fd)
        return real_fsync(fd)

    monkeypatch.setattr(os, "fsync", counting_fsync)

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    service = ConversationService(store)
    for index in range(25):
        state = service.create_conversation(f"Fsync chat {index}")
        service.add_user_message(
            state.conversation.id, f"body {index}", request_id=f"r{index}"
        )

    # Chat records are a rebuildable projection of the durable SQLite
    # conversation store: reconcile() re-projects from the authority on every
    # dispatch, so a lost seam write self-heals on the next projection. The
    # per-record fsync in the hot path is pure latency tax on the runtime
    # loop thread (issue #383 shard-2 stalls).
    assert seam.reconcile(store) == 25
    assert fsync_calls == []


def test_chat_list_truncation_flag_is_accurate_at_the_limit(tmp_path: Path):
    from zara.runtime.host import RuntimeHost

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    store.bind_chat_records(seam)
    service = ConversationService(store)
    for index in range(200):
        state = service.create_conversation(f"Chat {index}")
        service.add_user_message(
            state.conversation.id, f"body {index}", request_id=f"r{index}"
        )

    host = RuntimeHost(_stub_backend(), chat_records=seam, conversations=store)
    try:
        # Generous-but-bounded budgets (#383): under the loaded 2-GiB
        # Forgejo runner the real async host occasionally exceeds 5s at
        # these wait points (three consecutive shard-2 failures, the last
        # at the first submit); every assertion passes once the budget
        # holds. Cleanup is already 30s via _stop_host.
        host.start().result(timeout=30.0)
        exact = host.submit(ListPeerChats(request_id="exact-list")).result(timeout=30.0)
        assert len(exact.chats) == 200
        assert exact.truncated is False

        service.create_conversation("Chat 200")
        overflowing = host.submit(ListPeerChats(request_id="over-list")).result(timeout=30.0)
        assert len(overflowing.chats) == 200
        assert overflowing.truncated is True
    finally:
        _stop_host(host)


def test_bounds_hold_under_live_writes(tmp_path: Path, caplog):
    from zara.conversation_schema import PORTABLE_LOCAL_PRINCIPAL_ID
    from zara.runtime.host import RuntimeHost

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    store.bind_chat_records(seam)
    service = ConversationService(store)
    oversized = service.create_conversation("Bounds chat")

    now = "2026-12-12T10:00:00.000000"
    for sequence in range(1, 502):
        db.execute(
            """
            INSERT INTO desktop_messages (
                id, conversation_id, sequence, turn_id, role, content, status,
                error, tool_run_id, created_at, updated_at, principal_id
            ) VALUES (?, ?, ?, NULL, 'user', ?, 'complete', '', NULL, ?, ?, ?)
            """,
            (
                f"bounds-{sequence}",
                oversized.conversation.id,
                sequence,
                f"message {sequence}",
                now,
                now,
                PORTABLE_LOCAL_PRINCIPAL_ID,
            ),
        )

    persisted = service.add_user_message(
        oversized.conversation.id, "one message too many", request_id="r1"
    )
    assert persisted is not None

    healthy = service.create_conversation("Healthy chat")
    service.add_user_message(healthy.conversation.id, "healthy body", request_id="r2")

    host = RuntimeHost(_stub_backend(), chat_records=seam, conversations=store)
    try:
        host.start().result(timeout=5.0)
        listing = host.submit(ListPeerChats(request_id="bounds-list")).result(timeout=5.0)
        titles = {chat.title for chat in listing.chats}
        assert "Healthy chat" in titles
        assert "could not project conversation" in caplog.text

        bounds_summary = next(
            chat for chat in listing.chats if chat.title == "Bounds chat"
        )
        assert bounds_summary.message_count == 0
        assert len(seam.read_any(oversized.conversation.id).messages) == 0
        assert len(store.load_messages(oversized.conversation.id)) == 502
    finally:
        _stop_host(host)


def test_daemon_gateway_serves_live_conversations(tmp_path: Path):
    import time

    import zmq

    from zara.client import ZaraClientState
    from zara.zmq_transport import TransportConfig, ZaraZmqGateway, ZmqZaraClient

    db = _conversation_db(tmp_path)
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(db)
    store.bind_chat_records(seam)
    supervisor = ChatSupervisor(seam, conversations=store)
    service = ConversationService(store)
    state = service.create_conversation("Daemon live chat")
    service.add_user_message(state.conversation.id, "daemon exchange", request_id="r1")

    from zara.server import PrincipalContext

    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
    )
    endpoint = f"inproc://live-chats-{time.time_ns()}"
    context = zmq.Context()
    try:
        gateway = ZaraZmqGateway(
            endpoint,
            supervisor=supervisor,
            principal=PrincipalContext("local-owner"),
            context=context,
            config=config,
        )
        gateway.start().result(timeout=1.0)
        client = ZmqZaraClient(endpoint, context=context, config=config)
        client.start().result(timeout=1.0)
        assert client.state is ZaraClientState.READY

        listing = client.submit(ListPeerChats(request_id="daemon-list")).result(timeout=1.0)
        assert [chat.title for chat in listing.chats] == ["Daemon live chat"]
        assert listing.chats[0].message_count == 1

        reading = client.submit(
            ReadPeerChat(request_id="daemon-read", conversation_id=state.conversation.id)
        ).result(timeout=1.0)
        assert [message.text for message in reading.record.messages] == ["daemon exchange"]

        client.close(timeout=1.0)
        gateway.close(timeout=1.0)
    finally:
        context.term()


def test_production_hosts_construct_the_chat_record_seam():
    repo_root = Path(__file__).resolve().parents[1]
    server_source = (repo_root / "zara" / "server_core.py").read_text(encoding="utf-8")
    assert "chat_records=chat_records" in server_source
    assert "conversations=conversations" in server_source

    app_source = (repo_root / "zara" / "desktop" / "app.py").read_text(encoding="utf-8")
    assert "chat_records=chat_records" in app_source
    assert "conversations=store" in app_source

    client_source = (repo_root / "zara" / "client.py").read_text(encoding="utf-8")
    assert "chat_records=chat_records" in client_source
    assert "conversations=conversations" in client_source
