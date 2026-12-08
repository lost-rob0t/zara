from __future__ import annotations

import json
import socket
import threading
import time
from urllib.parse import parse_qs, urlparse

import pytest

from zara.client_enrollment import ClientEnrollmentStore
from zara.pairing import (
    PairingBroker,
    PairingCancelled,
    PairingClientOutcome,
    PairingError,
    PairingExpired,
    derive_device_id,
    pair_client,
    pair_client_main,
    pair_client_with_code,
    plan_host_pairing,
    verification_code,
)
from zara.security import Capability
from zara.security_admin import SecurityAdminClient, SecurityAdminError, SecurityAdminServer
from zara.security_state import PersistentSecurityState


def _live_admin(tmp_path, name="security"):
    state = PersistentSecurityState(tmp_path / name)
    state.initialize()
    registry = state.load_registry()
    admin = SecurityAdminServer(state, capabilities={Capability.SESSION_BASIC})
    admin.bind_registry(registry)
    admin.start()
    return state, admin


SERVER_KEY = "a" * 40
CLIENT_KEY = "b" * 40


def _send_request(
    address: tuple[str, int],
    token: str,
    public_key: str = CLIENT_KEY,
    client_kind: str = "android",
):
    connection = socket.create_connection(address, timeout=2.0)
    stream = connection.makefile("rwb", buffering=0)
    request = {
        "version": 1,
        "token": token,
        "public_key": public_key,
        "client_kind": client_kind,
    }
    stream.write(json.dumps(request, separators=(",", ":")).encode("utf-8") + b"\n")
    return connection, stream


def _read_json_line(stream) -> dict[str, object]:
    raw = stream.readline(4097)
    assert raw.endswith(b"\n")
    assert len(raw) <= 4096
    payload = json.loads(raw)
    assert isinstance(payload, dict)
    return payload


def test_pairing_uri_contains_only_public_bootstrap_material() -> None:
    expires_at = int(time.time()) + 120
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="pairing-token",
        expires_at=expires_at,
        bind_host="127.0.0.1",
    )
    try:
        port = broker.address[1]
        uri = broker.pairing_uri(advertise_host="10.0.0.5")
    finally:
        broker.close()

    parsed = urlparse(uri)
    query = parse_qs(parsed.query, strict_parsing=True)
    assert parsed.scheme == "zara"
    assert parsed.netloc == "pair"
    assert parsed.path == "/v1"
    assert query == {
        "broker_host": ["10.0.0.5"],
        "broker_port": [str(port)],
        "endpoint": ["tcp://10.0.0.5:7731"],
        "server_key": [SERVER_KEY],
        "token": ["pairing-token"],
        "expires": [str(expires_at)],
    }
    assert "secret_key" not in uri


def test_valid_claim_requires_explicit_approval_before_live_enrollment() -> None:
    enrolled: list[tuple[str, str]] = []
    broker = PairingBroker(
        endpoint="tcp://127.0.0.1:7731",
        server_public_key=SERVER_KEY,
        token="correct-horse-battery-staple",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
        enroll=lambda public_key, device_id: enrolled.append((public_key, device_id)),
    )
    received: list[dict[str, object]] = []

    def client() -> None:
        connection, stream = _send_request(broker.address, broker.token)
        try:
            received.append(_read_json_line(stream))
            received.append(_read_json_line(stream))
        finally:
            stream.close()
            connection.close()

    thread = threading.Thread(target=client, daemon=True)
    thread.start()
    try:
        claim = broker.wait_for_claim()
        assert enrolled == []
        assert claim.public_key == CLIENT_KEY
        assert claim.device_id == derive_device_id(CLIENT_KEY)
        assert claim.verification_code == verification_code(broker.token, CLIENT_KEY)

        broker.approve(claim)
        thread.join(timeout=2.0)
    finally:
        broker.close()

    assert not thread.is_alive()
    assert enrolled == [(CLIENT_KEY, derive_device_id(CLIENT_KEY))]
    assert received[0] == {
        "status": "pending",
        "verification_code": verification_code(broker.token, CLIENT_KEY),
        "device_id": derive_device_id(CLIENT_KEY),
    }
    assert received[1] == {
        "status": "approved",
        "endpoint": "tcp://127.0.0.1:7731",
        "server_key": SERVER_KEY,
        "device_id": derive_device_id(CLIENT_KEY),
    }


def test_wrong_token_is_rejected_without_consuming_pairing_session() -> None:
    broker = PairingBroker(
        endpoint="tcp://127.0.0.1:7731",
        server_public_key=SERVER_KEY,
        token="right-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    wrong_connection, wrong_stream = _send_request(broker.address, "wrong-token")
    try:
        response = _read_json_line(wrong_stream)
        assert response == {"status": "rejected", "code": "invalid_token"}
    finally:
        wrong_stream.close()
        wrong_connection.close()

    good_connection, good_stream = _send_request(broker.address, broker.token)
    try:
        claim = broker.wait_for_claim()
        broker.reject(claim, code="operator_rejected")
        assert _read_json_line(good_stream) == {
            "status": "pending",
            "verification_code": verification_code(broker.token, CLIENT_KEY),
            "device_id": derive_device_id(CLIENT_KEY),
        }
        assert _read_json_line(good_stream) == {
            "status": "rejected",
            "code": "operator_rejected",
        }
    finally:
        good_stream.close()
        good_connection.close()
        broker.close()


def test_expired_pairing_cannot_be_claimed() -> None:
    broker = PairingBroker(
        endpoint="tcp://127.0.0.1:7731",
        server_public_key=SERVER_KEY,
        token="expired-token",
        expires_at=int(time.time()) - 1,
        bind_host="127.0.0.1",
    )
    try:
        with pytest.raises(PairingExpired, match="expired"):
            broker.wait_for_claim()
    finally:
        broker.close()


def test_device_id_and_confirmation_code_are_stable_and_key_bound() -> None:
    assert derive_device_id(CLIENT_KEY) == "android-e26d2da3ab58"
    assert derive_device_id(CLIENT_KEY, "desktop") == "desktop-e26d2da3ab58"
    assert derive_device_id(CLIENT_KEY) != derive_device_id("c" * 40)

    code = verification_code("pairing-token", CLIENT_KEY)
    assert code == "944040"
    assert len(code) == 6
    assert code.isdigit()
    assert code == verification_code("pairing-token", CLIENT_KEY)
    assert code != verification_code("pairing-token", "c" * 40)


def test_desktop_pair_client_installs_private_identity_and_server_profile(tmp_path) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    broker = PairingBroker(
        endpoint="tcp://127.0.0.1:7731",
        server_public_key=SERVER_KEY,
        token="desktop-pairing-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    uri = broker.pairing_uri(advertise_host="127.0.0.1")
    result: list[object] = []
    progress: list[object] = []

    def client() -> None:
        try:
            result.append(pair_client(uri, store=store, on_progress=progress.append))
        except BaseException as error:
            result.append(error)

    thread = threading.Thread(target=client, daemon=True)
    thread.start()
    try:
        claim = broker.wait_for_claim()
        assert claim.device_id.startswith("desktop-")
        broker.approve(claim)
        thread.join(timeout=2.0)
    finally:
        broker.close()

    assert not thread.is_alive()
    assert len(result) == 1
    assert not isinstance(result[0], BaseException)
    assert progress
    profile = store.ready_profile()
    assert profile is not None
    assert profile.endpoint == "tcp://127.0.0.1:7731"
    assert profile.server_public_key == SERVER_KEY
    assert profile.curve_config().server_public_key == SERVER_KEY
    assert (tmp_path / "client-curve.json").stat().st_mode & 0o077 == 0


def test_wait_for_claim_honours_stop_event_promptly() -> None:
    broker = PairingBroker(
        endpoint="tcp://127.0.0.1:7731",
        server_public_key=SERVER_KEY,
        token="stop-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    stop = threading.Event()
    stop.set()
    try:
        started = time.monotonic()
        with pytest.raises(PairingCancelled):
            broker.wait_for_claim(stop=stop)
        assert time.monotonic() - started < 5.0
    finally:
        broker.close()


def test_plan_host_pairing_resolves_advertised_endpoint_and_control_socket(tmp_path) -> None:
    state, admin = _live_admin(tmp_path)
    try:
        plan = plan_host_pairing(
            endpoint="tcp://127.0.0.1:7731",
            advertise_host="10.0.0.5",
            security_dir=str(tmp_path / "security"),
        )
        assert plan.endpoint == "tcp://10.0.0.5:7731"
        assert plan.advertise_host == "10.0.0.5"
        assert plan.bind_host == "0.0.0.0"
        assert plan.server_public_key == state.server_public_key()
        assert plan.security_dir == tmp_path / "security"
        assert plan.control_socket_path == state.control_socket_path
        assert SecurityAdminClient(plan.control_socket_path).request("list") == []
    finally:
        admin.close(timeout=1.0)


def test_plan_host_pairing_reuses_endpoint_host_when_advertise_host_is_unset(tmp_path) -> None:
    _state, admin = _live_admin(tmp_path, name="host-security")
    try:
        plan = plan_host_pairing(
            endpoint="tcp://10.0.0.9:7731",
            security_dir=str(tmp_path / "host-security"),
        )
        assert plan.advertise_host == "10.0.0.9"
        assert plan.endpoint == "tcp://10.0.0.9:7731"
    finally:
        admin.close(timeout=1.0)


def test_plan_host_pairing_fails_fast_without_live_security_admin(tmp_path, monkeypatch) -> None:
    monkeypatch.setenv("XDG_RUNTIME_DIR", str(tmp_path / "runtime"))
    state = PersistentSecurityState(tmp_path / "quiet")
    state.initialize()
    with pytest.raises(SecurityAdminError):
        plan_host_pairing(
            endpoint="tcp://127.0.0.1:7731",
            advertise_host="10.0.0.5",
            security_dir=str(tmp_path / "quiet"),
        )


def test_plan_host_pairing_falls_back_to_runtime_lease_control_socket(tmp_path, monkeypatch) -> None:
    from zara.server import default_control_socket_path

    monkeypatch.setenv("XDG_RUNTIME_DIR", str(tmp_path / "runtime"))
    (tmp_path / "runtime" / "zarathushtra").mkdir(parents=True)
    state = PersistentSecurityState(tmp_path / "security")
    state.initialize()
    admin = SecurityAdminServer(
        state,
        capabilities={Capability.SESSION_BASIC},
        control_socket_path=default_control_socket_path(),
    )
    admin.bind_registry(state.load_registry())
    admin.start()
    try:
        plan = plan_host_pairing(
            endpoint="tcp://127.0.0.1:7731",
            advertise_host="10.0.0.5",
            security_dir=str(tmp_path / "security"),
        )
        assert plan.control_socket_path == default_control_socket_path()
        assert SecurityAdminClient(plan.control_socket_path).request("list") == []
    finally:
        admin.close(timeout=1.0)


def _send_code_request(
    address: tuple[str, int],
    code: str,
    public_key: str = CLIENT_KEY,
    client_kind: str = "android",
):
    request: dict[str, object] = {
        "version": 1,
        "code": code,
        "public_key": public_key,
        "client_kind": client_kind,
    }
    connection = socket.create_connection(address, timeout=2.0)
    stream = connection.makefile("rwb", buffering=0)
    stream.write(json.dumps(request, separators=(",", ":")).encode("utf-8") + b"\n")
    return connection, stream


def test_broker_claim_code_is_sixteen_letters_and_single_issue() -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="code-issue-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        code = broker.issue_claim_code()
        assert len(code) == 16
        assert code.isascii()
        assert code.isalpha()
        assert code == code.upper()
        with pytest.raises(PairingError):
            broker.issue_claim_code()
    finally:
        broker.close()


def test_valid_claim_code_reaches_approval_without_a_token() -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="code-approval-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
        enroll=lambda public_key, device_id: None,
    )
    try:
        code = broker.issue_claim_code()
        connection, stream = _send_code_request(broker.address, code.lower())
        response = _read_json_line(stream)
        assert response["status"] == "pending"
        claim = broker.wait_for_claim()
        assert claim.device_id.startswith("android-")
        broker.approve(claim)
        final = _read_json_line(stream)
        assert final["status"] == "approved"
        connection.close()
    finally:
        broker.close()


def test_wrong_claim_code_rejects_without_consuming_the_session() -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="wrong-code-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        broker.issue_claim_code()
        connection, stream = _send_code_request(broker.address, "ZZZZZZZZZZZZZZZZ")
        assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_code"}
        connection.close()

        connection, stream = _send_request(broker.address, "wrong-code-token")
        assert _read_json_line(stream)["status"] == "pending"
        broker.reject(broker.wait_for_claim())
        connection.close()
    finally:
        broker.close()


def test_code_claim_without_an_issued_code_is_rejected() -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="no-code-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        connection, stream = _send_code_request(broker.address, "ABCDEFGHIJKLMNOP")
        assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_code"}
        connection.close()
    finally:
        broker.close()


@pytest.mark.parametrize(
    "request_fields",
    [
        {
            "version": 1,
            "token": "field-set-token",
            "code": "ABCDEFGHIJKLMNOP",
            "public_key": CLIENT_KEY,
            "client_kind": "android",
        },
        {
            "version": 1,
            "code": "ABCDEFGHIJKLMNOP",
            "client_kind": "android",
        },
    ],
)
def test_code_claim_rejects_ambiguous_or_incomplete_field_sets(request_fields) -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="field-set-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        connection = socket.create_connection(broker.address, timeout=2.0)
        stream = connection.makefile("rwb", buffering=0)
        stream.write(json.dumps(request_fields, separators=(",", ":")).encode("utf-8") + b"\n")
        assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_payload"}
        connection.close()
    finally:
        broker.close()


def test_pair_client_with_code_completes_without_a_uri(tmp_path) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    state, admin = _live_admin(tmp_path, name="code-flow-security")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=state.server_public_key(),
        token="code-flow-broker-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
        enroll=lambda public_key, device_id: SecurityAdminClient(
            state.control_socket_path
        ).request("enroll", public_key=public_key, device_id=device_id),
    )
    code = broker.issue_claim_code()
    result: list[object] = []
    progress: list[object] = []

    def client() -> None:
        try:
            result.append(
                pair_client_with_code(
                    f"127.0.0.1:{broker.address[1]}",
                    code,
                    store=store,
                    on_progress=progress.append,
                )
            )
        except BaseException as error:
            result.append(error)

    thread = threading.Thread(target=client, daemon=True)
    thread.start()
    devices: list[str] = []
    try:
        claim = broker.wait_for_claim()
        assert claim.device_id.startswith("desktop-")
        broker.approve(claim)
        thread.join(timeout=2.0)
        devices = [
            entry["device_id"]
            for entry in SecurityAdminClient(state.control_socket_path).request("list")
        ]
    finally:
        broker.close()
        admin.close(timeout=1.0)

    assert not thread.is_alive()
    outcome = result[0]
    assert isinstance(outcome, PairingClientOutcome)
    assert outcome.endpoint == "tcp://10.0.0.5:7731"
    assert progress
    profile = store.ready_profile()
    assert profile is not None
    assert profile.server_public_key == state.server_public_key()
    assert devices == [derive_device_id(profile.public_key, "desktop")]


def test_pair_client_with_code_wrong_code_fails_without_a_profile(tmp_path) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="client-wrong-code-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        broker.issue_claim_code()
        with pytest.raises(PairingError, match="invalid_code"):
            pair_client_with_code(
                f"127.0.0.1:{broker.address[1]}", "ZZZZZZZZZZZZZZZZ", store=store
            )
        assert store.ready_profile() is None
    finally:
        broker.close()


def test_pair_client_with_code_unreachable_broker_fails_cleanly(tmp_path) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    with pytest.raises(PairingError, match="could not reach pairing broker"):
        pair_client_with_code("127.0.0.1:1", "ABCDEFGHIJKLMNOP", store=store)
    assert store.ready_profile() is None


def test_pair_client_with_code_rejects_invalid_server_contacts(tmp_path, monkeypatch) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    for contact in ("host", "host:abc", "host:70000", "host:", ":6060"):
        with pytest.raises(ValueError, match="HOST:PORT"):
            pair_client_with_code(contact, "ABCDEFGHIJKLMNOP", store=store)

    captured: dict[str, object] = {}

    def fake_create_connection(address, *args, **kwargs):
        captured["address"] = address
        raise OSError("unreachable")

    monkeypatch.setattr("zara.pairing.socket.create_connection", fake_create_connection)
    with pytest.raises(PairingError, match="could not reach pairing broker"):
        pair_client_with_code("[::1]:6060", "ABCDEFGHIJKLMNOP", store=store)
    assert captured["address"] == ("::1", 6060)


def test_pair_client_main_requires_one_credential_shape() -> None:
    with pytest.raises(SystemExit):
        pair_client_main([])
    with pytest.raises(SystemExit):
        pair_client_main(["--code", "ABCDEFGHIJKLMNOP"])
    with pytest.raises(SystemExit):
        pair_client_main(["--server", "127.0.0.1:6060"])
    with pytest.raises(SystemExit):
        pair_client_main(["zara://pair/v1?x=1", "--code", "ABCDEFGHIJKLMNOP"])
