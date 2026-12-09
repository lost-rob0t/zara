from __future__ import annotations

import json
import re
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
    main as pairing_main,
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


def test_broker_claim_code_is_six_digits_and_single_issue(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="code-issue-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        code = broker.issue_claim_code()
        assert len(code) == 6
        assert code.isdigit()
        assert code.isascii()
        with pytest.raises(PairingError):
            broker.issue_claim_code()
    finally:
        broker.close()


def test_valid_claim_code_reaches_approval_without_a_token(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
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
        connection, stream = _send_code_request(broker.address, "424-242")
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


def test_wrong_claim_code_rejects_without_consuming_the_session(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="wrong-code-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        broker.issue_claim_code()
        connection, stream = _send_code_request(broker.address, "000000")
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
        connection, stream = _send_code_request(broker.address, "123456")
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
            "code": "123456",
            "public_key": CLIENT_KEY,
            "client_kind": "android",
        },
        {
            "version": 1,
            "code": "123456",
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


def test_pair_client_with_code_wrong_code_fails_without_a_profile(
    tmp_path, monkeypatch
) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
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
                f"127.0.0.1:{broker.address[1]}", "000000", store=store
            )
        assert store.ready_profile() is None
    finally:
        broker.close()


def test_pair_client_with_code_unreachable_broker_fails_cleanly(tmp_path) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    with pytest.raises(PairingError, match="could not reach pairing broker"):
        pair_client_with_code("127.0.0.1:1", "123456", store=store)
    assert store.ready_profile() is None


def test_pair_client_with_code_rejects_invalid_server_contacts(tmp_path, monkeypatch) -> None:
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    for contact in ("host", "host:abc", "host:70000", "host:", ":6060"):
        with pytest.raises(ValueError, match="HOST:PORT"):
            pair_client_with_code(contact, "123456", store=store)

    captured: dict[str, object] = {}

    def fake_create_connection(address, *args, **kwargs):
        captured["address"] = address
        raise OSError("unreachable")

    monkeypatch.setattr("zara.pairing.socket.create_connection", fake_create_connection)
    with pytest.raises(PairingError, match="could not reach pairing broker"):
        pair_client_with_code("[::1]:6060", "123456", store=store)
    assert captured["address"] == ("::1", 6060)


def test_pair_client_main_requires_one_credential_shape() -> None:
    with pytest.raises(SystemExit):
        pair_client_main([])
    with pytest.raises(SystemExit):
        pair_client_main(["--code", "123456"])
    with pytest.raises(SystemExit):
        pair_client_main(["--server", "127.0.0.1:6060"])
    with pytest.raises(SystemExit):
        pair_client_main(["zara://pair/v1?x=1", "--code", "123456"])


def _consecutive_free_ports() -> tuple[int, int]:
    probe = socket.socket()
    probe.bind(("127.0.0.1", 0))
    base = int(probe.getsockname()[1])
    probe.close()
    for offset in range(200):
        first = socket.socket()
        try:
            first.bind(("127.0.0.1", base + offset))
        except OSError:
            first.close()
            continue
        second = socket.socket()
        try:
            second.bind(("127.0.0.1", base + offset + 1))
            return base + offset, base + offset + 1
        except OSError:
            continue
        finally:
            second.close()
            first.close()
    raise AssertionError("no consecutive free port pair available")


def _wait_for_pairing_output(capsys, needle: str, timeout: float = 5.0) -> str:
    collected: list[str] = []
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        captured = capsys.readouterr()
        collected.append(captured.out)
        joined = "".join(collected)
        if needle in joined:
            return joined
        time.sleep(0.05)
    raise AssertionError(f"pairing output never showed {needle!r}: {''.join(collected)!r}")


def _run_pair_main(argv: list[str], results: list[int]) -> threading.Thread:
    def run() -> None:
        results.append(pairing_main(argv))

    thread = threading.Thread(target=run, daemon=True)
    thread.start()
    return thread


def test_pair_mode_dispatch() -> None:
    from zara.pairing import _split_pair_mode

    assert _split_pair_mode(["qr", "--timeout", "20"]) == ("qr", ["--timeout", "20"])
    assert _split_pair_mode(["code", "--endpoint", "tcp://127.0.0.1:1"]) == (
        "code",
        ["--endpoint", "tcp://127.0.0.1:1"],
    )
    assert _split_pair_mode(["desktop"]) == ("desktop", [])
    assert _split_pair_mode(["--endpoint", "tcp://127.0.0.1:1"]) == (
        "qr",
        ["--endpoint", "tcp://127.0.0.1:1"],
    )
    assert _split_pair_mode([]) == ("qr", [])


def test_pairing_announcement_offers_uri_or_contact_per_mode() -> None:
    from zara.pairing import _pairing_announcement

    uri = "zara://pair/v1?broker_host=10.0.0.5&broker_port=1"
    qr_lines = _pairing_announcement("qr", uri, "123456", "10.0.0.5:6061", "block art")
    assert uri in qr_lines
    assert "block art" in qr_lines

    degraded = _pairing_announcement("qr", uri, "123456", "10.0.0.5:6061", None)
    assert uri in degraded

    desktop_lines = _pairing_announcement("desktop", uri, "123456", "10.0.0.5:6061", None)
    assert uri in desktop_lines
    assert any("123456" in line for line in desktop_lines)
    assert not any("█" in line for line in desktop_lines)

    code_lines = _pairing_announcement("code", uri, "123456", "10.0.0.5:6061", None)
    assert not any("zara://" in line for line in code_lines)
    assert any("10.0.0.5:6061" in line for line in code_lines)
    assert any("123456" in line for line in code_lines)
    # Android pairs by URI/QR only (Pairing.parse takes zara://pair/v1);
    # there is no server+code entry screen to point at (review r4847644980).
    assert not any("Android" in line for line in code_lines)


def test_render_pairing_qr_produces_block_text() -> None:
    pytest.importorskip("qrcode")
    from zara.pairing import _render_pairing_qr

    text = _render_pairing_qr("zara://pair/v1?broker_host=10.0.0.5&broker_port=1")
    assert text is not None
    assert "█" in text
    assert "\n" in text


def test_main_default_mode_prints_uri_alongside_the_qr(tmp_path, monkeypatch, capsys) -> None:
    state, admin = _live_admin(tmp_path, name="qr-main-security")
    monkeypatch.setattr("builtins.input", lambda *args: "y")
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    results: list[int] = []
    argv = [
        "--endpoint",
        "tcp://127.0.0.1:7731",
        "--security-dir",
        str(tmp_path / "qr-main-security"),
        "--advertise-host",
        "127.0.0.1",
        "--timeout",
        "20",
    ]
    thread = _run_pair_main(argv, results)
    try:
        output = _wait_for_pairing_output(capsys, "zara://pair/v1")
        assert "█" in output
        uri_line = next(line for line in output.splitlines() if line.startswith("zara://pair/v1"))

        client_result: list[object] = []

        def run_client() -> None:
            try:
                client_result.append(pair_client(uri_line, store=store))
            except BaseException as error:
                client_result.append(error)

        client_thread = threading.Thread(target=run_client, daemon=True)
        client_thread.start()
        client_thread.join(timeout=5.0)
        thread.join(timeout=5.0)
    finally:
        admin.close(timeout=1.0)

    assert results == [0]
    profile = store.ready_profile()
    assert profile is not None
    assert profile.endpoint == "tcp://127.0.0.1:7731"
    assert profile.server_public_key == state.server_public_key()


def test_main_desktop_mode_prints_uri_and_code_without_qr_art(tmp_path, monkeypatch, capsys) -> None:
    import re

    state, admin = _live_admin(tmp_path, name="desktop-main-security")
    monkeypatch.setattr("builtins.input", lambda *args: "y")
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    results: list[int] = []
    argv = [
        "desktop",
        "--endpoint",
        "tcp://127.0.0.1:7731",
        "--security-dir",
        str(tmp_path / "desktop-main-security"),
        "--advertise-host",
        "127.0.0.1",
        "--timeout",
        "20",
    ]
    thread = _run_pair_main(argv, results)
    try:
        output = _wait_for_pairing_output(capsys, "zara://pair/v1")
        assert "█" not in output
        match = re.search(r"--code ([0-9]{6})", output)
        assert match is not None

        client_result: list[object] = []

        def run_client() -> None:
            try:
                contact = next(
                    line.strip().split("--server ", 1)[1].split(" --code", 1)[0]
                    for line in output.splitlines()
                    if "--server " in line
                )
                client_result.append(pair_client_with_code(contact, match.group(1), store=store))
            except BaseException as error:
                client_result.append(error)

        client_thread = threading.Thread(target=run_client, daemon=True)
        client_thread.start()
        client_thread.join(timeout=5.0)
        thread.join(timeout=5.0)
    finally:
        admin.close(timeout=1.0)

    assert results == [0]
    assert isinstance(client_result[0], PairingClientOutcome)


def test_main_code_mode_pairs_by_code_on_endpoint_port_plus_one(
    tmp_path, monkeypatch, capsys
) -> None:
    endpoint_port, pairing_port = _consecutive_free_ports()
    state, admin = _live_admin(tmp_path, name="code-main-security")
    monkeypatch.setattr("builtins.input", lambda *args: "y")
    store = ClientEnrollmentStore(tmp_path / "client-curve.json")
    results: list[int] = []
    argv = [
        "code",
        "--endpoint",
        f"tcp://127.0.0.1:{endpoint_port}",
        "--security-dir",
        str(tmp_path / "code-main-security"),
        "--advertise-host",
        "127.0.0.1",
        "--timeout",
        "20",
    ]
    thread = _run_pair_main(argv, results)
    try:
        output = _wait_for_pairing_output(capsys, "--code ")
        assert "zara://" not in output
        match = re.search(r"--code ([0-9]{6})", output)
        assert match is not None

        client_result: list[object] = []

        def run_client() -> None:
            try:
                client_result.append(
                    pair_client_with_code(
                        f"127.0.0.1:{pairing_port}", match.group(1), store=store
                    )
                )
            except BaseException as error:
                client_result.append(error)

        client_thread = threading.Thread(target=run_client, daemon=True)
        client_thread.start()
        client_thread.join(timeout=5.0)
        thread.join(timeout=5.0)
    finally:
        admin.close(timeout=1.0)

    assert results == [0]
    assert isinstance(client_result[0], PairingClientOutcome)
    assert client_result[0].endpoint == f"tcp://127.0.0.1:{endpoint_port}"
    profile = store.ready_profile()
    assert profile is not None
    assert profile.endpoint == f"tcp://127.0.0.1:{endpoint_port}"


def test_main_code_mode_fails_fast_when_pairing_port_is_busy(tmp_path, monkeypatch, capsys) -> None:
    _endpoint_port, pairing_port = _consecutive_free_ports()
    _state, admin = _live_admin(tmp_path, name="busy-main-security")
    blocker = socket.socket()
    blocker.bind(("0.0.0.0", pairing_port))
    blocker.listen(1)
    results: list[int] = []
    argv = [
        "code",
        "--endpoint",
        f"tcp://127.0.0.1:{pairing_port - 1}",
        "--security-dir",
        str(tmp_path / "busy-main-security"),
        "--advertise-host",
        "127.0.0.1",
        "--timeout",
        "20",
    ]
    try:
        thread = _run_pair_main(argv, results)
        thread.join(timeout=5.0)
        captured = capsys.readouterr()
    finally:
        blocker.close()
        admin.close(timeout=1.0)

    assert results == [2]
    assert "Pairing unavailable" in captured.err


def test_three_wrong_claim_codes_lock_the_session(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="lockout-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        broker.issue_claim_code()
        for _attempt in range(3):
            connection, stream = _send_code_request(broker.address, "000000")
            assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_code"}
            connection.close()

        connection, stream = _send_code_request(broker.address, "424242")
        assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_code"}
        connection.close()
        with pytest.raises(PairingError, match="locked"):
            broker.wait_for_claim()
    finally:
        broker.close()


def test_one_wrong_claim_code_does_not_lock_the_session(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="no-lockout-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
        enroll=lambda public_key, device_id: None,
    )
    try:
        broker.issue_claim_code()
        connection, stream = _send_code_request(broker.address, "000000")
        assert _read_json_line(stream) == {"status": "rejected", "code": "invalid_code"}
        connection.close()

        connection, stream = _send_code_request(broker.address, "424-242")
        assert _read_json_line(stream)["status"] == "pending"
        broker.approve(broker.wait_for_claim())
        assert _read_json_line(stream)["status"] == "approved"
        connection.close()
    finally:
        broker.close()


def test_pending_claim_decision_window_expires_the_attempt(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing.generate_pairing_code", lambda: "424242")
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="decision-window-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
        decision_timeout=0.3,
    )
    try:
        code = broker.issue_claim_code()
        started = time.monotonic()
        connection, stream = _send_code_request(broker.address, code)
        assert _read_json_line(stream)["status"] == "pending"
        final = _read_json_line(stream)
        elapsed = time.monotonic() - started
        assert final == {"status": "rejected", "code": "expired"}
        assert elapsed < 5.0
        result = broker.wait_for_result(timeout=2.0)
        assert not result.approved
        assert result.code == "expired"
        connection.close()
    finally:
        broker.close()


def test_claim_request_window_closes_idle_connections() -> None:
    broker = PairingBroker(
        endpoint="tcp://10.0.0.5:7731",
        server_public_key=SERVER_KEY,
        token="request-window-token",
        expires_at=int(time.time()) + 30,
        bind_host="127.0.0.1",
    )
    try:
        started = time.monotonic()
        connection = socket.create_connection(broker.address, timeout=2.0)
        connection.settimeout(10.0)
        stream = connection.makefile("rwb", buffering=0)
        raw = stream.readline(4097)
        elapsed = time.monotonic() - started
        assert raw.endswith(b"\n")
        assert json.loads(raw) == {"status": "rejected", "code": "invalid_payload"}
        assert elapsed < 8.0
        connection.close()
    finally:
        broker.close()
