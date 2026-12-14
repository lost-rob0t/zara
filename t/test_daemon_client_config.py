from __future__ import annotations

from pathlib import Path
from types import SimpleNamespace

import pytest

from zara import daemon_client
from zara.config import ZaraConfig


class FakeConfig:
    def __init__(self, daemon: dict | None = None) -> None:
        self.daemon = daemon or {}

    def get_section(self, name: str):
        if name == "daemon":
            return dict(self.daemon)
        return {}


def clear_daemon_env(monkeypatch) -> None:
    for name in (
        daemon_client.DAEMON_ENDPOINT_ENV,
        daemon_client.CURVE_PUBLIC_KEY_ENV,
        daemon_client.CURVE_SECRET_KEY_ENV,
        daemon_client.CURVE_SERVER_PUBLIC_KEY_ENV,
    ):
        monkeypatch.delenv(name, raising=False)


def test_configured_daemon_endpoint_is_default(monkeypatch):
    clear_daemon_env(monkeypatch)
    config = FakeConfig({"endpoint": " tcp://127.0.0.1:7731 "})

    assert daemon_client.resolve_daemon_endpoint(config) == "tcp://127.0.0.1:7731"


def test_environment_endpoint_overrides_mutable_config(monkeypatch):
    clear_daemon_env(monkeypatch)
    monkeypatch.setenv(daemon_client.DAEMON_ENDPOINT_ENV, "tcp://10.0.0.8:7731")
    config = FakeConfig({"endpoint": "tcp://127.0.0.1:7731"})

    assert daemon_client.resolve_daemon_endpoint(config) == "tcp://10.0.0.8:7731"


def test_explicit_endpoint_wins_over_environment(monkeypatch):
    clear_daemon_env(monkeypatch)
    monkeypatch.setenv(daemon_client.DAEMON_ENDPOINT_ENV, "tcp://10.0.0.8:7731")

    assert (
        daemon_client.resolve_daemon_endpoint(
            FakeConfig({"endpoint": "tcp://127.0.0.1:7731"}),
            explicit="ipc:///tmp/zara-explicit.sock",
        )
        == "ipc:///tmp/zara-explicit.sock"
    )


def test_empty_configuration_retains_private_ipc_fallback(monkeypatch):
    clear_daemon_env(monkeypatch)
    runtime_dir = object()
    monkeypatch.setattr(
        daemon_client,
        "ServerLease",
        lambda: SimpleNamespace(_runtime_dir=lambda: runtime_dir),
    )
    monkeypatch.setattr(
        daemon_client,
        "default_zmq_endpoint",
        lambda value: "ipc:///private/zara.sock" if value is runtime_dir else "wrong",
    )

    assert daemon_client.resolve_daemon_endpoint(FakeConfig()) == "ipc:///private/zara.sock"


def test_persisted_box_endpoint_is_resolved_by_daemon_client(tmp_path, monkeypatch):
    clear_daemon_env(monkeypatch)
    config_path = tmp_path / "config.toml"
    endpoint = "tcp://127.0.0.1:47651"

    config = ZaraConfig(str(config_path))
    config.set_value("daemon", "endpoint", endpoint)

    reloaded = ZaraConfig(str(config_path))
    assert daemon_client.resolve_daemon_endpoint(reloaded) == endpoint


def test_environment_endpoint_still_overrides_persisted_box_endpoint(
    tmp_path, monkeypatch
):
    clear_daemon_env(monkeypatch)
    config_path = tmp_path / "config.toml"

    config = ZaraConfig(str(config_path))
    config.set_value("daemon", "endpoint", "tcp://127.0.0.1:47651")
    monkeypatch.setenv(daemon_client.DAEMON_ENDPOINT_ENV, "tcp://10.0.0.8:7731")

    assert daemon_client.resolve_daemon_endpoint(config) == "tcp://10.0.0.8:7731"


def test_partial_curve_configuration_fails_closed(monkeypatch):
    clear_daemon_env(monkeypatch)
    config = FakeConfig({"curve_secret_key": "secret-only"})

    with pytest.raises(ValueError, match="requires public, secret, and server public keys"):
        daemon_client.curve_client_config(config)


def test_create_daemon_client_uses_resolved_endpoint_and_curve(monkeypatch):
    clear_daemon_env(monkeypatch)
    expected_curve = object()
    seen = {}

    monkeypatch.setattr(
        daemon_client,
        "resolve_daemon_endpoint",
        lambda config=None, *, explicit=None: explicit or "tcp://127.0.0.1:7731",
    )
    monkeypatch.setattr(
        daemon_client,
        "curve_client_config",
        lambda config=None: expected_curve,
    )

    class FakeClient:
        def __init__(self, endpoint, **kwargs):
            seen["endpoint"] = endpoint
            seen.update(kwargs)

    import zara.zmq_transport as transport_module

    monkeypatch.setattr(transport_module, "ZmqZaraClient", FakeClient)

    client = daemon_client.create_daemon_client(
        "tcp://127.0.0.1:7731",
        config=FakeConfig(),
        voice_output="speaker",
    )

    assert isinstance(client, FakeClient)
    assert seen == {
        "endpoint": "tcp://127.0.0.1:7731",
        "curve_client": expected_curve,
        "voice_output": "speaker",
    }


def test_create_daemon_client_omits_curve_kwarg_when_unconfigured(monkeypatch):
    clear_daemon_env(monkeypatch)
    seen = []

    class LegacyStyleClient:
        def __init__(self, endpoint):
            seen.append(endpoint)

    import zara.zmq_transport as transport_module

    monkeypatch.setattr(transport_module, "ZmqZaraClient", LegacyStyleClient)

    client = daemon_client.create_daemon_client(
        "ipc:///tmp/zara.sock",
        config=FakeConfig(),
    )

    assert isinstance(client, LegacyStyleClient)
    assert seen == ["ipc:///tmp/zara.sock"]


class PairedConfig:
    def __init__(self, config_dir, daemon=None) -> None:
        self.config_dir = str(config_dir)
        self.daemon = daemon or {}

    def get_section(self, name):
        if name == "daemon":
            return dict(self.daemon)
        return {}


def _live_gateway_admin(tmp_path, monkeypatch):
    from zara.security import Capability
    from zara.security_admin import SecurityAdminServer
    from zara.security_state import PersistentSecurityState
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
    return state, admin


def _gateway_device_ids():
    from zara.security_admin import SecurityAdminClient
    from zara.server import default_control_socket_path

    devices = SecurityAdminClient(default_control_socket_path()).request("list")
    return [entry["device_id"] for entry in devices]


def test_unpaired_local_client_self_pairs_out_of_band(tmp_path, monkeypatch):
    from zara.client_enrollment import ClientEnrollmentStore
    from zara.pairing import derive_device_id

    clear_daemon_env(monkeypatch)
    monkeypatch.delenv("ZARA_SECURITY_DIR", raising=False)
    _state, admin = _live_gateway_admin(tmp_path, monkeypatch)
    config = PairedConfig(
        tmp_path / "config",
        daemon={"security_dir": str(tmp_path / "security")},
    )
    try:
        curve = daemon_client.curve_client_config(config)

        assert curve is not None
        store = ClientEnrollmentStore(Path(config.config_dir) / "client-curve.json")
        profile = store.ready_profile()
        assert profile is not None
        assert curve.public_key == profile.public_key
        assert curve.secret_key == profile.secret_key
        assert curve.server_public_key == profile.server_public_key
        assert _gateway_device_ids() == [derive_device_id(profile.public_key, "desktop")]

        again = daemon_client.curve_client_config(config)
        assert again is not None
        assert again.public_key == profile.public_key
        assert _gateway_device_ids() == [derive_device_id(profile.public_key, "desktop")]
    finally:
        admin.close(timeout=1.0)


def test_loopback_tcp_daemon_endpoint_self_pairs_out_of_band(tmp_path, monkeypatch):
    from zara.client_enrollment import ClientEnrollmentStore

    clear_daemon_env(monkeypatch)
    monkeypatch.delenv("ZARA_SECURITY_DIR", raising=False)
    _state, admin = _live_gateway_admin(tmp_path, monkeypatch)
    config = PairedConfig(
        tmp_path / "config",
        daemon={
            "endpoint": "tcp://127.0.0.1:17731",
            "security_dir": str(tmp_path / "security"),
        },
    )
    try:
        curve = daemon_client.curve_client_config(config)

        assert curve is not None
        profile = ClientEnrollmentStore(
            Path(config.config_dir) / "client-curve.json"
        ).ready_profile()
        assert profile is not None
        assert profile.endpoint == "tcp://127.0.0.1:17731"
    finally:
        admin.close(timeout=1.0)


def test_remote_daemon_endpoint_keeps_manual_pairing(tmp_path, monkeypatch):
    clear_daemon_env(monkeypatch)
    monkeypatch.delenv("ZARA_SECURITY_DIR", raising=False)
    _state, admin = _live_gateway_admin(tmp_path, monkeypatch)
    config = PairedConfig(
        tmp_path / "config",
        daemon={
            "endpoint": "tcp://10.0.0.5:7731",
            "security_dir": str(tmp_path / "security"),
        },
    )
    try:
        assert daemon_client.curve_client_config(config) is None
        assert _gateway_device_ids() == []
    finally:
        admin.close(timeout=1.0)


def test_self_pairing_without_live_owner_socket_stays_manual(tmp_path, monkeypatch):
    clear_daemon_env(monkeypatch)
    monkeypatch.delenv("ZARA_SECURITY_DIR", raising=False)
    monkeypatch.setenv("XDG_RUNTIME_DIR", str(tmp_path / "runtime"))
    config = PairedConfig(
        tmp_path / "config",
        daemon={"security_dir": str(tmp_path / "security")},
    )

    assert daemon_client.curve_client_config(config) is None
