"""ZARA/1 remote budget settings: packaged Prolog defaults, managed facts,
and desktop client transport wiring."""

from __future__ import annotations

import os
import subprocess
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop import prolog_studio
from zara.desktop.prolog_studio import (
    ManagedFactStore,
    PrologStudioError,
    read_remote_budgets,
    write_remote_budgets,
)

REQUEST_DEFAULT_MS = 15_000
TURN_DEFAULT_MS = 60_000


def _swipl_goal(goal: str) -> str:
    result = subprocess.run(
        ["swipl", "-q", "-s", "kb/config.pl", "-g", goal, "-t", "halt"],
        check=False,
        capture_output=True,
        text=True,
    )
    assert result.returncode == 0, result.stderr
    return result.stdout.strip()


def test_kb_config_carries_the_packaged_remote_budget_defaults():
    request = _swipl_goal("kb_config:remote_request_timeout_ms(X), format('~w', [X])")
    wait = _swipl_goal("kb_config:remote_turn_wait_ms(X), format('~w', [X])")
    assert int(request) == REQUEST_DEFAULT_MS
    assert int(wait) == TURN_DEFAULT_MS


def test_remote_budgets_round_trip_through_the_managed_fact_block(tmp_path):
    config_pl = tmp_path / "config.pl"
    config_pl.write_text("% actual user config\n", encoding="utf-8")

    write_remote_budgets(config_pl, request_timeout_ms=20_000, turn_wait_ms=90_000)
    assert read_remote_budgets(config_pl) == (20_000, 90_000)

    write_remote_budgets(config_pl, request_timeout_ms=12_345, turn_wait_ms=61_111)
    assert read_remote_budgets(config_pl) == (12_345, 61_111)

    # Manual user content outside the managed block survives the rewrite.
    assert "% actual user config" in config_pl.read_text(encoding="utf-8")


def test_remote_budgets_fall_back_to_packaged_defaults_without_facts(tmp_path):
    config_pl = tmp_path / "config.pl"
    config_pl.write_text("% untouched\n", encoding="utf-8")
    assert read_remote_budgets(config_pl) == (REQUEST_DEFAULT_MS, TURN_DEFAULT_MS)
    assert read_remote_budgets(tmp_path / "missing.pl") == (
        REQUEST_DEFAULT_MS,
        TURN_DEFAULT_MS,
    )


def test_remote_budget_validation_rejects_out_of_range_and_non_integer_values(tmp_path):
    config_pl = tmp_path / "config.pl"
    config_pl.write_text("% actual user config\n", encoding="utf-8")
    with pytest.raises(PrologStudioError):
        write_remote_budgets(config_pl, request_timeout_ms=999, turn_wait_ms=60_000)
    with pytest.raises(PrologStudioError):
        write_remote_budgets(config_pl, request_timeout_ms=15_000, turn_wait_ms=10**9)
    with pytest.raises(PrologStudioError):
        write_remote_budgets(config_pl, request_timeout_ms=True, turn_wait_ms=60_000)
    with pytest.raises(PrologStudioError):
        write_remote_budgets(config_pl, request_timeout_ms="15000", turn_wait_ms=60_000)
    assert read_remote_budgets(config_pl) == (REQUEST_DEFAULT_MS, TURN_DEFAULT_MS)


def test_managed_fact_block_renders_the_canonical_budget_predicates(tmp_path):
    config_pl = tmp_path / "config.pl"
    write_remote_budgets(config_pl, request_timeout_ms=20_000, turn_wait_ms=90_000)
    text = config_pl.read_text(encoding="utf-8")
    assert "remote_request_timeout_ms(20000)." in text
    assert "remote_turn_wait_ms(90000)." in text
    store = ManagedFactStore(config_pl)
    kinds = {fact.kind for fact in store.list()}
    assert kinds == {"remote_request_timeout", "remote_turn_wait"}


def test_desktop_client_transport_carries_the_managed_request_budget(
    tmp_path,
    monkeypatch,
):
    from zara.desktop import app as desktop_app
    from zara.zmq_transport import TransportConfig

    config_dir = tmp_path / "xdg"
    config_dir.mkdir()
    config_path = config_dir / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    prolog_path = config_dir / "config.pl"
    prolog_path.write_text("% actual user config\n", encoding="utf-8")
    write_remote_budgets(prolog_path, request_timeout_ms=25_000, turn_wait_ms=90_000)
    config = ZaraConfig(str(config_path))

    seen: dict = {}

    def fake_create_daemon_client(endpoint, *, config=None, transport=None):
        seen["endpoint"] = endpoint
        seen["client_config"] = config
        seen["transport"] = transport
        return object()

    monkeypatch.setattr(desktop_app, "_default_daemon_endpoint", lambda _config: "tcp://127.0.0.1:7731")
    monkeypatch.setattr(desktop_app, "create_daemon_client", fake_create_daemon_client)

    desktop_app._default_desktop_client(config)

    transport = seen["transport"]
    assert isinstance(transport, TransportConfig)
    assert transport.request_timeout == pytest.approx(25.0)


def _config(tmp_path: Path) -> ZaraConfig:
    config_dir = tmp_path / "xdg"
    config_dir.mkdir()
    config_path = config_dir / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    (config_dir / "config.pl").write_text("% actual user config\n", encoding="utf-8")
    return ZaraConfig(str(config_path))


def test_settings_window_loads_and_saves_remote_budget_facts(tmp_path):
    from PySide6.QtWidgets import QApplication

    from zara.desktop.windows import SettingsWindow

    instance = QApplication.instance() or QApplication([])
    config = _config(tmp_path)
    root = tmp_path / "repo"
    (root / "kb").mkdir(parents=True)
    (root / "modules").mkdir()
    (root / "main.pl").write_text("main :- true.\n", encoding="utf-8")

    window = SettingsWindow(
        config,
        repo_root=root,
        prolog_reload=lambda: True,
        prolog_query=lambda _query, _limit: None,
    )
    try:
        assert window.remote_request_budget_spin.value() == REQUEST_DEFAULT_MS
        assert window.remote_turn_budget_spin.value() == TURN_DEFAULT_MS

        window.remote_request_budget_spin.setValue(22_500)
        window.remote_turn_budget_spin.setValue(120_000)
        window.save_settings()

        assert read_remote_budgets(config.config_dir / "config.pl") == (22_500, 120_000)
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        instance.processEvents()

    reopened = SettingsWindow(
        config,
        repo_root=root,
        prolog_reload=lambda: True,
        prolog_query=lambda _query, _limit: None,
    )
    try:
        assert reopened.remote_request_budget_spin.value() == 22_500
        assert reopened.remote_turn_budget_spin.value() == 120_000
    finally:
        reopened.prepare_for_quit()
        reopened.close()
        reopened.deleteLater()
        instance.processEvents()
