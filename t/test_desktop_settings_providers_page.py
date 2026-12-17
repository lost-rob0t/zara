"""Providers settings page and per-chat pin wiring (spp3).

The Assistant settings page becomes a Providers page that manages the
``[[llm.profiles]]`` provider definitions, and the chat surface pins a
resolved provider snapshot onto the current conversation only through the
PinConversation command path.
"""

from __future__ import annotations

import asyncio
import os
from pathlib import Path
from typing import Optional

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication, QLineEdit
from langchain_core.messages import AIMessage

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.database import DatabaseManager
from zara.desktop.theme import apply_desktop_theme
from zara.desktop.windows import SettingsWindow
from zara.desktop.windows.chat import FullChatWindow
from zara.llm import ProviderCatalogEntry, ProviderSelectionError
from zara.principals import PrincipalContext
from zara.runtime.backend import LangGraphRuntimeBackend, RuntimeBackend
from zara.runtime.commands import (
    PinConversation,
    PinConversationReceipt,
    RequestConversationPin,
)
from zara.runtime.host import RuntimeHost, RuntimeHostState

PROFILES_TOML = """

[[llm.profiles]]
name = "zai-coding"
provider = "openrouter"
model = "z-ai/glm-4.6"

[[llm.profiles]]
name = "local-coder"
provider = "ollama"
model = "qwen2.5-coder:7b"
endpoint = "http://127.0.0.1:11434"
"""


def qt_app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_settings_window(tmp_path: Path, toml_text: str = DEFAULT_CONFIG_TOML + PROFILES_TOML):
    qt_app()
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir(parents=True, exist_ok=True)
    config_path.write_text(toml_text, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    root = tmp_path / "repo"
    root.mkdir(parents=True, exist_ok=True)
    window = SettingsWindow(ZaraConfig(str(config_path)), repo_root=root)
    return window, config_path


def close_window(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def providers_row(window: SettingsWindow) -> int:
    for index in range(window.category_list.count()):
        if window.category_list.item(index).text() == "Providers":
            return index
    raise AssertionError("Providers category is missing")


# ---------------------------------------------------------------------------
# Settings page


def test_providers_category_replaces_assistant(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        categories = [
            window.category_list.item(index).text()
            for index in range(window.category_list.count())
        ]
        assert "Providers" in categories
        assert "Assistant" not in categories
        window.category_list.setCurrentRow(providers_row(window))
        assert window.stack.currentWidget() is window.stack.widget(providers_row(window))
        assert "llm.history_limit" in window.setting_widgets
        assert "llm.provider" in window.setting_widgets
    finally:
        close_window(window)


def test_providers_page_lists_existing_profiles(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        editor = window.setting_widgets["llm.profiles"]
        names = editor.profile_names()
        assert names == ["zai-coding", "local-coder"]
        profile = editor.profile("local-coder")
        assert profile["provider"] == "ollama"
        assert profile["model"] == "qwen2.5-coder:7b"
        assert profile["endpoint"] == "http://127.0.0.1:11434"
        assert profile["api_key"] == ""
    finally:
        close_window(window)


def test_profile_editor_edits_and_saves_profiles(tmp_path):
    window, config_path = make_settings_window(tmp_path)
    try:
        editor = window.setting_widgets["llm.profiles"]
        editor.upsert_profile(
            {"name": "zai-coding", "provider": "openrouter", "model": "z-ai/glm-4.7",
             "endpoint": "", "api_key": "sk-test-123"}
        )
        editor.upsert_profile(
            {"name": "cloud-fallback", "provider": "anthropic", "model": "",
             "endpoint": "", "api_key": ""}
        )
        editor.select_profile("local-coder")
        editor.remove_selected()
        window.save_settings()
        text = config_path.read_text(encoding="utf-8")
        assert 'name = "zai-coding"' in text
        assert 'model = "z-ai/glm-4.7"' in text
        assert 'api_key = "sk-test-123"' in text
        assert 'name = "cloud-fallback"' in text
        assert 'provider = "anthropic"' in text
        assert 'name = "local-coder"' not in text
    finally:
        close_window(window)


def test_profile_api_key_field_is_masked(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        editor = window.setting_widgets["llm.profiles"]
        editor.select_profile("zai-coding")
        key_field = editor.key_field()
        assert isinstance(key_field, QLineEdit)
        assert key_field.echoMode() == QLineEdit.EchoMode.Password
    finally:
        close_window(window)


@pytest.mark.parametrize(
    "profile",
    [
        {"name": "default", "provider": "ollama", "model": "", "endpoint": "", "api_key": ""},
        {"name": "  ", "provider": "ollama", "model": "", "endpoint": "", "api_key": ""},
    ],
)
def test_invalid_profile_edits_are_rejected_and_config_untouched(tmp_path, profile):
    window, config_path = make_settings_window(tmp_path)
    before = config_path.read_text(encoding="utf-8")
    try:
        editor = window.setting_widgets["llm.profiles"]
        editor.upsert_profile(dict(profile))
        window.save_settings()
        assert window.feedback_label.text().startswith("Settings were not saved:")
        assert config_path.read_text(encoding="utf-8") == before
    finally:
        close_window(window)


def test_duplicate_profile_names_are_rejected(tmp_path):
    window, config_path = make_settings_window(tmp_path)
    before = config_path.read_text(encoding="utf-8")
    try:
        profiles = window.setting_widgets["llm.profiles"].profiles()
        duplicate = dict(profiles[0])
        duplicate["provider"] = "anthropic"
        unknown = {"name": "bad-provider", "provider": "zai", "model": "",
                   "endpoint": "", "api_key": ""}
        from zara.desktop.preferences import SettingsValidationError

        with pytest.raises(SettingsValidationError):
            window.document.set_llm_profiles([profiles[0], duplicate])
        with pytest.raises(SettingsValidationError):
            window.document.set_llm_profiles([unknown])
        assert config_path.read_text(encoding="utf-8") == before
    finally:
        close_window(window)


def test_provider_model_presets_follow_profiles(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        provider_combo = window.setting_widgets["llm.provider"]
        provider_combo.setCurrentIndex(provider_combo.findData("openrouter"))
        model_combo = window.setting_widgets["llm.model"]
        choices = [model_combo.itemData(i) for i in range(model_combo.count())]
        assert "z-ai/glm-4.6" in choices
    finally:
        close_window(window)


# ---------------------------------------------------------------------------
# PinConversation command path


class StubPinBackend(RuntimeBackend):
    def __init__(self, error: Optional[Exception] = None):
        self.error = error
        self.pins: list[tuple[str, str, Optional[str]]] = []
        self.snapshots: list[str] = []

    def pin_conversation_provider(self, conversation_id, provider, model=None):
        if self.error is not None:
            raise self.error
        self.pins.append((conversation_id, provider, model))
        return provider, model

    def conversation_pin(self, conversation_id):
        self.snapshots.append(conversation_id)
        return {
            "provider": "ollama",
            "model": "llama3.2",
            "endpoint": "http://127.0.0.1:11434",
            "key_source": "none",
        }


def build_host(backend):
    host = RuntimeHost(lambda: backend, publisher=lambda _event: None)
    host.start().result(timeout=5)
    return host


def stop_host(host):
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def test_pin_conversation_command_validates_input():
    command = PinConversation(conversation_id="c1", provider="ollama", model="llama3.2")
    assert command.model == "llama3.2"
    assert PinConversation(conversation_id="c1", provider="anthropic").model is None
    with pytest.raises(ValueError):
        PinConversation(conversation_id="", provider="ollama")
    with pytest.raises(ValueError):
        PinConversation(conversation_id="c1", provider="zai")
    with pytest.raises(ValueError):
        PinConversation(conversation_id="c1", provider="ollama", model="bad\nmodel")


def test_host_pins_the_requested_conversation_only():
    backend = StubPinBackend()
    host = build_host(backend)
    try:
        receipt = host.submit(
            PinConversation(conversation_id="chat-a", provider="ollama", model="qwen2.5")
        ).result(timeout=5)
        assert isinstance(receipt, PinConversationReceipt)
        assert receipt.applied is True
        assert (receipt.provider, receipt.model) == ("ollama", "qwen2.5")
        assert backend.pins == [("chat-a", "ollama", "qwen2.5")]

        snapshot = host.submit(
            PinConversation(conversation_id="chat-b", provider="openrouter")
        ).result(timeout=5)
        assert snapshot.applied is True
        assert backend.pins[-1] == ("chat-b", "openrouter", None)
    finally:
        stop_host(host)


def test_host_pin_failure_receipt_is_actionable():
    backend = StubPinBackend(error=ProviderSelectionError("ANTHROPIC_API_KEY is not set"))
    host = build_host(backend)
    try:
        receipt = host.submit(
            PinConversation(conversation_id="chat-a", provider="anthropic")
        ).result(timeout=5)
        assert receipt.applied is False
        assert "ANTHROPIC_API_KEY" in receipt.error
        assert receipt.provider == "anthropic"
    finally:
        stop_host(host)


def test_host_pin_unsupported_backend_receipt():
    host = build_host(RuntimeBackend())
    try:
        receipt = host.submit(
            PinConversation(conversation_id="chat-a", provider="ollama")
        ).result(timeout=5)
        assert receipt.applied is False
        assert "not available" in receipt.error
    finally:
        stop_host(host)


def test_langgraph_backend_pin_delegates_to_manager(monkeypatch, tmp_path):
    class StubManager:
        def __init__(self):
            self.calls: list[tuple] = []

        def pin_conversation(self, conversation_id, provider, model=None):
            self.calls.append((conversation_id, provider, model))
            return provider, "resolved-model"

        def conversation_snapshot(self, conversation_id):
            return {
                "provider": "openrouter",
                "model": "z-ai/glm-4.6",
                "endpoint": "https://openrouter.ai/api/v1",
                "key_source": "env:OPENROUTER_API_KEY",
            }

    manager = StubManager()
    backend = LangGraphRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    provider, model = backend.pin_conversation_provider("chat-a", "openrouter", "z-ai/glm-4.6")
    assert (provider, model) == ("openrouter", "resolved-model")
    assert manager.calls == [("chat-a", "openrouter", "z-ai/glm-4.6")]
    snapshot = backend.conversation_pin("chat-a")
    assert snapshot["key_source"] == "env:OPENROUTER_API_KEY"


# ---------------------------------------------------------------------------
# Chat window wiring


class RecordingBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self):
        super().__init__()
        self.commands: list[object] = []

    def submit(self, command):
        self.commands.append(command)


def make_chat_window(tmp_path):
    qt_app()
    bridge = RecordingBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "pin.db")))
    window = FullChatWindow(bridge, service)
    window.show()
    qt_app().processEvents()
    return bridge, window


def pin_receipt(command, *, applied=True, provider="ollama", model="llama3.2",
                endpoint="http://127.0.0.1:11434", key_source="none", error=""):
    return PinConversationReceipt(
        request_id=command.request_id,
        detail="conversation pinned" if applied else "pin rejected",
        conversation_id=command.conversation_id,
        provider=provider,
        model=model,
        endpoint=endpoint,
        key_source=key_source,
        applied=applied,
        error=error,
    )


def test_gadget_selection_pins_current_conversation(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        window.pin_current_conversation("ollama", "llama3.2")
        pins = [c for c in bridge.commands if isinstance(c, PinConversation)]
        assert len(pins) == 1
        assert pins[0].conversation_id == window.current_conversation_id
        assert (pins[0].provider, pins[0].model) == ("ollama", "llama3.2")
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app().processEvents()


def test_pin_receipt_updates_label_with_snapshot_truth(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        command = window.pin_current_conversation("openrouter", "z-ai/glm-4.6")
        window.handle_command_completed(
            pin_receipt(
                command, provider="openrouter", model="z-ai/glm-4.6",
                endpoint="https://openrouter.ai/api/v1",
                key_source="env:OPENROUTER_API_KEY",
            )
        )
        text = window.provider_label.text()
        assert "openrouter" in text
        assert "z-ai/glm-4.6" in text
        assert "https://openrouter.ai/api/v1" in text
        assert "env:OPENROUTER_API_KEY" in text
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app().processEvents()


def test_failed_pin_shows_error_and_keeps_prior_label(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        command = window.pin_current_conversation("anthropic", "claude-sonnet-4-20250514")
        window.handle_command_completed(
            pin_receipt(command, applied=False, provider="anthropic",
                        model="claude-sonnet-4-20250514", endpoint="", key_source="",
                        error="ANTHROPIC_API_KEY is not set")
        )
        assert "ANTHROPIC_API_KEY" in window.command_error_label.text()
        assert window.command_error_label.isVisible()
        assert "anthropic" not in window.provider_label.text().split(":")[-1].lower() or \
            "runtime default" in window.provider_label.text() or "ollama" in window.provider_label.text()
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app().processEvents()


def test_pin_receipt_for_other_conversation_does_not_touch_label(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        window.pin_current_conversation("ollama", "llama3.2")
        command = window.pin_current_conversation("ollama", "qwen2.5")
        before = window.provider_label.text()
        window.handle_command_completed(
            pin_receipt(command, applied=False, provider="ollama", model="qwen2.5",
                        endpoint="", key_source="", error="boom",
                        )
        )
        other = PinConversationReceipt(
            request_id="not-ours",
            detail="conversation pinned",
            conversation_id="some-other-chat",
            provider="anthropic",
            model="claude",
            endpoint="https://api.anthropic.com",
            key_source="config",
            applied=True,
        )
        window.handle_command_completed(other)
        assert window.provider_label.text() in {before, before.replace("llama3.2", "llama3.2")}
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app().processEvents()


def test_loading_conversation_requests_its_pin_snapshot(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        bridge.commands.clear()
        window.load_conversation(window.current_conversation_id)
        requests = [c for c in bridge.commands if isinstance(c, RequestConversationPin)]
        assert len(requests) == 1
        assert requests[0].conversation_id == window.current_conversation_id
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app().processEvents()


# ---------------------------------------------------------------------------
# Provider catalog follows profiles


class ProfileCatalogConfig:
    def __init__(self, tmp_path):
        self.config_dir = tmp_path
        self._llm = {
            "provider": "ollama",
            "profiles": [
                {"name": "zai-coding", "provider": "openrouter", "model": "z-ai/glm-4.6"},
                {"name": "sonnet", "provider": "anthropic", "model": "claude-sonnet-4-20250514"},
                {"name": "local", "provider": "ollama", "model": "llama3.2"},
            ],
        }

    def get_llm_config(self):
        return dict(self._llm)

    def get_section(self, name):
        if name == "agent":
            return {"conversation_timeout": 60}
        if name == "llm":
            return dict(self._llm)
        return {}

    def list_llm_profiles(self):
        from zara.llm_providers import list_llm_profiles

        return list_llm_profiles(dict(self._llm))


def test_provider_catalog_models_come_from_profiles(tmp_path):
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)
    manager.config = ProfileCatalogConfig(tmp_path)
    manager._provider_selection = ("ollama", None)
    entries, active, _model = manager.provider_catalog()
    assert isinstance(entries[0], ProviderCatalogEntry)
    by_provider = {entry.id: entry.models for entry in entries}
    assert by_provider["openrouter"] == ("z-ai/glm-4.6",)
    assert by_provider["anthropic"] == ("claude-sonnet-4-20250514",)
    assert "llama3.2" in by_provider["ollama"]
    assert active == "ollama"


def test_provider_catalog_without_profiles_keeps_static_catalog(tmp_path):
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)
    manager.config = ProfileCatalogConfig(tmp_path)
    manager.config._llm = {"provider": "ollama"}
    manager._provider_selection = ("ollama", None)
    _entries, _active, _model = manager.provider_catalog()
    by_provider = {entry.id: entry.models for entry in _entries}
    assert by_provider["openrouter"] != ("",)
    assert any(by_provider["ollama"])
