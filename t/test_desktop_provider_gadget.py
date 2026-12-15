"""Provider gadget in the desktop prompt area (issue #619)."""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication

from zara.desktop.chat_widgets import ProviderMenuButton
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.database import DatabaseManager
from zara.desktop.state import INITIAL_STATUS, DesktopRuntimeState, DesktopStatus
from zara.desktop.windows import CopilotWindow
from zara.desktop.windows.chat import FullChatWindow
from zara.llm import ProviderCatalogEntry, ProviderSelectionError
from zara.runtime.commands import (
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    RequestProviderCatalog,
    SelectProvider,
)


def qt_app():
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


class RecordingBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self):
        super().__init__()
        self.commands: list[object] = []

    def submit(self, command):
        self.commands.append(command)


CATALOG = (
    ProviderCatalogEntry(id="anthropic", requires_key=True, models=("claude-sonnet-4-20250514",)),
    ProviderCatalogEntry(id="ollama", requires_key=False, models=("llama3.2", "qwen2.5")),
)


def test_gadget_menu_lists_providers_models_and_marks_active():
    application = qt_app()
    gadget = ProviderMenuButton()
    assert gadget.icon().isNull() is False
    gadget.set_catalog(CATALOG, active_provider="ollama", active_model="qwen2.5")
    assert gadget.accessibleName().startswith("Model")
    assert "ollama" in gadget.toolTip()
    assert "qwen2.5" in gadget.toolTip()

    menu = gadget.build_menu()
    texts = [action.text() for action in menu.actions() if action.text()]
    assert any("Anthropic" in text for text in texts)
    assert any("Ollama" in text for text in texts)
    assert any("qwen2.5" in text for text in texts)
    active = next(a for a in menu.actions() if a.text() == "qwen2.5")
    assert active.isChecked()
    inactive = next(a for a in menu.actions() if a.text() == "llama3.2")
    assert not inactive.isChecked()
    requires_key = next(a for a in menu.actions() if "claude-sonnet-4-20250514" in a.text())
    assert requires_key.isEnabled()


def test_gadget_emits_provider_selection():
    application = qt_app()
    gadget = ProviderMenuButton()
    selections: list[tuple[str, str]] = []
    gadget.provider_selected.connect(lambda provider, model: selections.append((provider, model)))
    gadget.set_catalog(CATALOG, active_provider="ollama", active_model="qwen2.5")
    menu = gadget.build_menu()
    next(a for a in menu.actions() if a.text() == "llama3.2").trigger()
    assert selections == [("ollama", "llama3.2")]
    menu = gadget.build_menu()
    next(
        a
        for a in menu.actions()
        if a.text() == "claude-sonnet-4-20250514"
    ).trigger()
    assert selections[-1] == ("anthropic", "claude-sonnet-4-20250514")


def test_gadget_without_catalog_is_honest():
    application = qt_app()
    gadget = ProviderMenuButton()
    assert "unavailable" in gadget.toolTip().lower()
    menu = gadget.build_menu()
    assert all(not action.isEnabled() for action in menu.actions() if action.text())


READY_STATUS = DesktopStatus(DesktopRuntimeState.IDLE, "Zara is ready")


def make_copilot(tmp_path):
    application = qt_app()
    bridge = RecordingBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "provider.db")))
    window = CopilotWindow(bridge, service)
    window.show()
    application.processEvents()
    return application, bridge, window


def close_window(window) -> None:
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def test_copilot_window_wires_the_gadget_and_fetches_catalog(tmp_path):
    application, bridge, window = make_copilot(tmp_path)
    try:
        assert not window.provider_gadget.isHidden()
        assert bridge.commands == []
        window.set_status(READY_STATUS)
        assert any(isinstance(command, RequestProviderCatalog) for command in bridge.commands)
        window.handle_command_completed(
            ProviderCatalogReceipt(
                request_id="cat-1",
                providers=CATALOG,
                active_provider="ollama",
                active_model="llama3.2",
            )
        )
        assert window.provider_gadget.build_menu() is not None
        assert "ollama" in window.provider_gadget.toolTip()
    finally:
        close_window(window)


def test_gadget_open_refreshes_only_until_first_catalog(tmp_path):
    application, bridge, window = make_copilot(tmp_path)
    try:
        window.set_status(READY_STATUS)
        submitted = len([c for c in bridge.commands if isinstance(c, RequestProviderCatalog)])
        assert submitted == 1
        window.handle_command_completed(
            ProviderCatalogReceipt(
                request_id="cat-1", providers=CATALOG, active_provider="ollama", active_model="llama3.2"
            )
        )
        window.provider_gadget.build_menu()
        assert len([c for c in bridge.commands if isinstance(c, RequestProviderCatalog)]) == 1
    finally:
        close_window(window)


def test_copilot_window_selection_submits_and_receipt_updates_state(tmp_path):
    application, bridge, window = make_copilot(tmp_path)
    try:
        window.handle_command_completed(
            ProviderCatalogReceipt(
                request_id="cat-1",
                providers=CATALOG,
                active_provider="ollama",
                active_model="llama3.2",
            )
        )
        window.select_provider("ollama", "qwen2.5")
        selection = next(
            command for command in bridge.commands if isinstance(command, SelectProvider)
        )
        assert (selection.provider, selection.model) == ("ollama", "qwen2.5")

        window.handle_command_completed(
            ProviderSelectionReceipt(
                request_id=selection.request_id,
                provider="ollama",
                model="qwen2.5",
                applied=True,
            )
        )
        assert "qwen2.5" in window.provider_gadget.toolTip()

        failure = window.select_provider("anthropic", "claude-sonnet-4-20250514")
        assert failure is not None
        failure_receipt = ProviderSelectionReceipt(
            request_id=failure.request_id,
            provider="anthropic",
            model="",
            applied=False,
            error="ANTHROPIC_API_KEY is not set",
        )
        window.handle_command_completed(failure_receipt)
        assert window.provider_gadget.toolTip().startswith("Model: ollama")
    finally:
        close_window(window)


def test_full_chat_window_wires_the_gadget(tmp_path):
    application = qt_app()
    bridge = RecordingBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "provider-full.db")))
    window = FullChatWindow(bridge, service)
    window.show()
    application.processEvents()
    try:
        assert not window.provider_gadget.isHidden()
        window.handle_command_completed(
            ProviderCatalogReceipt(
                request_id="cat-2",
                providers=CATALOG,
                active_provider="openai",
                active_model="gpt-4o",
            )
        )
        assert "gpt-4o" in window.provider_gadget.toolTip()
    finally:
        close_window(window)


def test_selection_failure_via_bridge_updates_error_and_keeps_state(tmp_path):
    application, bridge, window = make_copilot(tmp_path)
    try:
        window.handle_command_completed(
            ProviderCatalogReceipt(
                request_id="cat-1",
                providers=CATALOG,
                active_provider="ollama",
                active_model="llama3.2",
            )
        )
        command = window.select_provider("anthropic", "claude-sonnet-4-20250514")
        window.handle_command_failed(command.request_id, "ANTHROPIC_API_KEY is not set")
        assert window.command_error_label.text() == "ANTHROPIC_API_KEY is not set"
        assert window.provider_gadget.toolTip().startswith("Model: ollama")
        window.handle_command_failed(command.request_id, "late duplicate")
        assert window.command_error_label.text() == "ANTHROPIC_API_KEY is not set"
    finally:
        close_window(window)


def test_selection_error_message_is_actionable():
    error = ProviderSelectionError("ANTHROPIC_API_KEY is not set")
    assert "ANTHROPIC_API_KEY" in str(error)
