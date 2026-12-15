from __future__ import annotations

import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import Qt
from PySide6.QtTest import QTest
from PySide6.QtWidgets import QApplication

from zara.agent.context import ContextUsageSnapshot
from zara.database import DatabaseManager
from zara.desktop.chat_widgets import ContextMeter
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.windows import QuickCopilotWindow
from zara.runtime.commands import (
    CompactContext,
    CommandReceipt,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchContextUsage,
    SetContextAutoCompact,
)
from t.test_quick_copilot import FakeBridge, app


@pytest.fixture(autouse=True)
def _ensure_qapplication():
    app()


def supported_snapshot(**overrides) -> ContextUsageSnapshot:
    values = dict(
        used_tokens=2000,
        budget_tokens=8000,
        auto_compact=True,
        auto_compact_threshold=0.5,
        compaction_supported=True,
        active_conversation_id="conv-1",
    )
    values.update(overrides)
    return ContextUsageSnapshot(**values)


def projection_snapshot() -> ContextUsageSnapshot:
    return ContextUsageSnapshot(
        used_tokens=0,
        budget_tokens=0,
        auto_compact=False,
        auto_compact_threshold=0.0,
        compaction_supported=False,
        active_conversation_id="",
    )


def make_window(tmp_path) -> tuple[QApplication, QuickCopilotWindow, FakeBridge]:
    qt_app = app()
    bridge = FakeBridge()
    database = DatabaseManager(tmp_path / "meter.db")
    window = QuickCopilotWindow(
        bridge,
        ConversationService(ConversationStore(database)),
        settings=None,
    )
    return qt_app, window, bridge


def dispose(window: QuickCopilotWindow) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def test_meter_renders_percentage_with_absolute_numbers():
    meter = ContextMeter()
    meter.set_usage(supported_snapshot())
    assert meter.text() == "25%"
    tooltip = meter.toolTip()
    assert "2,000" in tooltip and "8,000" in tooltip
    assert "Auto-compact on" in tooltip
    assert meter.isEnabled()


def test_meter_reports_the_auto_off_state():
    meter = ContextMeter()
    meter.set_usage(supported_snapshot(auto_compact=False))
    assert "Auto-compact off" in meter.toolTip()
    assert meter.property("autoCompact") is False


def test_meter_shows_an_honest_empty_state_without_data():
    meter = ContextMeter()
    assert meter.text() == "–"
    meter.set_usage(None)
    assert meter.text() == "–"
    meter.set_usage(projection_snapshot())
    assert meter.text() == "–"
    assert not meter.isEnabled()
    assert "projection" in meter.toolTip().lower()


def test_meter_right_click_requests_the_auto_toggle(qtbot=None):
    qt_app = app()
    meter = ContextMeter()
    meter.set_usage(supported_snapshot())
    toggles = []
    meter.auto_compact_toggled.connect(lambda: toggles.append(True))
    QTest.mousePress(meter, Qt.MouseButton.RightButton)
    QTest.mouseRelease(meter, Qt.MouseButton.RightButton)
    qt_app.processEvents()
    assert toggles == [True]


def test_meter_right_click_is_inert_while_disabled():
    qt_app = app()
    meter = ContextMeter()
    meter.set_usage(projection_snapshot())
    toggles = []
    meter.auto_compact_toggled.connect(lambda: toggles.append(True))
    QTest.mousePress(meter, Qt.MouseButton.RightButton)
    QTest.mouseRelease(meter, Qt.MouseButton.RightButton)
    qt_app.processEvents()
    assert toggles == []


def test_window_hosts_the_meter_and_compaction_button_in_the_composer_row(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        assert window.context_meter.objectName() == "zaraContextMeter"
        assert window.context_compact_button.accessibleName() == "Compact conversation context"
        row = None
        layout = window.composer_shell.layout()
        for index in range(layout.count()):
            candidate = layout.itemAt(index).layout()
            if candidate is not None and candidate.indexOf(window.context_meter) >= 0:
                row = candidate
        assert row is not None, "meter must live in the composer row"
        assert row.indexOf(window.context_meter) < row.indexOf(window.composer)
        assert row.indexOf(window.context_compact_button) < row.indexOf(window.composer)
    finally:
        dispose(window)


def test_compact_button_submits_a_conversation_scoped_compaction(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        window.context_compact_button.click()
        qt_app.processEvents()
        compacts = [
            command for command in bridge.commands if isinstance(command, CompactContext)
        ]
        assert len(compacts) == 1
        assert compacts[0].conversation_id == window.current_conversation_id
    finally:
        dispose(window)


def test_meter_right_click_toggles_auto_compaction(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        window.apply_context_usage(supported_snapshot(
            auto_compact=True, active_conversation_id=window.current_conversation_id,
        ))
        QTest.mouseClick(window.context_meter, Qt.MouseButton.RightButton)
        qt_app.processEvents()
        toggles = [
            command for command in bridge.commands if isinstance(command, SetContextAutoCompact)
        ]
        assert len(toggles) == 1
        assert toggles[0].enabled is False
    finally:
        dispose(window)


def test_usage_receipts_drive_the_meter(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        command = FetchContextUsage(conversation_id=window.current_conversation_id)
        window.handle_command_completed(ContextUsageReceipt(
            request_id=command.request_id,
            snapshot=supported_snapshot(
                active_conversation_id=window.current_conversation_id
            ),
        ))
        qt_app.processEvents()
        assert window.context_meter.text() == "25%"
        assert window._context_usage.active_conversation_id == window.current_conversation_id
    finally:
        dispose(window)


def test_projection_runtime_disables_compaction_honestly(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        command = FetchContextUsage(conversation_id=window.current_conversation_id)
        window.handle_command_completed(ContextUsageReceipt(
            request_id=command.request_id, snapshot=projection_snapshot(),
        ))
        qt_app.processEvents()
        assert not window.context_compact_button.isEnabled()
        assert not window.context_meter.isEnabled()
    finally:
        dispose(window)


def test_completed_turn_triggers_a_usage_refresh(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        window.composer.setPlainText("meter refresh please")
        window.submit_current_text()
        qt_app.processEvents()
        submit = bridge.commands[-1]
        assert submit.__class__.__name__ == "SubmitTurn"
        window.conversations.bind_receipt(
            CommandReceipt(request_id=submit.request_id, turn_id="turn-meter")
        )
        window.sync_from_shared_state()
        assert window._turn_was_active
        from zara.runtime import events

        window.conversations.apply_event(events.AgentCompleted(
            turn_id="turn-meter", conversation_id=conversation_id, label="agent", success=True,
        ))
        window.sync_from_shared_state()
        fetches = [
            command for command in bridge.commands if isinstance(command, FetchContextUsage)
        ]
        assert len(fetches) >= 1
    finally:
        dispose(window)


def emit(bridge: FakeBridge, event) -> None:
    bridge.runtime_event.emit(SimpleNamespace(event=event))
    app().processEvents()


def test_compaction_receipt_updates_the_meter_and_state(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        window.context_compact_button.click()
        qt_app.processEvents()
        compact = bridge.commands[-1]
        window.handle_command_completed(ContextCompactedReceipt(
            request_id=compact.request_id,
            snapshot=supported_snapshot(
                used_tokens=1000, active_conversation_id=window.current_conversation_id
            ),
            changed=True,
            before_tokens=9000,
            after_tokens=1000,
        ))
        qt_app.processEvents()
        assert window.context_meter.text() == "12%"
        assert window.context_compact_button.isEnabled()
    finally:
        dispose(window)


def test_toggle_receipt_persists_the_meter_state(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        window.apply_context_usage(supported_snapshot(
            auto_compact=True, active_conversation_id=window.current_conversation_id,
        ))
        QTest.mouseClick(window.context_meter, Qt.MouseButton.RightButton)
        qt_app.processEvents()
        toggle = bridge.commands[-1]
        window.handle_command_completed(ContextAutoCompactReceipt(
            request_id=toggle.request_id,
            snapshot=supported_snapshot(
                auto_compact=False, active_conversation_id=window.current_conversation_id
            ),
        ))
        qt_app.processEvents()
        assert window._context_usage.auto_compact is False
        assert "Auto-compact off" in window.context_meter.toolTip()
    finally:
        dispose(window)


def test_snapshot_for_a_foreign_conversation_is_not_applied(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        window.apply_context_usage(
            supported_snapshot(active_conversation_id="conv-other")
        )
        qt_app.processEvents()
        assert window.context_meter.text() == "–"
    finally:
        dispose(window)


def test_window_primes_usage_once_the_client_is_ready(tmp_path):
    qt_app, window, bridge = make_window(tmp_path)
    try:
        from zara.desktop.state import DesktopRuntimeState, DesktopStatus

        window.set_status(DesktopStatus(DesktopRuntimeState.IDLE, "Zara is ready"))
        qt_app.processEvents()
        fetches = [
            command for command in bridge.commands if isinstance(command, FetchContextUsage)
        ]
        assert len(fetches) == 1
    finally:
        dispose(window)
