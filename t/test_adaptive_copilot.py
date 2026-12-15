from __future__ import annotations

import concurrent.futures
import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, QPoint, QRect, QSettings, Qt, Signal
from PySide6.QtTest import QTest
from PySide6.QtWidgets import QApplication

from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.windows import CopilotPresentation, CopilotWindow


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


class FakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self) -> None:
        super().__init__()
        self.commands = []

    def submit(self, command):
        self.commands.append(command)
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future


def make_window(tmp_path, *, settings: QSettings | None = None):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "adaptive-copilot.db"))
    )
    window = CopilotWindow(bridge, service, settings=settings)  # type: ignore[arg-type]
    qt_app.processEvents()
    return qt_app, bridge, service, window


def dispose(window: CopilotWindow) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()



def assert_no_runtime_mutations(bridge) -> None:
    """History browsing and presentation switches never submit mutations."""
    from zara.runtime.commands import CancelTurn, CompactContext, SetContextAutoCompact, SubmitTurn

    assert not [
        command
        for command in bridge.commands
        if isinstance(command, (SubmitTurn, CancelTurn, CompactContext, SetContextAutoCompact))
    ]

def test_presentation_transition_preserves_one_renderer_state(tmp_path):
    qt_app, bridge, service, window = make_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(
            conversation_id,
            "existing message",
            request_id="adaptive-existing-message",
        )
        window.sync_from_shared_state()
        qt_app.processEvents()
        message_widgets = window.message_widgets
        assert message_widgets

        window.composer.setPlainText("draft survives mode changes")
        assert window.presentation is CopilotPresentation.COMPACT

        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()
        assert window.presentation is CopilotPresentation.EXPANDED
        assert window.current_conversation_id == conversation_id
        assert window.composer.toPlainText() == "draft survives mode changes"
        assert window.message_widgets == message_widgets

        window.set_presentation(CopilotPresentation.COMPACT)
        qt_app.processEvents()
        assert window.presentation is CopilotPresentation.COMPACT
        assert window.current_conversation_id == conversation_id
        assert window.composer.toPlainText() == "draft survives mode changes"
        assert window.message_widgets == message_widgets
        assert_no_runtime_mutations(bridge)
    finally:
        dispose(window)


def test_repeated_presentation_transition_keeps_same_widget_instance(tmp_path):
    qt_app, _, _, window = make_window(tmp_path)
    try:
        identity = id(window)
        for _ in range(4):
            window.set_presentation(CopilotPresentation.EXPANDED)
            window.set_presentation(CopilotPresentation.COMPACT)
            qt_app.processEvents()
        assert id(window) == identity
    finally:
        dispose(window)


def test_canonical_copilot_projects_complete_conversation_in_both_modes(tmp_path):
    qt_app, _, service, window = make_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        expected_ids = []
        for index in range(9):
            message, _ = service.add_user_message(
                conversation_id,
                f"message {index}",
                request_id=f"adaptive-message-{index}",
            )
            expected_ids.append(message.id)

        window.sync_from_shared_state()
        qt_app.processEvents()
        assert list(window.message_widgets) == expected_ids

        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()
        assert list(window.message_widgets) == expected_ids

        window.set_presentation(CopilotPresentation.COMPACT)
        qt_app.processEvents()
        assert list(window.message_widgets) == expected_ids
    finally:
        dispose(window)


def test_expanded_history_search_selection_and_rename_use_same_renderer(tmp_path):
    qt_app, bridge, service, window = make_window(tmp_path)
    try:
        original_id = window.current_conversation_id
        service.rename_conversation(original_id, "Original chat")
        target = service.create_conversation(title="Target history chat")
        service.add_user_message(
            target.conversation.id,
            "history target message",
            request_id="history-target-message",
        )

        assert window.presentation is CopilotPresentation.COMPACT
        assert window.history_panel.isHidden()

        identity = id(window)
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.refresh_history("Target history")
        qt_app.processEvents()

        assert not window.history_panel.isHidden()
        assert window.history_list.count() == 1
        item = window.history_list.item(0)
        assert item.text() == "Target history chat"
        window.history_list.itemActivated.emit(item)
        qt_app.processEvents()

        assert id(window) == identity
        assert window.current_conversation_id == target.conversation.id
        assert_no_runtime_mutations(bridge)

        window.rename_current("Renamed in Copilot")
        qt_app.processEvents()
        assert service.get_state(target.conversation.id).conversation.title == "Renamed in Copilot"
        assert window.title_label.text() == "Renamed in Copilot"

        window.set_presentation(CopilotPresentation.COMPACT)
        qt_app.processEvents()
        assert window.history_panel.isHidden()
        assert window.current_conversation_id == target.conversation.id
    finally:
        dispose(window)


def test_new_chat_immediately_clears_stale_messages_and_selects_new_history(tmp_path):
    qt_app, bridge, service, window = make_window(tmp_path)
    try:
        previous_id = window.current_conversation_id
        previous_message, _ = service.add_user_message(
            previous_id,
            "This must disappear immediately.",
            request_id="stale-before-new-chat",
        )
        window.sync_from_shared_state()
        assert previous_message.id in window.message_widgets

        window.set_presentation(CopilotPresentation.EXPANDED)
        assert window.new_chat_button.isHidden()
        assert not window.sidebar_new_chat_button.isHidden()
        window.sidebar_new_chat_button.click()
        qt_app.processEvents()

        assert window.current_conversation_id != previous_id
        assert window.message_widgets == {}
        assert not window.empty_state.isHidden()
        assert window.title_label.text() == "New chat"
        assert window.history_list.currentItem() is not None
        assert window.history_list.currentItem().data(Qt.ItemDataRole.UserRole) == window.current_conversation_id
        assert_no_runtime_mutations(bridge)
    finally:
        dispose(window)


def test_composer_starts_compact_and_grows_only_for_multiline_text(tmp_path):
    qt_app, _, _, window = make_window(tmp_path)
    try:
        window.resize(680, 460)
        window.show()
        qt_app.processEvents()
        compact_height = window.composer.height()

        assert compact_height <= 56
        window.composer.setPlainText("one\ntwo\nthree\nfour")
        qt_app.processEvents()
        assert compact_height < window.composer.height() <= window.composer.maximumHeight()
    finally:
        dispose(window)


def test_short_messages_remain_compact_bubbles_without_large_blank_rows(tmp_path):
    qt_app, _, service, window = make_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        for index, text in enumerate(("First short message", "Second short message")):
            service.add_user_message(
                conversation_id,
                text,
                request_id=f"compact-row-{index}",
            )
        window.sync_from_shared_state()
        window.resize(680, 460)
        window.show()
        qt_app.processEvents()

        widgets = list(window.message_widgets.values())
        assert len(widgets) == 2
        assert all(widget.bubble.objectName() == "zaraMessageBubble" for widget in widgets)
        assert all(widget.height() < 96 for widget in widgets)
    finally:
        dispose(window)


def test_compact_and_expanded_geometry_are_saved_and_restored_independently(tmp_path):
    settings = QSettings(str(tmp_path / "copilot.ini"), QSettings.Format.IniFormat)
    qt_app, _, _, window = make_window(tmp_path, settings=settings)
    try:
        compact = QRect(24, 28, 520, 360)
        # Expanded windows live above the 1040px three-column floor, and the
        # saved geometry must be one the floor and the screen both honor.
        expanded = QRect(12, 46, 1040, 520)

        window.setGeometry(compact)
        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()

        window.setGeometry(expanded)
        window.set_presentation(CopilotPresentation.COMPACT)
        qt_app.processEvents()
        assert window.geometry() == compact

        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()
        assert window.geometry() == expanded

        compact_saved = settings.value("desktop/copilot/compact-geometry")
        expanded_saved = settings.value("desktop/copilot/expanded-geometry")
        assert compact_saved == compact
        assert expanded_saved == expanded
    finally:
        dispose(window)


def test_expanded_history_is_a_summoned_palette_overlay(tmp_path):
    qt_app, _, _, window = make_window(tmp_path)
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.resize(960, 700)
        window.show()
        qt_app.processEvents()

        # The palette is summoned as an overlay; the docked panel follows
        # its own persisted visibility (integration synthesis of 375 + 371).
        assert not window._history_palette_open

        window.toggle_history_palette()
        qt_app.processEvents()

        def window_rect(widget) -> QRect:
            origin = widget.mapTo(window, QPoint(0, 0))
            return QRect(origin, widget.size())

        palette_rect = window_rect(window.history_panel)
        message_rect = window_rect(window.message_scroll)
        composer_rect = window_rect(window.composer_shell)

        assert palette_rect.width() == 300, "the docked sidebar stays a lean 300px column"
        # Floats above the stream instead of stealing viewport width.
        assert palette_rect.top() <= message_rect.bottom()
        assert palette_rect.bottom() >= message_rect.top()
        assert message_rect.width() > palette_rect.width()
        # The composer stays visible and unobscured.
        assert not window.composer_shell.isHidden()
        assert not palette_rect.intersects(composer_rect)

        # Escape dismisses the palette; the docked panel state is untouched.
        QTest.keyClick(window.search_edit, Qt.Key.Key_Escape)
        qt_app.processEvents()
        assert not window._history_palette_open
    finally:
        dispose(window)


def test_history_panel_toggle_hides_and_restores_from_header(tmp_path):
    settings = QSettings(str(tmp_path / "toggle.ini"), QSettings.Format.IniFormat)
    qt_app, _, _, window = make_window(tmp_path, settings=settings)
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.show()
        qt_app.processEvents()

        assert window.history_panel.isVisibleTo(window)
        assert window.history_toggle_button.isVisibleTo(window)
        assert window.history_toggle_button.text() == "Hide history"

        window.history_toggle_button.click()
        qt_app.processEvents()
        assert not window.history_panel.isVisibleTo(window)
        assert window.history_toggle_button.text() == "Show history"
        assert not settings.value("desktop/copilot/history-panel-visible", True, type=bool)

        window.history_toggle_button.click()
        qt_app.processEvents()
        assert window.history_panel.isVisibleTo(window)
        assert window.history_toggle_button.text() == "Hide history"
    finally:
        dispose(window)


def test_hidden_history_panel_is_restored_hidden_in_next_expanded_window(tmp_path):
    settings = QSettings(str(tmp_path / "persist.ini"), QSettings.Format.IniFormat)
    qt_app, _, _, window = make_window(tmp_path, settings=settings)
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.history_toggle_button.click()
    finally:
        dispose(window)

    qt_app, _, _, window = make_window(tmp_path, settings=settings)
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.show()
        qt_app.processEvents()
        assert not window.history_panel.isVisibleTo(window)
        assert window.history_toggle_button.text() == "Show history"
        assert window.message_scroll.isVisibleTo(window)
    finally:
        dispose(window)


def test_history_toggle_is_hidden_in_compact_presentation(tmp_path):
    qt_app, _, _, window = make_window(tmp_path)
    try:
        assert window.presentation is CopilotPresentation.COMPACT
        assert not window.history_toggle_button.isVisibleTo(window)
        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()
        assert window.history_toggle_button.isVisibleTo(window)
    finally:
        dispose(window)
