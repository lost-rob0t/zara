"""Per-reply chat function buttons: copy and regenerate on AI messages."""

from __future__ import annotations

import concurrent.futures
import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication

from zara.database import DatabaseManager
from zara.desktop.chat_widgets import MessageWidget
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.windows import FullChatWindow, QuickCopilotWindow
from zara.runtime import events
from zara.runtime.commands import CommandReceipt, SubmitTurn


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


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


def make_window(window_class, tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "reply.db")))
    window = window_class(bridge, service)  # type: ignore[arg-type]
    window.show()
    qt_app.processEvents()
    return qt_app, bridge, service, window


def dispose(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def emit(bridge: FakeBridge, event) -> None:
    bridge.runtime_event.emit(SimpleNamespace(event=event))
    app().processEvents()


def record(**overrides) -> MessageRecord:
    fields = dict(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content="the reply body",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def test_assistant_message_offers_copy_and_regenerate_user_message_does_not():
    qt_app = app()
    assistant = MessageWidget(record())
    user = MessageWidget(record(id="u1", role=MessageRole.USER, content="question"))
    try:
        assert assistant.copy_button.isVisibleTo(assistant)
        assert assistant.regenerate_button.isVisibleTo(assistant)
        assert assistant.copy_button.accessibleName() == "Copy reply"
        assert assistant.regenerate_button.accessibleName() == "Regenerate reply"
        assert not user.copy_button.isVisibleTo(user)
        assert not user.regenerate_button.isVisibleTo(user)
    finally:
        assistant.deleteLater()
        user.deleteLater()
        qt_app.processEvents()


def test_copy_button_copies_reply_content():
    qt_app = app()
    widget = MessageWidget(record(content="copy me exactly"))
    try:
        widget.copy_button.click()
        qt_app.processEvents()
        assert QApplication.clipboard().text() == "copy me exactly"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_regenerate_button_emits_message_id():
    qt_app = app()
    widget = MessageWidget(record(id="assistant-7"))
    seen = []
    widget.regenerate_requested.connect(seen.append)
    try:
        widget.regenerate_button.click()
        qt_app.processEvents()
        assert seen == ["assistant-7"]
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_full_chat_regenerate_resubmits_last_user_turn(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        window.composer.setPlainText("first question")
        window.submit_current_text()
        receipt = CommandReceipt(
            request_id=bridge.commands[0].request_id, turn_id="turn-1"
        )
        bridge.command_completed.emit(receipt)
        emit(
            bridge,
            events.AssistantStarted(turn_id="turn-1", conversation_id=window.current_conversation_id),
        )
        emit(
            bridge,
            events.AssistantComplete(
                turn_id="turn-1",
                conversation_id=window.current_conversation_id,
                text="an answer",
            ),
        )
        qt_app.processEvents()

        assistant = next(iter(window.message_widgets.values()))
        assistant.regenerate_button.click()
        qt_app.processEvents()

        regenerate = bridge.commands[-1]
        assert isinstance(regenerate, SubmitTurn)
        assert regenerate.text == "first question"
        assert regenerate.conversation_id == window.current_conversation_id
    finally:
        dispose(window)


def test_regenerate_is_ignored_while_a_turn_is_active(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        window.composer.setPlainText("question one")
        window.submit_current_text()
        qt_app.processEvents()
        # A pending request exists until its receipt arrives: regenerate is a no-op.
        widget = next(iter(window.message_widgets.values()))
        widget.regenerate_button.click()
        qt_app.processEvents()
        assert len(bridge.commands) == 1
    finally:
        dispose(window)


def test_quick_copilot_regenerate_resubmits_last_user_turn(tmp_path):
    qt_app, bridge, _service, window = make_window(QuickCopilotWindow, tmp_path)
    try:
        window.composer.setPlainText("quick question")
        window.submit_current_text()
        receipt = CommandReceipt(
            request_id=bridge.commands[0].request_id, turn_id="turn-q"
        )
        bridge.command_completed.emit(receipt)
        emit(
            bridge,
            events.AssistantStarted(turn_id="turn-q", conversation_id=window.current_conversation_id),
        )
        emit(
            bridge,
            events.AssistantComplete(
                turn_id="turn-q",
                conversation_id=window.current_conversation_id,
                text="quick answer",
            ),
        )
        qt_app.processEvents()

        assistant = next(iter(window.message_widgets.values()))
        assistant.regenerate_button.click()
        qt_app.processEvents()

        regenerate = bridge.commands[-1]
        assert isinstance(regenerate, SubmitTurn)
        assert regenerate.text == "quick question"
    finally:
        dispose(window)


def test_regenerate_without_user_message_is_a_no_op(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        emit(
            bridge,
            events.AssistantStarted(turn_id="lonely", conversation_id=window.current_conversation_id),
        )
        emit(
            bridge,
            events.AssistantComplete(
                turn_id="lonely",
                conversation_id=window.current_conversation_id,
                text="answer without a question",
            ),
        )
        assistant = next(iter(window.message_widgets.values()))
        assistant.regenerate_button.click()
        qt_app.processEvents()
        assert bridge.commands == []
    finally:
        dispose(window)
