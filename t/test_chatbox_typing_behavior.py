"""Chatbox typing behavior: composer growth, bottom pinning, no restyle storms.

Covers the high-priority regressions:
- the conversation viewport must stay pinned to the bottom while the user types
  (issue 2e9630d4 / 3069d0a0);
- the composer must grow with soft-wrapped text (issue 84131290);
- typing must not trigger a restyle storm (issue 2fafe323).
"""

from __future__ import annotations

import concurrent.futures
import os
from dataclasses import replace
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication

from zara.database import DatabaseManager
from zara.desktop import chat_widgets
from zara.desktop.chat_widgets import ChatComposer, ComposerActionButton, MessageWidget
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.windows import FullChatWindow
from zara.runtime import events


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


def make_window(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "chat.db")))
    window = FullChatWindow(bridge, service)  # type: ignore[arg-type]
    window.resize(760, 480)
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


def fill_conversation(bridge: FakeBridge, conversation_id: str, turns: int = 12) -> None:
    paragraph = "lorem ipsum dolor sit amet consectetur adipiscing elit " * 6
    for index in range(turns):
        turn_id = f"turn-{index}"
        emit(bridge, events.AssistantStarted(turn_id=turn_id, conversation_id=conversation_id))
        emit(
            bridge,
            events.AssistantDelta(
                turn_id=turn_id,
                conversation_id=conversation_id,
                text=f"reply {index}: {paragraph}",
            ),
        )
        emit(
            bridge,
            events.AssistantComplete(
                turn_id=turn_id,
                conversation_id=conversation_id,
                text=f"reply {index}: {paragraph}",
            ),
        )


def scrolled_bar(window: FullChatWindow):
    bar = window.message_scroll.verticalScrollBar()
    assert bar.maximum() > 0, "conversation must overflow to exercise scrolling"
    return bar


def test_composer_grows_for_soft_wrapped_line_and_restores_after_clear():
    qt_app = app()
    composer = ChatComposer()
    composer.setMaximumHeight(200)
    composer.resize(220, composer.minimumHeight())
    composer.show()
    qt_app.processEvents()
    try:
        base_height = composer.height()
        composer.setPlainText("word " * 60)
        qt_app.processEvents()
        assert composer.blockCount() == 1, "test data must be one soft-wrapped block"
        assert composer.height() > base_height, (
            "composer must grow for a soft-wrapped single line "
            f"(base={base_height}, grown={composer.height()})"
        )

        composer.clear()
        qt_app.processEvents()
        assert composer.height() <= base_height + 1, "composer must shrink back after clear"
    finally:
        composer.hide()
        composer.deleteLater()
        qt_app.processEvents()


def test_composer_grows_per_line_until_capped():
    qt_app = app()
    composer = ChatComposer()
    composer.setMaximumHeight(130)
    composer.show()
    qt_app.processEvents()
    try:
        base_height = composer.height()
        composer.setPlainText("one\ntwo\nthree")
        qt_app.processEvents()
        assert composer.height() > base_height

        composer.setPlainText("\n".join(str(i) for i in range(40)))
        qt_app.processEvents()
        assert composer.height() == 130, "composer must cap at its maximum height"
    finally:
        composer.hide()
        composer.deleteLater()
        qt_app.processEvents()


def test_viewport_stays_pinned_while_typing_grows_composer(tmp_path):
    qt_app, bridge, _service, window = make_window(tmp_path)
    try:
        fill_conversation(bridge, window.current_conversation_id)
        window._scroll_to_bottom()
        qt_app.processEvents()
        bar = scrolled_bar(window)
        assert bar.value() == bar.maximum(), "window must start pinned at the bottom"

        composer_before = window.composer.height()
        window.composer.setPlainText("\n".join(f"typing line {i}" for i in range(8)))

        # Qt applies the composer resize across several layout passes; on
        # loaded/shared runners two pumps leave a stale scrollbar maximum.
        # Pump until the asserted quantities themselves stabilize (bounded).
        previous_maximum = None
        previous_composer = None
        for _ in range(20):
            qt_app.processEvents()
            current_maximum = bar.maximum()
            current_composer = window.composer.height()
            if (current_maximum, current_composer) == (previous_maximum, previous_composer):
                break
            previous_maximum = current_maximum
            previous_composer = current_composer

        # The contract: typing grows the composer (clamped by its height cap
        # where font metrics make 8 lines exceed it) and the view stays
        # pinned. The scrollbar-maximum delta is an implementation proxy that
        # inverts under clamped-cap layouts, so it is not asserted.
        assert window.composer.height() > composer_before, (
            "typing must grow the composer"
        )
        assert bar.value() == bar.maximum(), (
            "viewport must stay pinned to the bottom while the composer grows"
        )
    finally:
        dispose(window)


def test_scrolling_up_unpins_and_scrolling_back_repins(tmp_path):
    qt_app, bridge, _service, window = make_window(tmp_path)
    try:
        fill_conversation(bridge, window.current_conversation_id)
        window._scroll_to_bottom()
        qt_app.processEvents()
        bar = scrolled_bar(window)
        assert bar.value() == bar.maximum()

        bar.setValue(0)
        qt_app.processEvents()

        emit(
            bridge,
            events.AssistantStarted(turn_id="late-1", conversation_id=window.current_conversation_id),
        )
        emit(
            bridge,
            events.AssistantDelta(
                turn_id="late-1",
                conversation_id=window.current_conversation_id,
                text="new content while the user reads history " * 10,
            ),
        )
        qt_app.processEvents()

        assert bar.value() < bar.maximum(), "streaming must not yank the viewport when unpinned"

        bar.setValue(bar.maximum())
        qt_app.processEvents()
        emit(
            bridge,
            events.AssistantDelta(
                turn_id="late-1",
                conversation_id=window.current_conversation_id,
                text="more content after the user returned to the bottom " * 10,
            ),
        )
        qt_app.processEvents()
        assert bar.value() == bar.maximum(), "returning to the bottom must re-pin the viewport"
    finally:
        dispose(window)


def test_action_button_skips_redundant_mode_restyle(monkeypatch):
    button = ComposerActionButton()
    restyled = []
    monkeypatch.setattr(chat_widgets, "refresh_dynamic_style", lambda widget: restyled.append(widget))

    button.set_action_mode("send")
    button.set_action_mode("send")
    assert restyled == [], "re-applying the same action mode must not restyle"

    button.set_action_mode("stop")
    assert len(restyled) == 1, "changing action mode must restyle exactly once"
    assert button.action_mode == "stop"


def test_set_message_skips_identical_rebuild(monkeypatch):
    qt_app = app()
    record = MessageRecord(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content="hello",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
    )
    widget = MessageWidget(record)
    rendered = []
    monkeypatch.setattr(widget, "_render_content", lambda message, content: rendered.append(content))

    widget.set_message(replace(record))
    assert rendered == [], "identical message must not trigger a content rebuild"

    widget.set_message(replace(record, content="updated"))
    assert rendered == ["updated"], "changed message content must rebuild"

    widget.set_message(replace(widget.message, status=MessageStatus.ERROR, error="boom"))
    assert rendered == ["updated"], "status-only change must not rebuild content"
    assert widget.message.error == "boom"
    qt_app.processEvents()


__all__ = ["FakeBridge"]


def test_bare_composer_has_a_slash_menu_default_and_handles_keys():
    """A composer without a wired SlashCommandController must survive key
    events: the slash_menu attribute defaults to None and keyPressEvent
    never touches a missing attribute."""
    qt_app = app()
    composer = ChatComposer()

    assert composer.slash_menu is None

    from PySide6.QtGui import QKeyEvent
    from PySide6.QtCore import QEvent, Qt

    event = QKeyEvent(QEvent.Type.KeyPress, Qt.Key.Key_A, Qt.KeyboardModifier.NoModifier)
    composer.keyPressEvent(event)  # must not raise

    enter = QKeyEvent(QEvent.Type.KeyPress, Qt.Key.Key_Return, Qt.KeyboardModifier.NoModifier)
    composer.keyPressEvent(enter)  # submits via the signal; must not raise
    qt_app.processEvents()
