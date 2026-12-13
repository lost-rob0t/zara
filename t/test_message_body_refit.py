"""Message body re-fit and bubble width contract (resize cutoff, #518).

Bodies never scroll and always grow to their document height; bubble
widths derive from the real viewport, so widening then shrinking the
window can never wedge the conversation container, clip the
right-aligned user bubble or fork button, or reveal a scrollbar.
"""

from __future__ import annotations

import concurrent.futures
import math
import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QEvent, QObject, QPoint, Qt, Signal
from PySide6.QtWidgets import (
    QApplication,
    QScrollArea,
    QVBoxLayout,
    QWidget,
)

from zara.database import DatabaseManager
from zara.desktop.chat_widgets import MessageWidget, _MessageBody
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.windows import FullChatWindow
from zara.runtime import events


LONG_LINE = "consider a single unbroken token run " * 12
TALL_TEXT = "\n".join(f"word word word word wrapped line {index}" for index in range(30))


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


class ResizeCounter(QObject):
    def __init__(self, watched: QObject) -> None:
        super().__init__(watched)
        self.count = 0
        watched.installEventFilter(self)

    def eventFilter(self, obj: QObject, event: QEvent) -> bool:  # noqa: N802 - Qt API
        if event.type() == QEvent.Type.Resize:
            self.count += 1
        return False


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


def make_record(**overrides) -> MessageRecord:
    fields = dict(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.USER,
        content=LONG_LINE,
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def bodies(widget: MessageWidget) -> list[_MessageBody]:
    return [
        widget.content_layout.itemAt(i).widget()
        for i in range(widget.content_layout.count())
        if isinstance(widget.content_layout.itemAt(i).widget(), _MessageBody)
    ]


def make_scroll_host(widget: MessageWidget) -> QScrollArea:
    host = QWidget()
    layout = QVBoxLayout(host)
    layout.setContentsMargins(4, 6, 10, 6)
    layout.setSpacing(11)
    layout.setAlignment(Qt.AlignmentFlag.AlignTop)
    layout.addWidget(widget)
    scroll = QScrollArea()
    scroll.setFrameShape(QScrollArea.Shape.NoFrame)
    scroll.setWidgetResizable(True)
    scroll.setWidget(host)
    scroll.resize(800, 400)
    scroll.show()
    app().processEvents()
    return scroll


def mapped_right(widget, ancestor) -> int:
    return widget.mapTo(ancestor, QPoint(0, 0)).x() + widget.width()


def dispose_scroll(scroll: QScrollArea) -> None:
    scroll.close()
    scroll.deleteLater()
    app().processEvents()


def dispose_widget(qt_app: QApplication, widget: MessageWidget) -> None:
    widget.close()
    widget.deleteLater()
    qt_app.processEvents()


def make_window(tmp_path) -> tuple[QApplication, FakeBridge, ConversationService, FullChatWindow]:
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "chat.db")))
    window = FullChatWindow(bridge, service)  # type: ignore[arg-type]
    window.show()
    qt_app.processEvents()
    return qt_app, bridge, service, window


def dispose_window(window: FullChatWindow) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def emit(bridge: FakeBridge, event) -> None:
    bridge.runtime_event.emit(SimpleNamespace(event=event))
    app().processEvents()


def assert_body_fully_rendered(body: _MessageBody) -> None:
    assert body.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
    assert body.verticalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
    document_height = math.ceil(body.document().size().height())
    assert body.height() >= document_height
    assert abs(body.document().textWidth() - body.viewport().width()) <= 0.5


def test_widen_then_shrink_keeps_user_bubble_inside_viewport():
    qt_app = app()
    widget = MessageWidget(make_record())
    scroll = make_scroll_host(widget)
    try:
        counter = ResizeCounter(widget)
        scroll.resize(1200, 400)
        qt_app.processEvents()
        scroll.resize(320, 400)
        qt_app.processEvents()
        viewport_width = scroll.viewport().width()
        assert counter.count > 0, "MessageWidget must see resize events after shrink"
        assert scroll.widget().minimumSizeHint().width() <= viewport_width
        assert widget.bubble.width() <= viewport_width
        assert mapped_right(widget.bubble, scroll.viewport()) <= viewport_width
        body = bodies(widget)[0]
        assert_body_fully_rendered(body)
    finally:
        dispose_scroll(scroll)
        dispose_widget(qt_app, widget)


def test_bodies_never_scroll_and_grow_to_document_height():
    qt_app = app()
    user = MessageWidget(make_record(content=TALL_TEXT))
    chat_tool = MessageWidget(make_record(role=MessageRole.ASSISTANT, tool_run_id="run-1", content=TALL_TEXT))
    tool = MessageWidget(make_record(role=MessageRole.TOOL, content="calc: " + TALL_TEXT))
    scroll = make_scroll_host(user)
    try:
        for widget in (user, chat_tool, tool):
            scroll.widget().layout().addWidget(widget)
        tool.set_expanded(True)
        qt_app.processEvents()
        for widget in (user, chat_tool, tool):
            views = bodies(widget)
            assert views
            for body in views:
                assert_body_fully_rendered(body)
                assert body.height() > 220, "bubble bodies must not keep the 220px clamp"
    finally:
        dispose_scroll(scroll)
        for widget in (user, chat_tool, tool):
            dispose_widget(qt_app, widget)


def test_empty_user_message_keeps_bubble_floor_inside_viewport():
    qt_app = app()
    widget = MessageWidget(make_record(content=""))
    scroll = make_scroll_host(widget)
    try:
        qt_app.processEvents()
        viewport_width = scroll.viewport().width()
        assert widget.bubble.width() >= 150
        assert widget.bubble.width() <= viewport_width
        assert mapped_right(widget.bubble, scroll.viewport()) <= viewport_width
        body = bodies(widget)[0]
        assert body.height() >= 32
    finally:
        dispose_scroll(scroll)
        dispose_widget(qt_app, widget)


def test_extremely_narrow_viewport_shrinks_bubble_without_overflow():
    qt_app = app()
    widget = MessageWidget(make_record(content=LONG_LINE))
    scroll = make_scroll_host(widget)
    try:
        scroll.resize(140, 400)
        qt_app.processEvents()
        viewport_width = scroll.viewport().width()
        assert widget.bubble.width() < 150
        assert widget.bubble.width() <= viewport_width
        assert mapped_right(widget.bubble, scroll.viewport()) <= viewport_width
    finally:
        dispose_scroll(scroll)
        dispose_widget(qt_app, widget)


def test_oscillating_resizes_converge():
    qt_app = app()
    widget = MessageWidget(make_record())
    scroll = make_scroll_host(widget)
    try:
        def measure():
            body = bodies(widget)[0]
            qt_app.processEvents()
            return (widget.bubble.width(), body.height())

        scroll.resize(900, 400)
        first_wide = measure()
        scroll.resize(420, 400)
        first_narrow = measure()
        scroll.resize(900, 400)
        second_wide = measure()
        scroll.resize(420, 400)
        second_narrow = measure()
        scroll.resize(420, 400)
        third_narrow = measure()
        assert first_wide[0] == second_wide[0]
        assert first_narrow == second_narrow == third_narrow
        viewport_width = scroll.viewport().width()
        assert widget.bubble.width() <= viewport_width
        assert mapped_right(widget.bubble, scroll.viewport()) <= viewport_width
    finally:
        dispose_scroll(scroll)
        dispose_widget(qt_app, widget)


def test_window_shrink_to_minimum_keeps_user_row_inside_viewport(tmp_path):
    qt_app, bridge, service, window = make_window(tmp_path)
    try:
        window.resize(1500, 800)
        qt_app.processEvents()
        window.composer.setPlainText(LONG_LINE)
        window.submit_current_text()
        qt_app.processEvents()
        conversation_id = window.current_conversation_id
        emit(
            bridge,
            events.ResponseText(conversation_id=conversation_id, turn_id="t1", text="reply"),
        )
        qt_app.processEvents()

        user_widget = None
        reply_widget = None
        for message_id, widget in window.message_widgets.items():
            if widget.message.role is MessageRole.USER:
                user_widget = widget
            else:
                reply_widget = widget
        assert user_widget is not None and reply_widget is not None
        counter = ResizeCounter(user_widget)

        window.resize(window.minimumWidth(), window.minimumHeight())
        qt_app.processEvents()
        viewport = window.message_scroll.viewport()
        viewport_width = viewport.width()

        assert window.message_scroll.horizontalScrollBarPolicy() == (
            Qt.ScrollBarPolicy.ScrollBarAlwaysOff
        )
        assert window.message_scroll.horizontalScrollBar().maximum() == 0
        assert window.message_scroll.widget().minimumSizeHint().width() <= viewport_width
        assert counter.count > 0, "shrink must reach MessageWidget resize events"
        for widget in (user_widget, reply_widget):
            assert widget.bubble.width() <= viewport_width
            assert mapped_right(widget.bubble, viewport) <= viewport_width - 10
        fork = user_widget.fork_button
        assert fork.isVisibleTo(window)
        assert mapped_right(fork, viewport) <= viewport_width - 10
    finally:
        dispose_window(window)


def test_user_row_keeps_trailing_alignment_at_window_minimum(tmp_path):
    qt_app, bridge, service, window = make_window(tmp_path)
    try:
        window.resize(1500, 800)
        qt_app.processEvents()
        window.composer.setPlainText("hello there")
        window.submit_current_text()
        qt_app.processEvents()
        emit(
            bridge,
            events.ResponseText(
                conversation_id=window.current_conversation_id, turn_id="t1", text="reply"
            ),
        )
        qt_app.processEvents()
        user_widget = next(
            widget
            for widget in window.message_widgets.values()
            if widget.message.role is MessageRole.USER
        )

        window.resize(window.minimumWidth(), window.minimumHeight())
        qt_app.processEvents()
        viewport = window.message_scroll.viewport()
        viewport_width = viewport.width()
        bubble = user_widget.bubble
        fork = user_widget.fork_button

        bubble_right = mapped_right(bubble, viewport)
        fork_left = fork.mapTo(viewport, QPoint(0, 0)).x()
        fork_right = mapped_right(fork, viewport)
        assert bubble_right < fork_left, "bubble stays left of the fork button"
        assert fork_left - bubble_right <= 12
        widget_margins = user_widget.layout().contentsMargins()
        expected_trailing = (
            user_widget.mapTo(viewport, QPoint(0, 0)).x()
            + user_widget.width()
            - widget_margins.right()
        )
        assert fork_right == expected_trailing, "fork pinned at the trailing edge"
        bubble_top = bubble.mapTo(viewport, QPoint(0, 0)).y()
        bubble_bottom = bubble_top + bubble.height()
        fork_top = fork.mapTo(viewport, QPoint(0, 0)).y()
        fork_bottom = fork_top + fork.height()
        assert bubble_top <= fork_top and fork_bottom <= bubble_bottom
    finally:
        dispose_window(window)
