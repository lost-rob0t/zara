"""Chat layout policy (#444): full-width assistant column, bubble classes.

Fixture matrix over assistant / user / tool / chat-tool-send message
classes × bubble treatment, width policy, scrollbar policy, and
centering, using the offscreen-QApplication MessageWidget patterns from
t/test_reply_format.py.
"""

from __future__ import annotations

import math
import os
from dataclasses import replace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, QPoint, QRect, Qt, Signal
from PySide6.QtWidgets import QApplication

from zara.database import DatabaseManager
from zara.desktop.chat_widgets import MessageWidget, _MessageBody
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.theme import desktop_stylesheet
from zara.desktop.windows import QuickCopilotWindow
from zara.runtime import events
from zara.runtime.commands import CommandReceipt


TALL_ORG = "* Heading\n" + "\n".join(f"- item {index}" for index in range(150))

LONG_QUESTION = "explain how the wake listener routes audio through the whisper pipeline"

TALL_ORG_WITH_CODE = (
    TALL_ORG
    + "\n#+BEGIN_SRC python\nprint('code')\n#+END_SRC\n"
    + "\n".join(f"- tail {index}" for index in range(30))
)


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


def make_record(**overrides):
    fields = dict(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content=TALL_ORG,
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


def settle(qt_app: QApplication, widget: MessageWidget) -> None:
    widget.show()
    qt_app.processEvents()
    widget.resize(800, widget.sizeHint().height())
    qt_app.processEvents()


def dispose_widget(qt_app: QApplication, widget: MessageWidget) -> None:
    widget.close()
    widget.deleteLater()
    qt_app.processEvents()


def test_assistant_uses_column_policy():
    qt_app = app()
    widget = MessageWidget(make_record())
    try:
        assert widget._uses_bubble() is False
        assert widget._width_policy() == "column"
        assert widget.bubble.property("bubblePolicy") == "column"
    finally:
        dispose_widget(qt_app, widget)


def test_chat_tool_send_assistant_keeps_bubble_policy():
    qt_app = app()
    widget = MessageWidget(make_record(tool_run_id="run-1"))
    try:
        assert widget._uses_bubble() is True
        assert widget._width_policy() == "bubble"
        assert widget.bubble.property("bubblePolicy") == "bubble"
    finally:
        dispose_widget(qt_app, widget)


def test_user_tool_system_keep_bubble_policy():
    qt_app = app()
    user = MessageWidget(make_record(role=MessageRole.USER, content="question"))
    tool = MessageWidget(make_record(role=MessageRole.TOOL, content="calc: running"))
    system = MessageWidget(make_record(role=MessageRole.SYSTEM, content="note"))
    try:
        for widget in (user, tool, system):
            assert widget._uses_bubble() is True
            assert widget._width_policy() == "bubble"
            assert widget.bubble.property("bubblePolicy") == "bubble"
    finally:
        for widget in (user, tool, system):
            dispose_widget(qt_app, widget)


def test_assistant_column_spans_full_chat_width_centered():
    qt_app = app()
    widget = MessageWidget(make_record())
    try:
        settle(qt_app, widget)
        margins = widget.layout().contentsMargins()
        available = widget.width() - margins.left() - margins.right()
        assert widget.bubble.width() == available
        # Symmetric outer margins: the full-width row sits centered in the
        # chat column (left gap == right gap), body text alignment untouched.
        assert widget.bubble.x() == margins.left()
        assert (
            margins.left() + widget.bubble.width() + margins.right()
            == widget.width()
        )
    finally:
        dispose_widget(qt_app, widget)


def test_user_row_packs_bubble_and_fork_against_the_right_edge():
    qt_app = app()
    widget = MessageWidget(make_record(role=MessageRole.USER, content="question"))
    try:
        settle(qt_app, widget)
        margins = widget.layout().contentsMargins()
        assert widget.bubble.width() < widget.width() - margins.left() - margins.right()
        bubble = widget.bubble.geometry()
        fork = widget.fork_button.geometry()
        assert fork.left() > bubble.right()
        assert fork.x() + fork.width() == widget.width() - margins.right()
        assert bubble.top() <= fork.top() and fork.bottom() <= bubble.bottom()
        assert fork.width() == widget.fork_button.sizeHint().width()
        assert 0 < fork.left() - bubble.right() <= 12
        assert not widget.reply_actions.isVisibleTo(widget)
    finally:
        dispose_widget(qt_app, widget)


def test_chat_tool_send_bubble_keeps_ratio_cap_and_left_alignment():
    qt_app = app()
    widget = MessageWidget(make_record(tool_run_id="run-1"))
    try:
        settle(qt_app, widget)
        margins = widget.layout().contentsMargins()
        available = widget.width() - margins.left() - margins.right()
        assert widget.bubble.width() < available
        assert widget.bubble.width() <= int(available * 0.84)
        assert widget.bubble.x() == margins.left()
    finally:
        dispose_widget(qt_app, widget)


def test_assistant_column_body_grows_without_inner_scrollbars():
    qt_app = app()
    widget = MessageWidget(make_record(content=TALL_ORG))
    try:
        settle(qt_app, widget)
        views = bodies(widget)
        assert views
        for view in views:
            assert view.verticalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
            assert view.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
            assert view.height() >= math.ceil(view.document().size().height())
        qt_app.processEvents()
        tallest = max(view.height() for view in views)
        assert tallest > 280, "assistant body must outgrow the old bubble clamp"
    finally:
        dispose_widget(qt_app, widget)


def test_assistant_column_renders_org_with_code_blocks_while_full_width():
    qt_app = app()
    widget = MessageWidget(make_record(content=TALL_ORG_WITH_CODE))
    try:
        settle(qt_app, widget)
        assert widget.code_blocks == ["print('code')"]
        assert widget.code_bodies
        for view in bodies(widget):
            assert view.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
    finally:
        dispose_widget(qt_app, widget)


def test_user_and_tool_bodies_grow_uncapped_without_inner_scrollbars():
    qt_app = app()
    user = MessageWidget(make_record(role=MessageRole.USER, content=TALL_ORG))
    tool = MessageWidget(make_record(role=MessageRole.TOOL, content=TALL_ORG))
    try:
        for widget in (user, tool):
            views = bodies(widget)
            assert views
            for view in views:
                assert view.verticalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
                assert view.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
            settle(qt_app, widget)
            for view in views:
                assert view.height() >= math.ceil(view.document().size().height())
                assert view.height() > 220, "bubble bodies must outgrow the old clamp"
    finally:
        for widget in (user, tool):
            dispose_widget(qt_app, widget)


def test_column_policy_is_transparent_in_the_theme_stylesheet():
    stylesheet = desktop_stylesheet()
    assert 'QFrame#zaraMessageBubble[bubblePolicy="column"]' in stylesheet
    column_block = stylesheet.split('QFrame#zaraMessageBubble[bubblePolicy="column"]')[1]
    assert "transparent" in column_block.split("}")[0]


def test_streaming_rerender_keeps_column_policy_and_rebuilds_uncapped():
    qt_app = app()
    widget = MessageWidget(make_record(content="* Start"))
    try:
        widget.set_message(replace(widget.message, content=TALL_ORG))
        settle(qt_app, widget)
        assert widget.bubble.property("bubblePolicy") == "column"
        for view in bodies(widget):
            assert view.verticalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
            assert view.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
            assert view.height() >= math.ceil(view.document().size().height())
    finally:
        dispose_widget(qt_app, widget)


class _LayoutBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def submit(self, _command):
        raise AssertionError("layout checks must not submit runtime commands")


def make_quick_window(tmp_path):
    qt_app = app()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "layout.db"))
    )
    window = QuickCopilotWindow(_LayoutBridge(), service)
    window.show()
    qt_app.processEvents()
    return qt_app, window


def add_turn(service, conversation_id, user_text, reply_text, *, request_id, turn_id):
    service.add_user_message(conversation_id, user_text, request_id=request_id)
    service.bind_receipt(CommandReceipt(request_id=request_id, turn_id=turn_id))
    service.apply_event(
        events.AssistantStarted(turn_id=turn_id, conversation_id=conversation_id)
    )
    service.apply_event(
        events.AssistantComplete(
            turn_id=turn_id, conversation_id=conversation_id, text=reply_text
        )
    )
    service.apply_event(
        events.AgentCompleted(turn_id=turn_id, conversation_id=conversation_id, success=True)
    )


def viewport_rect(window, widget) -> QRect:
    origin = widget.mapTo(window.message_scroll.viewport(), QPoint(0, 0))
    return QRect(origin, widget.size())


def test_narrow_resize_shrinks_the_row_instead_of_clipping_it():
    qt_app = app()
    user = MessageWidget(make_record(role=MessageRole.USER, content=LONG_QUESTION))
    reply = MessageWidget(make_record())
    try:
        for widget in (user, reply):
            settle(qt_app, widget)
            widget.resize(480, widget.sizeHint().height())
        qt_app.processEvents()
        for widget in (user, reply):
            assert widget.width() == 480, "message row must track the narrow viewport"
        user_margins = user.layout().contentsMargins()
        fork = user.fork_button.geometry()
        assert fork.x() + fork.width() <= user.width() - user_margins.right()
        assert user.bubble.width() < fork.x() - user_margins.left()
        reply_margins = reply.layout().contentsMargins()
        available = reply.width() - reply_margins.left() - reply_margins.right()
        assert reply.bubble.width() == available
        actions = reply.reply_actions.geometry()
        assert actions.x() + actions.width() <= reply.width() - reply_margins.right()
    finally:
        for widget in (user, reply):
            dispose_widget(qt_app, widget)


def test_fork_stays_inside_the_viewport_at_the_window_minimum_with_a_reply(tmp_path):
    qt_app, window = make_quick_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        add_turn(
            service=window.conversations,
            conversation_id=conversation_id,
            user_text=LONG_QUESTION,
            reply_text="done",
            request_id="req-1",
            turn_id="turn-1",
        )
        window.bind_conversation(conversation_id)
        window.resize(window.minimumSize())
        qt_app.processEvents()

        viewport = window.message_scroll.viewport()
        assert window.message_container.width() <= viewport.width(), (
            "conversation container must not stay pinned wider than the viewport"
        )
        user_widget = next(
            widget
            for widget in window.message_widgets.values()
            if widget.message.role is MessageRole.USER
        )
        fork = viewport_rect(window, user_widget.fork_button)
        assert fork.width() == user_widget.fork_button.sizeHint().width()
        assert fork.x() >= 0 and fork.x() + fork.width() <= viewport.width(), (
            "fork icon must stay fully inside the viewport at the window minimum"
        )
        bubble = viewport_rect(window, user_widget.bubble)
        assert bubble.x() + bubble.width() <= viewport.width()
        reply_widget = next(
            widget
            for widget in window.message_widgets.values()
            if widget.message.role is MessageRole.ASSISTANT
        )
        actions = viewport_rect(window, reply_widget.reply_actions)
        assert actions.x() + actions.width() <= viewport.width()
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


def test_chat_tool_row_fits_a_narrow_viewport_and_tracks_the_bubble():
    qt_app = app()
    widget = MessageWidget(make_record(tool_run_id="run-1"))
    try:
        settle(qt_app, widget)
        widget.resize(480, widget.sizeHint().height())
        qt_app.processEvents()
        assert widget.width() == 480
        margins = widget.layout().contentsMargins()
        available = widget.width() - margins.left() - margins.right()
        assert widget.bubble.width() <= int(available * 0.84)
        bubble_right = margins.left() + widget.bubble.width()
        assert bubble_right <= widget.width() - margins.right()
        actions = widget.reply_actions.geometry()
        assert actions.width() == widget.bubble.width()
        assert actions.x() + actions.width() <= widget.width() - margins.right()
    finally:
        dispose_widget(qt_app, widget)


def test_widths_recover_after_shrinking_and_growing_back():
    qt_app = app()
    widget = MessageWidget(make_record())
    try:
        settle(qt_app, widget)
        wide_margins = widget.layout().contentsMargins()
        wide_available = widget.width() - wide_margins.left() - wide_margins.right()
        widget.resize(480, widget.sizeHint().height())
        qt_app.processEvents()
        widget.resize(800, widget.sizeHint().height())
        qt_app.processEvents()
        assert widget.width() == 800
        assert widget.bubble.width() == wide_available
        actions = widget.reply_actions.geometry()
        assert actions.width() == wide_available
    finally:
        dispose_widget(qt_app, widget)
