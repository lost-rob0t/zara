"""Collapsible tool activity: collapsed by default, global and manual expansion."""

from __future__ import annotations

import concurrent.futures
import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, QSize, Signal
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
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "tools.db")))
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


def tool_record(**overrides) -> MessageRecord:
    fields = dict(
        id="tool-1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.TOOL,
        content="web.search: https://example.com very long detail body",
        status=MessageStatus.STREAMING,
        created_at="now",
        updated_at="now",
        tool_run_id="run-1",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def test_tool_activity_starts_collapsed_and_toggles_manually():
    qt_app = app()
    widget = MessageWidget(tool_record())
    try:
        assert widget.expand_toggle.isVisibleTo(widget)
        assert not widget.content_widget.isVisibleTo(widget)
        assert widget.expand_toggle.accessibleName() == "Expand activity"

        widget.expand_toggle.click()
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget)
        assert widget.expand_toggle.accessibleName() == "Collapse activity"

        widget.expand_toggle.click()
        qt_app.processEvents()
        assert not widget.content_widget.isVisibleTo(widget)
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_completed_tool_row_with_result_renders_the_result_and_stays_expandable():
    qt_app = app()
    widget = MessageWidget(
        tool_record(
            status=MessageStatus.COMPLETE,
            content="calc: The answer is 4.",
        )
    )
    try:
        assert widget._content_available
        assert widget.expand_toggle.isVisibleTo(widget)
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget)
        assert "The answer is 4." in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_completed_tool_row_with_long_result_stays_bounded_and_expandable():
    qt_app = app()
    result_line = "x" * 280
    widget = MessageWidget(
        tool_record(
            status=MessageStatus.COMPLETE,
            content=f"calc: {result_line}",
        )
    )
    try:
        assert widget._content_available
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget)
        body = widget.content_layout.itemAt(0).widget()
        assert body.height() <= 220
        assert "x" * 280 in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_non_tool_messages_have_no_expand_toggle():
    qt_app = app()
    assistant = MessageWidget(
        tool_record(id="a1", role=MessageRole.ASSISTANT, content="reply", tool_run_id=None)
    )
    user = MessageWidget(
        tool_record(id="u1", role=MessageRole.USER, content="question", tool_run_id=None)
    )
    try:
        assert not assistant.expand_toggle.isVisibleTo(assistant)
        assert not user.expand_toggle.isVisibleTo(user)
        assert assistant.content_widget.isVisibleTo(assistant)
    finally:
        assistant.deleteLater()
        user.deleteLater()
        qt_app.processEvents()


def emit_tool_activity(bridge, conversation_id, run_id, *, detail="fetching https://example.com"):
    emit(
        bridge,
        events.ToolStarted(
            turn_id="turn-tools",
            conversation_id=conversation_id,
            tool_run_id=run_id,
            tool_name="web.search",
        ),
    )
    emit(
        bridge,
        events.ToolProgress(
            turn_id="turn-tools",
            conversation_id=conversation_id,
            tool_run_id=run_id,
            tool_name="web.search",
            message=detail,
        ),
    )


def test_full_chat_expand_thoughts_button_expands_and_collapses_all(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        for index in range(3):
            emit_tool_activity(bridge, window.current_conversation_id, f"run-{index}")
        qt_app.processEvents()
        tool_widgets = [w for w in window.message_widgets.values() if w.expand_toggle.isVisibleTo(w)]
        assert len(tool_widgets) == 3

        assert window.thoughts_button.text() == ""
        assert not window.thoughts_button.icon().isNull()
        collapsed_icon = window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage()
        window.thoughts_button.click()
        qt_app.processEvents()
        assert window.thoughts_button.text() == ""
        assert window.thoughts_button.accessibleName() == "Collapse all tool activity"
        expanded_icon = window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage()
        assert expanded_icon != collapsed_icon, "the chevron must repaint per state"
        assert all(w.content_widget.isVisibleTo(w) for w in tool_widgets)

        # Manual on-the-fly override wins over the global mode.
        tool_widgets[0].expand_toggle.click()
        qt_app.processEvents()
        assert not tool_widgets[0].content_widget.isVisibleTo(tool_widgets[0])
        assert tool_widgets[1].content_widget.isVisibleTo(tool_widgets[1])

        window.thoughts_button.click()
        qt_app.processEvents()
        assert window.thoughts_button.text() == ""
        assert window.thoughts_button.accessibleName() == "Expand all tool activity"
        assert window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage() == collapsed_icon
        assert all(not w.content_widget.isVisibleTo(w) for w in tool_widgets)
    finally:
        dispose(window)


def test_quick_copilot_has_the_same_thoughts_toggle(tmp_path):
    qt_app, bridge, _service, window = make_window(QuickCopilotWindow, tmp_path)
    try:
        run_events = [
            events.ToolStarted(
                turn_id="turn-tools",
                conversation_id=window.current_conversation_id,
                tool_run_id="run-q",
                tool_name="web.search",
            ),
            events.ToolProgress(
                turn_id="turn-tools",
                conversation_id=window.current_conversation_id,
                tool_run_id="run-q",
                tool_name="web.search",
                message="2 + 2 = 4",
            ),
        ]
        for event in run_events:
            _service.apply_event(event)
        window.sync_from_shared_state()
        qt_app.processEvents()
        assert window.thoughts_button.isVisibleTo(window)
        window.thoughts_button.click()
        qt_app.processEvents()
        widget = next(iter(window.message_widgets.values()))
        assert widget.content_widget.isVisibleTo(widget)
        assert window.thoughts_button.accessibleName() == "Collapse all tool activity"
    finally:
        dispose(window)


def test_thoughts_button_stays_an_unclippable_glyph_across_header_widths(tmp_path):
    qt_app, _bridge, _service, window = make_window(QuickCopilotWindow, tmp_path)
    try:
        window.resize(680, 460)
        window.show()
        qt_app.processEvents()
        assert window.thoughts_button.text() == "", (
            "the glyph-only toggle cannot clip, narrow or wide"
        )
        assert not window.thoughts_button.icon().isNull()
        narrow_icon = window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage()
        assert window.thoughts_button.accessibleName() == "Expand all tool activity"

        window.resize(940, 460)
        qt_app.processEvents()
        assert window.thoughts_button.text() == ""
        assert window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage() == narrow_icon, (
            "width changes must not flip the collapsed chevron"
        )

        window.thoughts_button.click()
        qt_app.processEvents()
        assert window.thoughts_button.text() == ""
        assert window.thoughts_button.icon().pixmap(QSize(16, 16)).toImage() != narrow_icon

        window.resize(680, 460)
        qt_app.processEvents()
        assert window.thoughts_button.text() == ""
        assert window.thoughts_button.accessibleName() == "Collapse all tool activity"
        assert window.thoughts_button.toolTip() == "Collapse thoughts"
    finally:
        dispose(window)


def test_new_tool_activity_follows_current_global_mode(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        emit_tool_activity(bridge, window.current_conversation_id, "run-a")
        window.thoughts_button.click()
        qt_app.processEvents()

        emit_tool_activity(bridge, window.current_conversation_id, "run-b", detail="parsing results")
        qt_app.processEvents()
        widgets = {w.message.tool_run_id: w for w in window.message_widgets.values()}
        assert widgets["run-b"].content_widget.isVisibleTo(widgets["run-b"]), (
            "new tool activity should follow the current global expansion mode"
        )
        assert window.thoughts_button.text() == ""
        assert not window.thoughts_button.icon().isNull()
        assert window.thoughts_button.accessibleName() == "Collapse all tool activity"
    finally:
        dispose(window)


def test_tool_card_renders_between_text_segments_at_the_call_position(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        conversation_id = window.current_conversation_id
        _service.add_user_message(conversation_id, "what is 2+2?", request_id="req-order")
        for event in [
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-order"),
            events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-order"),
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-order", text="Let me check. "
            ),
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-order",
                tool_run_id="run-order",
                tool_name="calc",
            ),
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-order",
                tool_run_id="run-order",
                tool_name="calc",
            ),
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-order", text="The answer is 4."
            ),
            events.AssistantComplete(
                conversation_id=conversation_id,
                turn_id="turn-order",
                text="Let me check. The answer is 4.",
            ),
        ]:
            emit(bridge, event)

        rendered_roles = []
        for index in range(window.message_layout.count()):
            widget = window.message_layout.itemAt(index).widget()
            if isinstance(widget, MessageWidget):
                rendered_roles.append((widget.message.role, widget.message.content))
        assert rendered_roles == [
            (MessageRole.USER, "what is 2+2?"),
            (MessageRole.ASSISTANT, "Let me check. "),
            (MessageRole.TOOL, "calc: completed"),
            (MessageRole.ASSISTANT, "The answer is 4."),
        ]
    finally:
        dispose(window)


# ---------------------------------------------------------------------------
# #643: click-to-expand, inputs above / output below, themed diff, thoughts.


def click_widget(widget) -> None:
    from PySide6.QtCore import QEvent, QPointF, Qt
    from PySide6.QtGui import QMouseEvent

    press = QMouseEvent(
        QEvent.Type.MouseButtonPress,
        QPointF(6.0, 6.0),
        QPointF(6.0, 6.0),
        Qt.MouseButton.LeftButton,
        Qt.MouseButton.LeftButton,
        Qt.KeyboardModifier.NoModifier,
    )
    widget.mousePressEvent(press)
    app().processEvents()


def test_clicking_the_tool_bubble_toggles_expansion():
    qt_app = app()
    widget = MessageWidget(tool_record())
    try:
        assert not widget.content_widget.isVisibleTo(widget)
        click_widget(widget)
        assert widget.content_widget.isVisibleTo(widget)
        click_widget(widget)
        assert not widget.content_widget.isVisibleTo(widget)
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_clicking_user_and_assistant_bubbles_does_not_toggle():
    qt_app = app()
    user = MessageWidget(
        tool_record(id="u1", role=MessageRole.USER, content="question", tool_run_id=None)
    )
    assistant = MessageWidget(
        tool_record(id="a1", role=MessageRole.ASSISTANT, content="reply", tool_run_id=None)
    )
    try:
        click_widget(user)
        click_widget(assistant)
        assert user.content_widget.isVisibleTo(user)
        assert assistant.content_widget.isVisibleTo(assistant)
    finally:
        user.deleteLater()
        assistant.deleteLater()
        qt_app.processEvents()


def iter_layout(layout):
    index = 0
    while layout.itemAt(index) is not None:
        yield layout.itemAt(index)
        index += 1


def test_expanded_tool_activity_shows_inputs_above_output():
    qt_app = app()
    widget = MessageWidget(
        tool_record(
            status=MessageStatus.COMPLETE,
            content="edit_file: Edited notes.txt",
            tool_inputs="path=notes.txt, old_text=bravo",
            tool_diff="--- a/notes.txt\n+++ b/notes.txt\n-bravo\n+bravo-delta",
        )
    )
    try:
        widget.set_expanded(True)
        qt_app.processEvents()

        sections = [
            item.widget().objectName()
            for item in iter_layout(widget.content_layout)
            if item.widget() is not None
        ]
        assert "zaraToolInputs" in sections
        assert "zaraMessageBody" in sections

        inputs_index = sections.index("zaraToolInputs")
        output_index = sections.index("zaraMessageBody")
        assert inputs_index < output_index

        inputs_body = next(
            item.widget()
            for item in iter_layout(widget.content_layout)
            if item.widget() is not None
            and item.widget().objectName() == "zaraToolInputs"
        )
        assert "path=notes.txt" in inputs_body.toPlainText()

        diff_frames = [
            item.widget()
            for item in iter_layout(widget.content_layout)
            if item.widget() is not None and item.widget().objectName() == "zaraCodeBlock"
        ]
        assert len(diff_frames) == 1
        assert "+bravo-delta" in diff_frames[0].findChild(type(inputs_body)).toPlainText()
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_tool_diff_lines_get_themed_plus_minus_colors():
    from zara.desktop.org_markup import highlight_diff
    from zara.desktop.theme import resolve_theme

    html_text = highlight_diff("--- a/f.txt\n+++ b/f.txt\n@@ -1 +1 @@\n-old\n+new\n ctx", "outrun")
    theme = resolve_theme("outrun")
    added_color = theme.colors["active"]
    removed_color = theme.colors["danger"]
    assert "+new" in html_text
    assert added_color in html_text
    assert "-old" in html_text
    assert removed_color in html_text
    assert "ctx" in html_text


def test_tool_row_without_inputs_keeps_the_plain_output_layout():
    qt_app = app()
    widget = MessageWidget(
        tool_record(
            status=MessageStatus.COMPLETE,
            content="calc: The answer is 4.",
        )
    )
    try:
        widget.set_expanded(True)
        qt_app.processEvents()
        sections = [
            item.widget().objectName()
            for item in iter_layout(widget.content_layout)
            if item.widget() is not None
        ]
        assert "zaraToolInputs" not in sections
        assert "zaraMessageBody" in sections
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_running_tool_with_inputs_stays_expandable_and_shows_the_preview():
    qt_app = app()
    widget = MessageWidget(
        tool_record(
            status=MessageStatus.STREAMING,
            content="write_file: running",
            tool_inputs="path=big.txt, content=hello",
        )
    )
    try:
        assert widget._content_available
        widget.set_expanded(True)
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget)
        sections = [
            item.widget().objectName()
            for item in iter_layout(widget.content_layout)
            if item.widget() is not None
        ]
        assert "zaraToolInputs" in sections
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def _reasoning_thought_widgets(window):
    from zara.desktop.chat_widgets import is_thought_record

    return [
        widget
        for widget in window.message_widgets.values()
        if is_thought_record(widget.message)
    ]


def test_full_chat_renders_an_expandable_thought_row_per_turn(tmp_path):
    qt_app, bridge, service, window = make_window(FullChatWindow, tmp_path)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(
            conversation_id, "what changed?", request_id="req-thought"
        )
        emit(bridge, events.TurnStarted(conversation_id=conversation_id, turn_id="turn-th"))
        emit(
            bridge,
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id="turn-th", text="Weighing it. "
            ),
        )
        emit(
            bridge,
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id="turn-th", text="Now sure."
            ),
        )
        emit(
            bridge,
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-th",
                tool_run_id="run-1",
                tool_name="calc",
            ),
        )

        thought_widgets = _reasoning_thought_widgets(window)
        assert len(thought_widgets) == 1
        assert "Weighing it. Now sure." in thought_widgets[0].message.content

        thought_widgets[0].expand_toggle.click()
        qt_app.processEvents()
        assert thought_widgets[0].content_widget.isVisibleTo(thought_widgets[0])
    finally:
        dispose(window)


def test_quick_copilot_renders_the_thought_row_and_toggles_with_all(tmp_path):
    qt_app, bridge, service, window = make_window(QuickCopilotWindow, tmp_path)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(
            conversation_id, "what changed?", request_id="req-q-thought"
        )
        service.apply_event(
            events.ReasoningDelta(
                conversation_id=conversation_id, turn_id="turn-q-th", text="Quick thinking."
            )
        )
        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-q-th",
                tool_run_id="run-q-1",
                tool_name="calc",
            )
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        thought_widgets = _reasoning_thought_widgets(window)
        assert len(thought_widgets) == 1
        assert "Quick thinking." in thought_widgets[0].message.content

        window.toggle_all_tool_activity()
        qt_app.processEvents()
        assert thought_widgets[0].content_widget.isVisibleTo(thought_widgets[0])
    finally:
        dispose(window)
