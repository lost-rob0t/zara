"""Subagent status/expansion in the chat activity layers (#647).

The runtime half (PR #661) already publishes the subagent lifecycle on the
existing generic tool-event family — spawn rides ``tool.started`` and the
background-run seam settles it with ``tool.completed``/``tool.failed``/
``tool.cancelled``, all carrying ``tool_name="subagent"``. No new wire
vocabulary exists or is added here; this suite pins the presentation half:

- the #653 collapsed summary row counts subagent runs as their own segment
  ("2 commands, 1 subagent") instead of generic tool calls;
- the expanded layer renders an inspectable subagent segment: live status
  word (queued/running/completed/failed/cancelled), the child call tally,
  and the child's synthesized result inline;
- child tool rows (own coordinator turn ids, conversation-unbound) attach
  as child activity of the nearest preceding subagent run;
- stale running state can never survive cancellation/failure: terminal
  status always wins.
"""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtWidgets import QApplication, QVBoxLayout, QWidget

from zara.database import DatabaseManager
from zara.desktop.chat_widgets import (
    ActivitySummaryRow,
    MessageWidget,
    TranscriptRenderer,
    activity_summary_label,
    is_subagent_record,
    subagent_child_call_counts,
    turn_activity_counts,
)
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.runtime import events
from t.test_quick_copilot import app


@pytest.fixture(autouse=True)
def _ensure_qapplication():
    app()


def tool_record(**overrides) -> MessageRecord:
    fields = dict(
        id="tool-1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.TOOL,
        content="web_search: results",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
        tool_run_id="run-1",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def subagent_record(**overrides) -> MessageRecord:
    fields = dict(
        id="sub-1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.TOOL,
        content="subagent: running",
        status=MessageStatus.STREAMING,
        created_at="now",
        updated_at="now",
        tool_run_id="subrun-1",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def chat_record(role: MessageRole, message_id: str, turn_id: str) -> MessageRecord:
    return MessageRecord(
        id=message_id,
        conversation_id="c1",
        sequence=0,
        role=role,
        content="question" if role is MessageRole.USER else "answer",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
        turn_id=turn_id,
    )


def make_service(tmp_path) -> tuple[ConversationService, object]:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "subagent-ui.db"))
    )
    state = service.create_conversation("Subagents")
    return service, state


# -- collapsed summary (#653 layer) --------------------------------------


def test_summary_counts_subagent_runs_separately():
    records = [
        tool_record(id="t1", content="bash: ls", tool_run_id="r1"),
        tool_record(id="t2", content="web_search: hits", tool_run_id="r2"),
        subagent_record(id="s1", content="subagent: running"),
    ]
    counts = turn_activity_counts(records)
    assert counts.commands == 1
    assert counts.tool_calls == 1, "subagent runs are not generic tool calls"
    assert counts.subagents == 1
    assert activity_summary_label(counts) == "1 command, 1 tool call, 1 subagent"


def test_summary_label_pluralizes_subagents():
    records = [
        subagent_record(id="s1"),
        subagent_record(id="s2"),
    ]
    assert activity_summary_label(turn_activity_counts(records)) == "2 subagents"


def test_summary_row_shows_subagent_segment_live():
    qt_app = app()
    row = ActivitySummaryRow([subagent_record()])
    try:
        assert row.text() == "1 subagent"
        row.set_records([
            subagent_record(id="s1", status=MessageStatus.COMPLETE,
                            content="subagent: done"),
            tool_record(id="t1", content="bash: ls", tool_run_id="r1"),
        ])
        assert row.text() == "1 command, 1 subagent"
        qt_app.processEvents()
    finally:
        row.deleteLater()
        qt_app.processEvents()


# -- expanded subagent segment -------------------------------------------


def test_expanded_subagent_card_shows_status_and_result():
    qt_app = app()
    widget = MessageWidget(
        subagent_record(
            status=MessageStatus.COMPLETE,
            content="subagent: The answer is 4.",
        )
    )
    try:
        assert widget.expand_toggle.isVisibleTo(widget)
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget)
        assert "completed" in widget.body_text
        assert "The answer is 4." in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_running_subagent_card_is_inspectable_with_status_word():
    qt_app = app()
    widget = MessageWidget(subagent_record())
    try:
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert widget.content_widget.isVisibleTo(widget), (
            "a running subagent must expose its segment, not hide bare status"
        )
        assert "running" in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_subagent_card_reports_child_call_counts():
    qt_app = app()
    widget = MessageWidget(
        subagent_record(content="subagent: running")
    )
    try:
        widget.set_child_call_count(2)
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "2 child calls" in widget.body_text

        widget.set_child_call_count(1)
        qt_app.processEvents()
        assert "1 child call" in widget.body_text
        assert "2 child calls" not in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_is_subagent_record_classifies_only_subagent_rows():
    assert is_subagent_record(subagent_record())
    assert not is_subagent_record(tool_record(content="bash: ls"))
    assert not is_subagent_record(
        MessageRecord(
            id="a1",
            conversation_id="c1",
            sequence=0,
            role=MessageRole.ASSISTANT,
            content="subagent: not mine",
            status=MessageStatus.COMPLETE,
            created_at="now",
            updated_at="now",
        )
    )


# -- child activity grouping ---------------------------------------------


def renderer_messages() -> list[MessageRecord]:
    return [
        chat_record(MessageRole.USER, "u1", "turn-1"),
        subagent_record(id="s1", content="subagent: running"),
        tool_record(id="c1", content="bash: cargo test", tool_run_id="child-r1",
                    turn_id="child-turn-1"),
        tool_record(id="c2", content="web_search: hits", tool_run_id="child-r2",
                    turn_id="child-turn-1"),
        chat_record(MessageRole.ASSISTANT, "a1", "turn-1"),
    ]


class WidgetHost(QWidget):
    def __init__(self) -> None:
        super().__init__()
        self.layout = QVBoxLayout(self)


def test_child_tool_rows_count_toward_their_subagent_segment():
    qt_app = app()
    host = WidgetHost()
    renderer = TranscriptRenderer(host.layout)
    try:
        renderer.render(renderer_messages())
        qt_app.processEvents()
        counts = subagent_child_call_counts(renderer_messages())
        assert counts == {"s1": 2}
        widget = renderer.widget_for("s1")
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "2 child calls" in widget.body_text
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_child_rows_without_a_preceding_subagent_stay_generic():
    messages = [
        chat_record(MessageRole.USER, "u1", "turn-1"),
        tool_record(id="c1", content="bash: ls", tool_run_id="child-r1",
                    turn_id="child-turn-1"),
        chat_record(MessageRole.ASSISTANT, "a1", "turn-1"),
    ]
    assert subagent_child_call_counts(messages) == {}


def test_renderer_updates_child_counts_as_child_rows_arrive():
    qt_app = app()
    host = WidgetHost()
    renderer = TranscriptRenderer(host.layout)
    try:
        messages = renderer_messages()
        renderer.render(messages)
        qt_app.processEvents()
        child = tool_record(id="c3", content="read_file: text",
                            tool_run_id="child-r3", turn_id="child-turn-1")
        renderer.render(messages + [child])
        qt_app.processEvents()
        widget = renderer.widget_for("s1")
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "3 child calls" in widget.body_text
    finally:
        host.deleteLater()
        qt_app.processEvents()


# -- terminal status always wins -----------------------------------------


def test_cancelled_parent_turn_marks_running_subagent_cancelled(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-1",
            tool_name="subagent",
            tool_run_id="subrun-1",
        )
    )
    service.apply_event(events.TurnCancelled(conversation_id=conversation_id,
                                             turn_id="turn-1",
                                             reason="stopped"))
    message = state.message_by_id(
        [m.id for m in state.messages if m.tool_run_id == "subrun-1"][0]
    )
    assert message.status is MessageStatus.CANCELLED

    qt_app = app()
    widget = MessageWidget(message)
    try:
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "cancelled" in widget.body_text
        assert "running" not in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_failed_subagent_run_renders_failed_status(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-1",
            tool_name="subagent",
            tool_run_id="subrun-1",
        )
    )
    service.apply_event(
        events.ToolFailed(
            conversation_id=conversation_id,
            turn_id="turn-1",
            tool_name="subagent",
            tool_run_id="subrun-1",
            reason="child turn failed",
        )
    )
    message = state.message_by_id(
        [m.id for m in state.messages if m.tool_run_id == "subrun-1"][0]
    )
    assert message.status is MessageStatus.ERROR

    qt_app = app()
    widget = MessageWidget(message)
    try:
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "failed" in widget.body_text
        assert "running" not in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_completed_subagent_row_carries_child_result_inline(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-1",
            tool_name="subagent",
            tool_run_id="subrun-1",
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-1",
            tool_name="subagent",
            tool_run_id="subrun-1",
            success=True,
            result="child synthesis text",
        )
    )
    message = state.message_by_id(
        [m.id for m in state.messages if m.tool_run_id == "subrun-1"][0]
    )

    qt_app = app()
    widget = MessageWidget(message)
    try:
        widget.expand_toggle.click()
        qt_app.processEvents()
        assert "completed" in widget.body_text
        assert "child synthesis text" in widget.body_text
    finally:
        widget.deleteLater()
        qt_app.processEvents()
