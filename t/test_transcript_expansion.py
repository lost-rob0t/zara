"""Transcript expansion layers and coalesced streaming updates.

Covers Forgejo #653 (one collapsed summary row per inter-message gap:
bash commands, thoughts, other tool calls — expanding reveals the
intermediate steps in order, counts tick live) and #649 (streaming
turns coalesce persistence and delta-driven body re-renders instead of
paying per token; transcript rows append without rebuilding).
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
    turn_activity_counts,
)
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    ConversationUpdate,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.runtime import events
from zara.runtime.commands import CommandReceipt
from t.test_quick_copilot import FakeBridge, app


@pytest.fixture(autouse=True)
def _ensure_qapplication():
    app()


def make_service(tmp_path, store=None) -> tuple[ConversationService, object, "CountingStore"]:
    if store is None:
        store = CountingStore(ConversationStore(DatabaseManager(tmp_path / "expansion.db")))
    service = ConversationService(store)
    state = service.create_conversation("Expansion")
    return service, state, store


class CountingStore:
    """Save-counting wrapper over the real store for persistence bounds."""

    def __init__(self, store) -> None:
        self._store = store
        self.calls: list[tuple[MessageRole, MessageStatus]] = []

    def save_message(self, message: MessageRecord) -> None:
        self.calls.append((message.role, message.status))
        self._store.save_message(message)

    def saves_of(self, role: MessageRole, status: MessageStatus) -> int:
        return self.calls.count((role, status))

    def __getattr__(self, name):
        return getattr(self._store, name)


def start_stream_turn(service, state, conversation_id, *, turn_id="turn-expand"):
    service.add_user_message(conversation_id, "expand me", request_id="req-expand")
    service.bind_receipt(CommandReceipt(request_id="req-expand", turn_id=turn_id))
    service.apply_event(
        events.TurnStarted(conversation_id=conversation_id, turn_id=turn_id)
    )
    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id=turn_id)
    )
    return turn_id


# -- #649: persistence coalescing ---------------------------------------


def test_streaming_deltas_coalesce_message_persistence(tmp_path):
    service, state, store = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_stream_turn(service, state, conversation_id)

    for index in range(60):
        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id,
                turn_id="turn-expand",
                text=f"word{index} ",
            )
        )
    streaming_saves = store.saves_of(MessageRole.ASSISTANT, MessageStatus.STREAMING)
    assert streaming_saves <= 4, (
        f"60 deltas must not persist per token; saw {streaming_saves} streaming saves"
    )

    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-expand",
            text="".join(f"word{index} " for index in range(60)),
        )
    )
    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "expansion.db"))
    ).get_state(conversation_id)
    assistant = reloaded.latest_message(role=MessageRole.ASSISTANT)
    assert assistant is not None
    assert assistant.content == "".join(f"word{index} " for index in range(60))
    assert assistant.status is MessageStatus.COMPLETE


def test_flush_streaming_saves_drains_pending_and_reports_the_count(tmp_path):
    service, state, store = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_stream_turn(service, state, conversation_id)
    for index in range(5):
        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-expand", text=str(index)
            )
        )
    assert service.has_streaming_saves()

    flushed = service.flush_streaming_saves()
    assert flushed >= 1
    assert not service.has_streaming_saves()
    assert service.flush_streaming_saves() == 0

    persisted = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "expansion.db"))
    ).get_state(conversation_id)
    assistant = persisted.latest_message(role=MessageRole.ASSISTANT)
    assert assistant is not None
    assert assistant.content == "01234"


def test_tool_rows_persist_immediately_while_text_streams(tmp_path):
    service, state, store = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_stream_turn(service, state, conversation_id)
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-expand", text="checking "
        )
    )
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-expand",
            tool_run_id="run-x",
            tool_name="web_search",
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-expand",
            tool_run_id="run-x",
            tool_name="web_search",
            result="done",
        )
    )

    persisted = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "expansion.db"))
    ).get_state(conversation_id)
    tools = [
        message
        for message in persisted.messages
        if message.role is MessageRole.TOOL and message.tool_run_id == "run-x"
    ]
    assert len(tools) == 1
    assert tools[0].content == "web_search: done"


def test_sixty_tool_call_turn_stays_bounded_and_durable(tmp_path):
    service, state, store = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_stream_turn(service, state, conversation_id)

    for index in range(60):
        name = "bash" if index % 2 else "web_search"
        service.apply_event(
            events.AssistantDelta(
                conversation_id=conversation_id,
                turn_id="turn-expand",
                text=f"step{index} ",
            )
        )
        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-expand",
                tool_run_id=f"run-{index}",
                tool_name=name,
            )
        )
        service.apply_event(
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-expand",
                tool_run_id=f"run-{index}",
                tool_name=name,
            )
        )

    streaming_saves = store.saves_of(MessageRole.ASSISTANT, MessageStatus.STREAMING)
    assert streaming_saves <= 12, (
        f"streaming legs persisted per event: {streaming_saves} saves for 60 deltas"
    )

    persisted = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "expansion.db"))
    ).get_state(conversation_id)
    mid_turn_tools = [
        message for message in persisted.messages if message.role is MessageRole.TOOL
    ]
    assert len(mid_turn_tools) == 60, "tool rows must stay durable mid-turn"

    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-expand",
            text="".join(f"step{index} " for index in range(60)),
        )
    )
    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "expansion.db"))
    ).get_state(conversation_id)
    final_leg = reloaded.latest_message(role=MessageRole.ASSISTANT)
    assert final_leg is not None
    assert final_leg.content.endswith("step59 ")
    assert final_leg.status is MessageStatus.COMPLETE


# -- #653: counting ------------------------------------------------------


def tool_record(**overrides) -> MessageRecord:
    fields = dict(
        id="tool-1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.TOOL,
        content="bash: ls -la",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
        tool_run_id="run-1",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def test_counts_commands_bash_only_thoughts_and_other_tools():
    records = [
        tool_record(id="t1", content="bash: ls -la", tool_run_id="run-1"),
        tool_record(id="t2", content="bash: cargo test", tool_run_id="run-2"),
        tool_record(id="t3", content="web_search: results", tool_run_id="run-3"),
        tool_record(id="t4", content="read_file: contents", tool_run_id="run-4"),
    ]
    counts = turn_activity_counts(records)
    assert counts.commands == 2
    assert counts.tool_calls == 2
    assert counts.thoughts == 0, "no thought carrier exists in the event stream yet"


def test_summary_label_omits_zero_segments_and_pluralizes():
    assert activity_summary_label(
        turn_activity_counts([tool_record(content="bash: ls")])
    ) == "1 command"
    assert activity_summary_label(
        turn_activity_counts([
            tool_record(id="t1", content="bash: ls", tool_run_id="r1"),
            tool_record(id="t2", content="bash: git status", tool_run_id="r2"),
            tool_record(id="t3", content="list_dir: files", tool_run_id="r3"),
        ])
    ) == "2 commands, 1 tool call"
    assert activity_summary_label(turn_activity_counts([])) == "Activity"


def test_activity_row_updates_its_label_when_records_change():
    qt_app = app()
    row = ActivitySummaryRow([tool_record(content="bash: ls")])
    try:
        assert row.text() == "1 command"
        row.set_records([
            tool_record(content="bash: ls", tool_run_id="run-1"),
            tool_record(id="t2", content="bash: git status", tool_run_id="run-2"),
            tool_record(id="t3", content="search_text: hits", tool_run_id="run-3"),
        ])
        assert row.text() == "2 commands, 1 tool call"
        qt_app.processEvents()
    finally:
        row.deleteLater()
        qt_app.processEvents()


# -- #653: transcript layout --------------------------------------------


class WidgetHost(QWidget):
    def __init__(self) -> None:
        super().__init__()
        self.layout = QVBoxLayout(self)


def make_renderer(host: WidgetHost, created: list[MessageWidget]) -> TranscriptRenderer:
    def factory(message: MessageRecord) -> MessageWidget:
        widget = MessageWidget(message)
        created.append(widget)
        return widget

    return TranscriptRenderer(host.layout, widget_factory=factory)


def host_records() -> list[MessageRecord]:
    return [
        MessageRecord(
            id="u1",
            conversation_id="c1",
            sequence=0,
            role=MessageRole.USER,
            content="question",
            status=MessageStatus.COMPLETE,
            created_at="now",
            updated_at="now",
        ),
        tool_record(id="t1", content="bash: ls -la", tool_run_id="run-1"),
        tool_record(id="t2", content="web_search: hits", tool_run_id="run-2"),
        MessageRecord(
            id="a1",
            conversation_id="c1",
            sequence=3,
            role=MessageRole.ASSISTANT,
            content="answer",
            status=MessageStatus.COMPLETE,
            created_at="now",
            updated_at="now",
        ),
    ]


def test_transcript_top_level_shows_only_chat_bubbles():
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)
    try:
        renderer.render(host_records())
        qt_app.processEvents()
        visible = [
            widget
            for widget in renderer.widgets.values()
            if widget.isVisibleTo(host)
        ]
        assert [widget.message.id for widget in visible] == ["u1", "a1"], (
            "top level must show only user/assistant bubbles"
        )
        rows = renderer.activity_rows()
        assert len(rows) == 1, "one contiguous activity run collapses into one row"
        assert rows[0].text() == "1 command, 1 tool call"
        assert rows[0].isVisibleTo(host)
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_expanding_the_summary_row_reveals_steps_in_order():
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)
    try:
        renderer.render(host_records())
        qt_app.processEvents()
        row = renderer.activity_rows()[0]
        tool_widgets = [renderer.widget_for("t1"), renderer.widget_for("t2")]
        assert all(not widget.isVisibleTo(host) for widget in tool_widgets)

        row.set_expanded(True)
        qt_app.processEvents()
        assert all(widget.isVisibleTo(host) for widget in tool_widgets)
        layout_order = [
            host.layout.itemAt(index).widget()
            for index in range(host.layout.count())
        ]
        positions = [layout_order.index(widget) for widget in tool_widgets]
        assert positions == sorted(positions), "steps reveal in record order"

        row.set_expanded(False)
        qt_app.processEvents()
        assert all(not widget.isVisibleTo(host) for widget in tool_widgets)
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_renderer_appends_new_rows_without_rebuilding_existing_widgets():
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)
    try:
        records = host_records()
        renderer.render(records)
        qt_app.processEvents()
        baseline = len(created)
        original = [renderer.widget_for("u1"), renderer.widget_for("a1")]

        for index in range(60):
            records.append(
                tool_record(
                    id=f"t-{index}",
                    content=f"bash: step {index}",
                    tool_run_id=f"run-{index}",
                )
            )
            renderer.render(records)
        qt_app.processEvents()

        appended = len(created) - baseline
        assert appended == 60, f"each new row must append one widget, got {appended}"
        assert renderer.widget_for("u1") is original[0]
        assert renderer.widget_for("a1") is original[1]
        rows = renderer.activity_rows()
        assert len(rows) == 2, "one row per gap: user→tools and assistant→tools"
        assert rows[1].text() == "60 commands"
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_renderer_slides_the_visible_window_without_rebuilding(tmp_path):
    """Quick's last-6 projection: appending slides the window — the head
    row is discarded, every surviving row keeps its widget, and the gap
    bookkeeping follows the moved head."""
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)

    def record(record_id: str, role: MessageRole, content: str, sequence: int):
        return MessageRecord(
            id=record_id,
            conversation_id="c1",
            sequence=sequence,
            role=role,
            content=content,
            status=MessageStatus.COMPLETE,
            created_at="now",
            updated_at="now",
            tool_run_id=record_id if role is MessageRole.TOOL else None,
        )

    records = [
        record("u1", MessageRole.USER, "question", 0),
        record("t1", MessageRole.TOOL, "bash: one", 1),
        record("t2", MessageRole.TOOL, "bash: two", 2),
        record("a1", MessageRole.ASSISTANT, "answer", 3),
        record("t3", MessageRole.TOOL, "list_dir: files", 4),
        record("a2", MessageRole.ASSISTANT, "done", 5),
    ]
    try:
        renderer.render(records)
        qt_app.processEvents()
        baseline = len(created)
        kept = [renderer.widget_for(rid) for rid in ("t1", "t2", "a1", "t3", "a2")]

        records.append(record("t4", MessageRole.TOOL, "bash: three", 6))
        renderer.render(records[1:])
        qt_app.processEvents()

        assert renderer.widget_for("u1") is None, "slid-off head row is discarded"
        assert [
            renderer.widget_for(rid) for rid in ("t1", "t2", "a1", "t3", "a2")
        ] == kept, "surviving rows keep their widgets"
        assert len(created) - baseline == 1, "the slide appends exactly one widget"
        assert renderer.widget_for("t4") is not None
        rows = renderer.activity_rows()
        assert sorted(row.text() for row in rows) == [
            "1 command",
            "1 tool call",
            "2 commands",
        ], "one summary row per gap after the slide"
    finally:
        host.deleteLater()
        qt_app.processEvents()


def test_renderer_slide_rekeys_a_head_gap_and_keeps_expansion_working():
    qt_app = app()
    host = WidgetHost()
    created: list[MessageWidget] = []
    renderer = make_renderer(host, created)

    def record(record_id: str, role: MessageRole, content: str, sequence: int):
        return MessageRecord(
            id=record_id,
            conversation_id="c1",
            sequence=sequence,
            role=role,
            content=content,
            status=MessageStatus.COMPLETE,
            created_at="now",
            updated_at="now",
            tool_run_id=record_id if role is MessageRole.TOOL else None,
        )

    records = [
        record("t1", MessageRole.TOOL, "bash: one", 0),
        record("t2", MessageRole.TOOL, "bash: two", 1),
        record("u1", MessageRole.USER, "question", 2),
        record("a1", MessageRole.ASSISTANT, "answer", 3),
        record("t3", MessageRole.TOOL, "list_dir: files", 4),
        record("t4", MessageRole.TOOL, "search_text: hits", 5),
    ]
    try:
        renderer.render(records)
        records.append(record("t5", MessageRole.TOOL, "web_search: more", 6))
        renderer.render(records[1:])
        qt_app.processEvents()

        assert renderer.widget_for("t1") is None
        kept = [renderer.widget_for(rid) for rid in ("t2", "t3", "t4", "t5")]
        assert all(widget is not None for widget in kept)
        rows = renderer.activity_rows()
        assert sorted(row.text() for row in rows) == [
            "1 command",
            "3 tool calls",
        ], "head gap re-keys to t2 instead of vanishing"
        head_row = next(row for row in rows if row.text() == "1 command")

        head_row.set_expanded(True)
        qt_app.processEvents()
        assert kept[0].isVisibleTo(host), "the re-keyed gap still reveals its steps"
    finally:
        host.deleteLater()
        qt_app.processEvents()


# -- #649: coalesced body rendering -------------------------------------


def stream_record(status: MessageStatus, content: str) -> MessageRecord:
    return MessageRecord(
        id="s1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content=content,
        status=status,
        created_at="now",
        updated_at="now",
    )


def test_streaming_body_renders_coalesce_into_one_pass(monkeypatch):
    qt_app = app()
    widget = MessageWidget(stream_record(MessageStatus.PENDING, ""))
    rendered: list[str] = []
    monkeypatch.setattr(widget, "_render_content", lambda message, content: rendered.append(content))
    try:
        for index in range(20):
            widget.set_message(
                stream_record(MessageStatus.STREAMING, f"partial {index}")
            )
        assert rendered == [], "streaming bodies must not re-render synchronously"

        qt_app.processEvents()
        assert rendered == ["partial 19"], "one coalesced pass per event-loop batch"

        widget.set_message(stream_record(MessageStatus.COMPLETE, "final"))
        assert rendered == ["partial 19", "final"], "terminal states render immediately"
        qt_app.processEvents()
        assert rendered == ["partial 19", "final"]
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_non_streaming_content_updates_render_immediately(monkeypatch):
    qt_app = app()
    widget = MessageWidget(stream_record(MessageStatus.COMPLETE, "first"))
    rendered: list[str] = []
    monkeypatch.setattr(widget, "_render_content", lambda message, content: rendered.append(content))
    try:
        widget.set_message(stream_record(MessageStatus.COMPLETE, "second"))
        assert rendered == ["second"]
    finally:
        widget.deleteLater()
        qt_app.processEvents()


# -- #653: window surfaces ----------------------------------------------


def find_summary_rows(window) -> list[ActivitySummaryRow]:
    return [
        window.message_layout.itemAt(index).widget()
        for index in range(window.message_layout.count())
        if isinstance(window.message_layout.itemAt(index).widget(), ActivitySummaryRow)
    ]


def test_quick_surface_folds_activity_into_one_live_row_per_gap(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "quick.db")))
    from zara.desktop.windows import QuickCopilotWindow

    window = QuickCopilotWindow(bridge, service)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "run things", request_id="req-live")
        window.sync_from_shared_state()
        for event in [
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-live"),
            events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-live"),
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-live", text="On it. "
            ),
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-a",
                tool_name="bash",
            ),
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-a",
                tool_name="bash",
            ),
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-b",
                tool_name="web_search",
            ),
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-b",
                tool_name="web_search",
            ),
        ]:
            service.apply_event(event)
        window.sync_from_shared_state()
        qt_app.processEvents()

        rows = find_summary_rows(window)
        assert len(rows) == 1, "one inter-message gap, one summary row"
        assert rows[0].text() == "1 command, 1 tool call"
        assert rows[0].isVisibleTo(window)
        tool_widget = window.message_widgets[
            next(
                message.id
                for message in service.get_state(conversation_id).messages
                if message.tool_run_id == "run-a"
            )
        ]
        assert not tool_widget.isVisibleTo(window), "cards stay collapsed by default"

        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-c",
                tool_name="bash",
            ),
        )
        service.apply_event(
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-live",
                tool_run_id="run-c",
                tool_name="bash",
            ),
        )
        window.sync_from_shared_state()
        qt_app.processEvents()
        assert rows[0].text() == "2 commands, 1 tool call", "counts tick live mid-turn"

        rows[0].set_expanded(True)
        qt_app.processEvents()
        assert tool_widget.isVisibleTo(window)
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


def test_thoughts_toggle_opens_and_closes_the_expansion_layers(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "toggle.db")))
    from zara.desktop.windows import QuickCopilotWindow

    window = QuickCopilotWindow(bridge, service)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "toggle", request_id="req-toggle")
        for event in [
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-toggle"),
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-toggle",
                tool_run_id="run-t",
                tool_name="list_dir",
            ),
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-toggle",
                tool_run_id="run-t",
                tool_name="list_dir",
            ),
        ]:
            service.apply_event(event)
        window.sync_from_shared_state()
        qt_app.processEvents()

        row = find_summary_rows(window)[0]
        assert not row.expanded
        window.thoughts_button.click()
        qt_app.processEvents()
        assert row.expanded
        window.thoughts_button.click()
        qt_app.processEvents()
        assert not row.expanded
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


def test_full_chat_surface_projects_the_same_expansion_layers(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "full.db")))
    from zara.desktop.windows import FullChatWindow

    window = FullChatWindow(bridge, service)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "full", request_id="req-full")
        for event in [
            events.TurnStarted(conversation_id=conversation_id, turn_id="turn-full"),
            events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-full"),
            events.AssistantDelta(
                conversation_id=conversation_id, turn_id="turn-full", text="Working. "
            ),
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-full",
                tool_run_id="run-f",
                tool_name="bash",
            ),
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-full",
                tool_run_id="run-f",
                tool_name="bash",
            ),
        ]:
            service.apply_event(event)
        window.apply_conversation_update(
            ConversationUpdate(conversation_id=conversation_id, message_ids=())
        )
        qt_app.processEvents()

        rows = find_summary_rows(window)
        assert len(rows) == 1
        assert rows[0].text() == "1 command"
        visible = [
            widget
            for widget in window.message_widgets.values()
            if widget.isVisibleTo(window)
        ]
        assert [widget.message.role for widget in visible] == [
            MessageRole.USER,
            MessageRole.ASSISTANT,
        ]
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()
