"""Agent steering: messages sent mid-generation queue above the prompt area.

The desktop conversation guard used to drop such input silently. Steering
keeps it visible in a queue strip directly above the composer and feeds the
queued messages to the agent in order once the conversation goes idle.
"""

from __future__ import annotations

import inspect
import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication, QPushButton

from zara.database import DatabaseManager
from zara.desktop.chat_widgets import SteeringQueueBar
from zara.desktop.conversation import ConversationService, ConversationStore, SteeringEntry
from zara.desktop.theme import desktop_stylesheet
from zara.desktop.windows import CopilotWindow
from zara.desktop.windows.chat import FullChatWindow
from zara.runtime import events
from zara.runtime.commands import (
    CancelTurn,
    CommandReceipt,
    RequestConversationPin,
    RequestSkillCatalog,
    SubmitTurn,
)


def action_commands(bridge):
    """Ambient per-chat pin/skill-catalog refreshes ride every conversation
    activation (settings_providers_pages); tests assert on action commands."""
    ambient = (RequestConversationPin, RequestSkillCatalog)
    return [command for command in bridge.commands if not isinstance(command, ambient)]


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


def make_copilot(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-copilot.db"))
    )
    window = CopilotWindow(bridge, service)  # type: ignore[arg-type]
    qt_app.processEvents()
    return qt_app, bridge, service, window


def make_full_chat(tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-fullchat.db"))
    )
    window = FullChatWindow(bridge, service)
    qt_app.processEvents()
    return qt_app, bridge, service, window


def dispose(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def begin_turn(service, conversation_id: str, text: str, request_id: str, turn_id: str) -> None:
    """Drive one user message through the durable service into an active turn."""
    service.add_user_message(conversation_id, text, request_id=request_id)
    receipt = CommandReceipt(request_id=request_id, turn_id=turn_id, detail="turn accepted")
    service.bind_receipt(receipt)
    service.apply_event(events.TurnStarted(turn_id=turn_id, conversation_id=conversation_id))


def complete_turn(service, conversation_id: str, turn_id: str, text: str = "reply") -> None:
    service.apply_event(
        events.AssistantComplete(turn_id=turn_id, conversation_id=conversation_id, text=text)
    )
    # The runtime host always follows the assistant completion with the turn
    # terminal; the active turn is released by the terminal, not the leg.
    service.apply_event(
        events.AgentCompleted(turn_id=turn_id, conversation_id=conversation_id, success=True)
    )


def submitted_texts(bridge) -> list[str]:
    return [
        command.text
        for command in bridge.commands
        if isinstance(command, SubmitTurn)
    ]


# -- ConversationService queue contract --------------------------------------


def test_service_rejects_blank_steering_text(tmp_path) -> None:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-blank.db"))
    )
    conversation_id = service.create_conversation().conversation.id
    with pytest.raises(ValueError):
        service.enqueue_steering(conversation_id, "   ")
    assert service.steering_entries(conversation_id) == ()


def test_service_queue_is_fifo_and_per_conversation(tmp_path) -> None:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-fifo.db"))
    )
    first = service.create_conversation().conversation.id
    second = service.create_conversation().conversation.id
    service.enqueue_steering(first, "one")
    service.enqueue_steering(first, "two")
    service.enqueue_steering(second, "other chat")

    assert [entry.text for entry in service.steering_entries(first)] == ["one", "two"]
    assert [entry.text for entry in service.steering_entries(second)] == ["other chat"]

    drained = service.pop_steering(first)
    assert drained is not None and drained.text == "one"
    assert [entry.text for entry in service.steering_entries(first)] == ["two"]


def test_service_remove_steering_drops_only_matching_entry(tmp_path) -> None:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-remove.db"))
    )
    conversation_id = service.create_conversation().conversation.id
    kept = service.enqueue_steering(conversation_id, "keep")
    dropped = service.enqueue_steering(conversation_id, "drop")

    assert service.remove_steering(conversation_id, dropped.id) is not None
    assert [entry.text for entry in service.steering_entries(conversation_id)] == ["keep"]
    assert service.remove_steering(conversation_id, "missing") is None


def test_service_prioritize_steering_moves_entry_to_front(tmp_path) -> None:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "steering-prioritize.db"))
    )
    conversation_id = service.create_conversation().conversation.id
    first = service.enqueue_steering(conversation_id, "first")
    second = service.enqueue_steering(conversation_id, "second")
    third = service.enqueue_steering(conversation_id, "third")

    assert service.prioritize_steering(conversation_id, third.id) is not None
    assert [entry.id for entry in service.steering_entries(conversation_id)] == [
        third.id,
        first.id,
        second.id,
    ]
    assert service.prioritize_steering(conversation_id, "missing") is None
    service.prioritize_steering(conversation_id, third.id)
    assert [entry.id for entry in service.steering_entries(conversation_id)] == [
        third.id,
        first.id,
        second.id,
    ]


# -- SteeringQueueBar send-now affordance -------------------------------------


def test_steering_bar_send_now_button_emits_entry_id() -> None:
    app()
    bar = SteeringQueueBar()
    try:
        bar.set_entries(
            (
                SteeringEntry(id="entry-1", text="first"),
                SteeringEntry(id="entry-2", text="second"),
            )
        )
        seen: list[str] = []
        bar.send_now_requested.connect(seen.append)

        bar.send_button("entry-2").click()

        assert seen == ["entry-2"]
    finally:
        bar.deleteLater()


def test_steering_bar_row_orders_text_remove_then_send_now() -> None:
    app()
    bar = SteeringQueueBar()
    try:
        bar.set_entries((SteeringEntry(id="entry-1", text="only"),))
        row = bar.rows_layout.itemAt(0).widget()
        row_layout = row.layout()

        assert row_layout.count() == 3
        assert row_layout.itemAt(0).widget().objectName() == "zaraSteeringQueueText"
        assert row_layout.itemAt(1).widget().objectName() == "zaraSteeringRemove"
        assert row_layout.itemAt(2).widget().objectName() == "zaraSteeringSendNow"
    finally:
        bar.deleteLater()


def test_steering_bar_send_now_accessibility() -> None:
    app()
    bar = SteeringQueueBar()
    try:
        bar.set_entries((SteeringEntry(id="entry-1", text="read the log"),))
        button = bar.send_button("entry-1")

        assert isinstance(button, QPushButton)
        assert button.text() == "➤"
        assert button.accessibleName() == "Send now queued message read the log"
        assert button.toolTip() == "Send this queued message now"
    finally:
        bar.deleteLater()


# -- Copilot window steering --------------------------------------------------


def test_copilot_queues_mid_generation_message_above_prompt(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()

        window.composer.setPlainText("actually also run the tests")
        window.submit_current_text()
        qt_app.processEvents()

        assert submitted_texts(bridge) == []
        entries = service.steering_entries(conversation_id)
        assert [entry.text for entry in entries] == ["actually also run the tests"]
        assert not window.steering_bar.isHidden()
        assert window.composer.toPlainText() == ""

        # The steering queue stays above the prompt; the slash menu
        # (#652) lives between it and the composer shell.
        layout = window.steering_bar.parentWidget().layout()
        assert layout.indexOf(window.steering_bar) < layout.indexOf(window.slash_menu)
        assert layout.indexOf(window.slash_menu) < layout.indexOf(window.composer_shell)
    finally:
        dispose(window)


def test_copilot_flushes_queue_in_order_after_turn_completes(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        window.composer.setPlainText("steer one")
        window.submit_current_text()
        window.composer.setPlainText("steer two")
        window.submit_current_text()
        qt_app.processEvents()
        assert submitted_texts(bridge) == []

        complete_turn(service, conversation_id, "turn-1")
        window.sync_from_shared_state()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["steer one"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "steer two"
        ]
        assert not window.steering_bar.isHidden()
    finally:
        dispose(window)


def test_copilot_flushes_queue_after_cancelled_turn(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        window.composer.setPlainText("still want this")
        window.submit_current_text()
        assert submitted_texts(bridge) == []

        service.apply_event(
            events.TurnCancelled(
                turn_id="turn-1", conversation_id=conversation_id, reason="user stop"
            )
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["still want this"]
        assert service.steering_entries(conversation_id) == ()
    finally:
        dispose(window)


def test_copilot_submits_directly_when_only_the_receipt_is_stale(tmp_path) -> None:
    """A stale submit receipt must not queue a message for an idle runtime.

    Under load the bridge can apply turn.started and turn.completed before
    the submit receipt is bound, leaving has_pending_request() momentarily
    true with no active turn. The runtime serializes turns itself, so the
    composer must submit directly instead of parking the text in steering;
    parking it there strands the message when the event stream stalls.
    """
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "first question", request_id="req-1")
        service.apply_event(
            events.TurnStarted(turn_id="turn-1", conversation_id=conversation_id)
        )
        service.apply_event(
            events.AssistantComplete(
                turn_id="turn-1", conversation_id=conversation_id, text="reply"
            )
        )
        service.apply_event(
            events.AgentCompleted(
                turn_id="turn-1", conversation_id=conversation_id, success=True
            )
        )
        window.sync_from_shared_state()
        assert service.get_state(conversation_id).active_turn_id is None

        window.composer.setPlainText("follow-up")
        window.submit_current_text()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["follow-up"], (
            "idle runtime (receipt merely stale) must take the message directly"
        )
        assert service.steering_entries(conversation_id) == ()
    finally:
        dispose(window)


def test_copilot_steering_chip_can_be_removed_before_flush(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        window.composer.setPlainText("keep me")
        window.submit_current_text()
        window.composer.setPlainText("drop me")
        window.submit_current_text()
        qt_app.processEvents()

        dropped = service.steering_entries(conversation_id)[1]
        button = window.steering_bar.remove_button(dropped.id)
        assert isinstance(button, QPushButton)
        button.click()
        qt_app.processEvents()

        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "keep me"
        ]

        complete_turn(service, conversation_id, "turn-1")
        window.sync_from_shared_state()
        assert submitted_texts(bridge) == ["keep me"]
    finally:
        dispose(window)


def test_copilot_send_now_interrupts_active_turn_and_delivers_first(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        chosen = service.enqueue_steering(conversation_id, "jump the queue")
        kept = service.enqueue_steering(conversation_id, "keep waiting")
        window.sync_from_shared_state()

        window.steering_bar.send_button(chosen.id).click()
        qt_app.processEvents()

        cancels = [command for command in bridge.commands if isinstance(command, CancelTurn)]
        assert [command.turn_id for command in cancels] == ["turn-1"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "jump the queue",
            "keep waiting",
        ]
        assert submitted_texts(bridge) == []

        service.apply_event(
            events.TurnCancelled(
                turn_id="turn-1", conversation_id=conversation_id, reason="send now"
            )
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["jump the queue"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "keep waiting"
        ]
    finally:
        dispose(window)


def test_copilot_send_now_submits_only_the_clicked_entry_under_controller_sync(tmp_path) -> None:
    """One send-now click must not recursively flush a sibling entry.

    The desktop controller connects conversation_changed straight back to
    sync_from_shared_state (controller._on_surface_conversation_changed,
    single-window branch). _submit_turn_text emits conversation_changed
    before the command reaches the bridge, so with the receipt still in
    flight the turn is not yet active and an unguarded flush would pop the
    sibling entry and submit it too, in inverted order.
    """
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        window.conversation_changed.connect(lambda _update: window.sync_from_shared_state())
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        service.enqueue_steering(conversation_id, "flushed-on-finish")
        chosen = service.enqueue_steering(conversation_id, "clicked")
        kept = service.enqueue_steering(conversation_id, "should-stay-queued")
        window.sync_from_shared_state()

        complete_turn(service, conversation_id, "turn-1")
        window.sync_from_shared_state()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["flushed-on-finish"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "clicked",
            "should-stay-queued",
        ]
        assert service.get_state(conversation_id).active_turn_id is None

        bridge.commands.clear()
        window.steering_bar.send_button(chosen.id).click()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["clicked"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "should-stay-queued"
        ]
    finally:
        dispose(window)


def test_copilot_queue_follows_conversation_binding(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        first = window.current_conversation_id
        begin_turn(service, first, "first question", "req-1", "turn-1")
        window.sync_from_shared_state()
        window.composer.setPlainText("queued in first")
        window.submit_current_text()
        assert not window.steering_bar.isHidden()

        window.new_chat()
        qt_app.processEvents()
        second = window.current_conversation_id
        assert second != first
        assert service.steering_entries(second) == ()
        assert window.steering_bar.isHidden()

        window.bind_conversation(first)
        qt_app.processEvents()
        assert not window.steering_bar.isHidden()
        assert [entry.text for entry in service.steering_entries(first)] == [
            "queued in first"
        ]
        assert submitted_texts(bridge) == []
    finally:
        dispose(window)


def test_copilot_idle_submit_keeps_normal_path(tmp_path) -> None:
    qt_app, bridge, service, window = make_copilot(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        window.composer.setPlainText("normal turn")
        window.submit_current_text()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["normal turn"]
        assert service.steering_entries(conversation_id) == ()
        assert window.steering_bar.isHidden()
    finally:
        dispose(window)


# -- Full chat window mirrors the copilot behavior ----------------------------


def test_full_chat_send_now_submits_entry_when_idle(tmp_path) -> None:
    qt_app, bridge, service, window = make_full_chat(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        entry = service.enqueue_steering(conversation_id, "send me now")
        window._refresh_steering_bar()

        window.steering_bar.send_button(entry.id).click()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["send me now"]
        assert service.steering_entries(conversation_id) == ()
    finally:
        dispose(window)


def test_full_chat_send_now_interrupts_active_turn_and_delivers_first(tmp_path) -> None:
    qt_app, bridge, service, window = make_full_chat(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.apply_conversation_update(None)
        kept = service.enqueue_steering(conversation_id, "keep waiting")
        chosen = service.enqueue_steering(conversation_id, "jump the queue")
        window.apply_conversation_update(None)

        window.steering_bar.send_button(chosen.id).click()
        qt_app.processEvents()

        cancels = [command for command in bridge.commands if isinstance(command, CancelTurn)]
        assert [command.turn_id for command in cancels] == ["turn-1"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "jump the queue",
            "keep waiting",
        ]
        assert submitted_texts(bridge) == []

        service.apply_event(
            events.TurnCancelled(
                turn_id="turn-1", conversation_id=conversation_id, reason="send now"
            )
        )
        window.apply_conversation_update(None)
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["jump the queue"]

        submitted = bridge.commands[-1]
        service.bind_receipt(
            CommandReceipt(
                request_id=submitted.request_id, turn_id="turn-2", detail="turn accepted"
            )
        )
        service.apply_event(events.TurnStarted(turn_id="turn-2", conversation_id=conversation_id))
        complete_turn(service, conversation_id, "turn-2")
        window.apply_conversation_update(None)
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["jump the queue", "keep waiting"]
    finally:
        dispose(window)


def test_full_chat_send_now_ignores_unknown_entry_id(tmp_path) -> None:
    qt_app, bridge, service, window = make_full_chat(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.apply_conversation_update(None)
        bridge.commands.clear()

        window._send_steering_entry_now("missing")
        qt_app.processEvents()

        assert action_commands(bridge) == []
        assert service.steering_entries(conversation_id) == ()
    finally:
        dispose(window)


def test_full_chat_send_now_submits_only_the_clicked_entry_under_controller_sync(tmp_path) -> None:
    """One send-now click must not recursively flush a sibling entry.

    The desktop controller connects conversation_changed straight back to
    apply_conversation_update (controller._on_surface_conversation_changed,
    split-window branch), and that sync runs the idle flush. The submit
    receipt is still in flight after send-now removes the entry, so the
    turn is not yet active and an unguarded flush would pop the sibling
    entry and submit it too, in inverted order.
    """
    qt_app, bridge, service, window = make_full_chat(tmp_path)
    try:
        window.conversation_changed.connect(lambda update: window.apply_conversation_update(update))
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.apply_conversation_update(None)
        service.enqueue_steering(conversation_id, "flushed-on-finish")
        chosen = service.enqueue_steering(conversation_id, "clicked")
        kept = service.enqueue_steering(conversation_id, "should-stay-queued")
        window.apply_conversation_update(None)

        complete_turn(service, conversation_id, "turn-1")
        window.apply_conversation_update(None)
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["flushed-on-finish"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "clicked",
            "should-stay-queued",
        ]
        assert service.get_state(conversation_id).active_turn_id is None

        bridge.commands.clear()
        window.steering_bar.send_button(chosen.id).click()
        qt_app.processEvents()

        assert submitted_texts(bridge) == ["clicked"]
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "should-stay-queued"
        ]
    finally:
        dispose(window)


def test_full_chat_queues_mid_generation_message(tmp_path) -> None:
    qt_app, bridge, service, window = make_full_chat(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        begin_turn(service, conversation_id, "first question", "req-1", "turn-1")
        window.apply_conversation_update(None)

        window.composer.setPlainText("steer the full chat too")
        window.submit_current_text()
        qt_app.processEvents()

        assert submitted_texts(bridge) == []
        assert [entry.text for entry in service.steering_entries(conversation_id)] == [
            "steer the full chat too"
        ]
        assert not window.steering_bar.isHidden()
        layout = window.steering_bar.parentWidget().layout()
        assert layout.indexOf(window.steering_bar) < layout.indexOf(window.goal_label)
        assert layout.indexOf(window.goal_label) < layout.indexOf(window.slash_menu)
        assert layout.indexOf(window.slash_menu) < layout.indexOf(window.composer_shell)

        complete_turn(service, conversation_id, "turn-1")
        window.apply_conversation_update(None)
        qt_app.processEvents()
        assert submitted_texts(bridge) == ["steer the full chat too"]
    finally:
        dispose(window)


# -- Theme surface ------------------------------------------------------------


def test_stylesheet_styles_the_steering_queue_strip() -> None:
    stylesheet = desktop_stylesheet("outrun")
    assert "QFrame#zaraSteeringQueue" in stylesheet
    assert "QPushButton#zaraSteeringRemove" in stylesheet
    assert "QPushButton#zaraSteeringSendNow" in stylesheet


# -- Event filter regression guard --------------------------------------------


def test_copilot_window_never_installs_an_application_event_filter() -> None:
    """The app-wide steering filter segfaulted on concurrent widget teardown."""
    init_source = inspect.getsource(CopilotWindow.__init__)
    assert "installEventFilter" not in init_source
