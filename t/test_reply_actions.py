"""Per-reply chat function buttons: copy and regenerate on AI messages."""

from __future__ import annotations

import concurrent.futures
import os
from types import SimpleNamespace

import pytest

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Qt, Signal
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
from zara.runtime.commands import (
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
    # Conversation load submits one goal-banner read (#650); fixtures assert
    # the stimulus under test, so the construction baseline is cleared.
    bridge.commands.clear()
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


def test_code_copy_button_puts_exact_block_text_on_clipboard():
    qt_app = app()
    content = (
        "before\n```python\nFIRST_BLOCK = 1\n```\n"
        "middle\n```python\nSECOND_BLOCK = 2\n```\nafter"
    )
    widget = MessageWidget(record(content=content))
    try:
        assert len(widget.code_copy_buttons) == 2
        widget.code_copy_buttons[0].click()
        qt_app.processEvents()
        assert QApplication.clipboard().text() == "FIRST_BLOCK = 1\n"
        widget.code_copy_buttons[1].click()
        qt_app.processEvents()
        assert QApplication.clipboard().text() == "SECOND_BLOCK = 2\n"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_stale_code_copy_button_still_copies_its_own_block():
    """Streaming re-render repro: a click racing the rebuild must not
    re-read the rebuilt block list by an outdated positional index."""
    qt_app = app()
    initial = (
        "before\n```python\nfirst = 1\n```\n```python\nsecond = 2\n```"
    )
    grown = (
        "before\n```python\nNEW_FIRST_BLOCK = 0\n```\n"
        "```python\nfirst = 1\n```\n```python\nsecond = 2\n```"
    )
    widget = MessageWidget(record(content=initial))
    try:
        stale_button = widget.code_copy_buttons[0]
        widget.set_message(record(content=grown))
        # deleteLater is deferred: the pre-rerender button is still clickable
        # when the rebuild has already replaced the block list underneath it.
        stale_button.click()
        qt_app.processEvents()
        assert QApplication.clipboard().text() == "first = 1\n"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_code_copy_button_is_clipboard_icon_with_accessibility():
    qt_app = app()
    widget = MessageWidget(record(content="```python\nprint(1)\n```"))
    try:
        button = widget.code_copy_buttons[0]
        assert button.text() == ""
        assert not button.icon().isNull()
        assert button.property("iconButton") is True
        assert button.toolTip() == "Copy code"
        assert button.accessibleName() == "Copy code"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_copy_code_out_of_range_index_is_a_safe_no_op():
    qt_app = app()
    widget = MessageWidget(record(content="```python\nprint(1)\n```"))
    try:
        widget.copy_code(9)
        widget.copy_code(-1)
        qt_app.processEvents()
        assert QApplication.clipboard().text() != "print(1)\n"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def make_fork_service(tmp_path):
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "fork.db"))
    )
    return service, service.create_conversation("Branch point").conversation.id


def add_turn(service, conversation_id, user_text, reply_text, *, request_id, turn_id, tool=False):
    service.add_user_message(conversation_id, user_text, request_id=request_id)
    service.bind_receipt(CommandReceipt(request_id=request_id, turn_id=turn_id))
    service.apply_event(
        events.AssistantStarted(turn_id=turn_id, conversation_id=conversation_id)
    )
    if tool:
        service.apply_event(
            events.ToolStarted(
                turn_id=turn_id, conversation_id=conversation_id,
                tool_run_id=f"{turn_id}-run", tool_name="calc",
            )
        )
        service.apply_event(
            events.ToolCompleted(
                turn_id=turn_id, conversation_id=conversation_id,
                tool_run_id=f"{turn_id}-run", tool_name="calc",
            )
        )
    service.apply_event(
        events.AssistantComplete(
            turn_id=turn_id, conversation_id=conversation_id, text=reply_text
        )
    )
    service.apply_event(
        events.AgentCompleted(turn_id=turn_id, conversation_id=conversation_id, success=True)
    )


def test_fork_conversation_copies_chat_prefix_and_leaves_original_untouched(tmp_path):
    service, conversation_id = make_fork_service(tmp_path)
    add_turn(service, conversation_id, "first question", "first answer",
             request_id="req-1", turn_id="turn-1", tool=True)
    add_turn(service, conversation_id, "second question", "second answer",
             request_id="req-2", turn_id="turn-2")
    original = service.get_state(conversation_id)
    original_ids = [message.id for message in original.messages]
    original_contents = [message.content for message in original.messages]
    second_user = original.messages[-2]
    assert second_user.role is MessageRole.USER

    forked = service.fork_conversation(conversation_id, second_user.id)

    assert forked.conversation.id != conversation_id
    assert forked.conversation.title == "Fork: Branch point"
    assert [message.role for message in forked.messages] == [
        MessageRole.USER,
        MessageRole.ASSISTANT,
        MessageRole.USER,
    ]
    assert [message.content for message in forked.messages] == [
        "first question",
        "first answer",
        "second question",
    ]
    forked_ids = {message.id for message in forked.messages}
    assert forked_ids.isdisjoint(original_ids)
    for message in forked.messages:
        assert message.status is MessageStatus.COMPLETE
        assert message.turn_id is None
        assert message.error == ""
        assert message.tool_run_id is None
        assert message.conversation_id == forked.conversation.id
    assert [message.id for message in original.messages] == original_ids
    assert [message.content for message in original.messages] == original_contents
    # Persisted, not just in-memory.
    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "fork.db"))
    ).get_state(forked.conversation.id)
    assert [message.content for message in reloaded.messages] == [
        "first question",
        "first answer",
        "second question",
    ]


def test_fork_of_mid_conversation_message_excludes_later_messages(tmp_path):
    service, conversation_id = make_fork_service(tmp_path)
    add_turn(service, conversation_id, "one", "answer one",
             request_id="req-1", turn_id="turn-1")
    add_turn(service, conversation_id, "two", "answer two",
             request_id="req-2", turn_id="turn-2")
    first_user = service.get_state(conversation_id).messages[0]

    forked = service.fork_conversation(conversation_id, first_user.id)

    # The prefix runs through the pivot message itself: the pivot user row
    # is included, but the assistant reply that followed it is a later
    # message and stays behind in the original conversation.
    assert [message.content for message in forked.messages] == ["one"]
    assert all(message.role in {MessageRole.USER, MessageRole.ASSISTANT}
               for message in forked.messages)


def test_fork_of_last_message_copies_whole_chat_history(tmp_path):
    service, conversation_id = make_fork_service(tmp_path)
    add_turn(service, conversation_id, "only", "the answer",
             request_id="req-1", turn_id="turn-1", tool=True)
    last = service.get_state(conversation_id).messages[-1]

    forked = service.fork_conversation(conversation_id, last.id)

    assert [message.content for message in forked.messages] == ["only", "the answer"]


def test_fork_rejects_missing_message_and_empty_conversation(tmp_path):
    service, conversation_id = make_fork_service(tmp_path)
    empty_id = service.create_conversation("Empty").conversation.id
    with pytest.raises(ValueError):
        service.fork_conversation(conversation_id, "no-such-message")
    with pytest.raises(ValueError):
        service.fork_conversation(empty_id, "no-such-message")


def test_fork_button_on_user_messages_only():
    qt_app = app()
    assistant = MessageWidget(record())
    user = MessageWidget(record(id="u1", role=MessageRole.USER, content="question"))
    tool = MessageWidget(record(role=MessageRole.TOOL, content="calc: running"))
    try:
        assert user.fork_button.isVisibleTo(user)
        assert user.fork_button.accessibleName() == "Fork conversation"
        assert user.fork_button.toolTip() == "Fork conversation"
        assert not user.reply_actions.isVisibleTo(user)
        assert user.reply_actions.parent() is user
        # User rows expose fork only: no copy/regenerate on user messages.
        assert user.copy_button.isHidden()
        assert user.regenerate_button.isHidden()
        for widget in (assistant, tool):
            assert widget.fork_button.isHidden()
            assert widget.fork_button.parent() is widget
    finally:
        for widget in (assistant, user, tool):
            widget.deleteLater()
        qt_app.processEvents()


def test_fork_button_sits_beside_the_user_bubble():
    qt_app = app()
    widget = MessageWidget(record(id="u-row", role=MessageRole.USER, content="question"))
    widget.resize(480, widget.sizeHint().height())
    widget.show()
    qt_app.processEvents()
    try:
        bubble = widget.bubble.geometry()
        fork = widget.fork_button.geometry()
        assert fork.left() >= bubble.right(), "fork trails the bubble edge"
        assert fork.top() < bubble.bottom() and bubble.top() < fork.bottom(), (
            "fork shares the bubble band instead of a row above the reply"
        )
        fork_center = fork.top() + fork.height() / 2
        bubble_center = bubble.top() + bubble.height() / 2
        assert abs(fork_center - bubble_center) <= 1
        assert not widget.reply_actions.isVisibleTo(widget)
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_fork_button_emits_message_id():
    qt_app = app()
    widget = MessageWidget(record(id="u-fork", role=MessageRole.USER, content="q"))
    seen = []
    widget.fork_requested.connect(seen.append)
    try:
        widget.fork_button.click()
        qt_app.processEvents()
        assert seen == ["u-fork"]
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_full_chat_fork_binds_the_new_conversation(tmp_path):
    qt_app, bridge, service, window = make_window(FullChatWindow, tmp_path)
    try:
        conversation_id = window.current_conversation_id
        add_turn(service, conversation_id, "first question", "first answer",
                 request_id="req-1", turn_id="turn-1")
        add_turn(service, conversation_id, "second question", "second answer",
                 request_id="req-2", turn_id="turn-2")
        window.load_conversation(conversation_id)
        window.refresh_history()
        qt_app.processEvents()

        second_user = next(
            widget
            for widget in window.message_widgets.values()
            if widget.message.role is MessageRole.USER
            and widget.message.content == "second question"
        )
        second_user.fork_button.click()
        qt_app.processEvents()

        forked_id = window.current_conversation_id
        assert forked_id != conversation_id
        forked_state = service.get_state(forked_id)
        assert [message.content for message in forked_state.messages] == [
            "first question",
            "first answer",
            "second question",
        ]
        assert window.title_label.text().startswith("Fork:")
        listed = {
            str(window.history_list.item(index).data(Qt.ItemDataRole.UserRole))
            for index in range(window.history_list.count())
        }
        assert {conversation_id, forked_id} <= listed
        # The original conversation keeps its full history.
        assert len(service.get_state(conversation_id).messages) == 4
    finally:
        dispose(window)


def test_quick_copilot_fork_binds_the_new_conversation(tmp_path):
    qt_app, bridge, service, window = make_window(QuickCopilotWindow, tmp_path)
    attach_controller(bridge, window, service)
    try:
        conversation_id = window.current_conversation_id
        add_turn(service, conversation_id, "quick one", "quick answer",
                 request_id="req-1", turn_id="turn-1")
        window.bind_conversation(conversation_id)
        qt_app.processEvents()

        user_widget = next(
            widget
            for widget in window.message_widgets.values()
            if widget.message.role is MessageRole.USER
        )
        user_widget.fork_button.click()
        qt_app.processEvents()

        forked_id = window.current_conversation_id
        assert forked_id != conversation_id
        forked_state = service.get_state(forked_id)
        # Fork pivots on the user row: the prefix holds the user message,
        # the reply that followed stays in the original conversation.
        assert [message.content for message in forked_state.messages] == ["quick one"]
    finally:
        dispose(window)


def test_fork_truncates_long_titles(tmp_path):
    service, conversation_id = make_fork_service(tmp_path)
    service.rename_conversation(
        conversation_id, "A very long conversation title that definitely exceeds sixty characters in total length"
    )
    add_turn(service, conversation_id, "one", "answer one",
             request_id="req-1", turn_id="turn-1")
    first_user = service.get_state(conversation_id).messages[0]

    forked = service.fork_conversation(conversation_id, first_user.id)

    assert forked.conversation.title.startswith("Fork: ")
    assert len(forked.conversation.title) <= 60


def test_fork_with_unknown_message_is_a_no_op_at_window_level(tmp_path):
    qt_app, bridge, service, window = make_window(FullChatWindow, tmp_path)
    try:
        conversation_id = window.current_conversation_id
        window.fork_from_message("bogus-message-id")
        qt_app.processEvents()
        assert window.current_conversation_id == conversation_id
        assert action_commands(bridge) == []
    finally:
        dispose(window)


def test_copy_code_in_range_index_still_copies():
    qt_app = app()
    widget = MessageWidget(record(content="```python\nprint(1)\n```"))
    try:
        widget.copy_code(0)
        qt_app.processEvents()
        assert QApplication.clipboard().text() == "print(1)\n"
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


def attach_controller(bridge, window, service) -> None:
    """Mirror the production DesktopController wiring for a quick window.

    QuickCopilotWindow never connects the bridge itself; the controller owns
    that wiring and drives sync_from_shared_state after each event.
    """

    def on_event(envelope) -> None:
        event = getattr(envelope, "event", None)
        if event is None:
            return
        service.apply_event(event)
        window.sync_from_shared_state(event)

    def on_completed(receipt) -> None:
        if isinstance(receipt, CommandReceipt):
            service.bind_receipt(receipt)
        window.handle_command_completed(receipt)

    def on_failed(request_id: str, message: str) -> None:
        service.mark_command_failed(request_id, message)
        window.handle_command_failed(request_id, message)

    bridge.runtime_event.connect(on_event)
    bridge.command_completed.connect(on_completed)
    bridge.command_failed.connect(on_failed)


def user_rows(service, conversation_id):
    state = service.get_state(conversation_id)
    return [message for message in state.messages if message.role is MessageRole.USER]


def test_full_chat_regenerate_resubmits_last_user_turn(tmp_path):
    qt_app, bridge, service, window = make_window(FullChatWindow, tmp_path)
    try:
        window.composer.setPlainText("first question")
        window.submit_current_text()
        receipt = CommandReceipt(
            request_id=action_commands(bridge)[0].request_id, turn_id="turn-1"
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
        emit(
            bridge,
            events.AgentCompleted(
                turn_id="turn-1", conversation_id=window.current_conversation_id, success=True
            ),
        )
        qt_app.processEvents()

        rows_before = len(user_rows(service, window.current_conversation_id))
        assistant = next(
            widget
            for widget_id, widget in window.message_widgets.items()
            if widget.message.role is MessageRole.ASSISTANT
        )
        commands_before = len(action_commands(bridge))
        assistant.regenerate_button.click()
        qt_app.processEvents()

        assert len(action_commands(bridge)) == commands_before + 1
        regenerate = action_commands(bridge)[-1]
        assert isinstance(regenerate, SubmitTurn)
        assert regenerate.text == "first question"
        assert regenerate.conversation_id == window.current_conversation_id
        assert regenerate.regenerate_of_turn == "turn-1"
        # Replay re-binds the existing row; it must not insert a duplicate.
        assert len(user_rows(service, window.current_conversation_id)) == rows_before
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
        assert len(action_commands(bridge)) == 1
    finally:
        dispose(window)


def test_quick_copilot_regenerate_resubmits_last_user_turn(tmp_path):
    qt_app, bridge, service, window = make_window(QuickCopilotWindow, tmp_path)
    attach_controller(bridge, window, service)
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
        emit(
            bridge,
            events.AgentCompleted(
                turn_id="turn-q", conversation_id=window.current_conversation_id, success=True
            ),
        )
        qt_app.processEvents()

        rows_before = len(user_rows(service, window.current_conversation_id))
        assistant = next(
            widget
            for widget_id, widget in window.message_widgets.items()
            if widget.message.role is MessageRole.ASSISTANT
        )
        commands_before = len(action_commands(bridge))
        assistant.regenerate_button.click()
        qt_app.processEvents()

        assert len(action_commands(bridge)) == commands_before + 1
        regenerate = action_commands(bridge)[-1]
        assert isinstance(regenerate, SubmitTurn)
        assert regenerate.text == "quick question"
        assert regenerate.regenerate_of_turn == "turn-q"
        assert len(user_rows(service, window.current_conversation_id)) == rows_before
    finally:
        dispose(window)


def test_repeated_regenerates_keep_one_user_row_and_stable_submits(tmp_path):
    qt_app, bridge, service, window = make_window(FullChatWindow, tmp_path)
    attach_controller(bridge, window, service)
    conversation_id = window.current_conversation_id
    try:
        def complete_turn(turn_id: str) -> None:
            bridge.command_completed.emit(
                CommandReceipt(request_id=bridge.commands[-1].request_id, turn_id=turn_id)
            )
            emit(
                bridge,
                events.AssistantStarted(turn_id=turn_id, conversation_id=conversation_id),
            )
            emit(
                bridge,
                events.AssistantComplete(
                    turn_id=turn_id, conversation_id=conversation_id, text=f"answer {turn_id}"
                ),
            )
            emit(
                bridge,
                events.AgentCompleted(
                    turn_id=turn_id, conversation_id=conversation_id, success=True
                ),
            )
            qt_app.processEvents()

        window.composer.setPlainText("only question")
        window.submit_current_text()
        qt_app.processEvents()
        complete_turn("turn-1")

        for turn_id in ("turn-2", "turn-3"):
            commands_before = len(bridge.commands)
            assistant = next(
                widget
                for widget in window.message_widgets.values()
                if widget.message.role is MessageRole.ASSISTANT
            )
            assistant.regenerate_button.click()
            qt_app.processEvents()
            assert len(bridge.commands) == commands_before + 1
            complete_turn(turn_id)

        rows = user_rows(service, conversation_id)
        assert len(rows) == 1
        regenerate_ids = [
            command.regenerate_of_turn
            for command in action_commands(bridge)[1:]
            if isinstance(command, SubmitTurn)
        ]
        assert regenerate_ids == ["turn-1", "turn-2"]
    finally:
        dispose(window)


def test_action_button_tracks_the_whole_tool_turn(tmp_path):
    qt_app, bridge, service, window = make_window(QuickCopilotWindow, tmp_path)
    attach_controller(bridge, window, service)
    conversation_id = window.current_conversation_id
    try:
        window.composer.setPlainText("use the tool")
        window.submit_current_text()
        bridge.command_completed.emit(
            CommandReceipt(request_id=bridge.commands[0].request_id, turn_id="turn-t")
        )
        emit(bridge, events.AssistantStarted(turn_id="turn-t", conversation_id=conversation_id))
        emit(
            bridge,
            events.AssistantDelta(turn_id="turn-t", conversation_id=conversation_id, text="Checking. "),
        )
        # Legacy wire order: a premature leg completion between tool legs.
        emit(
            bridge,
            events.AssistantComplete(turn_id="turn-t", conversation_id=conversation_id, text=""),
        )
        emit(
            bridge,
            events.ToolStarted(
                turn_id="turn-t", conversation_id=conversation_id,
                tool_run_id="run-t", tool_name="calc",
            ),
        )
        qt_app.processEvents()

        # The tool leg is not the end of the turn: the button must stay in
        # stop mode so cancellation and steering keep working.
        assert window.action_button.action_mode == "stop"

        emit(
            bridge,
            events.ToolCompleted(
                turn_id="turn-t", conversation_id=conversation_id,
                tool_run_id="run-t", tool_name="calc",
            ),
        )
        emit(
            bridge,
            events.AssistantDelta(
                turn_id="turn-t", conversation_id=conversation_id, text="The answer is 4."
            ),
        )
        emit(
            bridge,
            events.AssistantComplete(
                turn_id="turn-t",
                conversation_id=conversation_id,
                text="Checking. The answer is 4.",
            ),
        )
        emit(
            bridge,
            events.AgentCompleted(
                turn_id="turn-t", conversation_id=conversation_id, success=True
            ),
        )
        qt_app.processEvents()

        assert window.action_button.action_mode == "send"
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
        assert action_commands(bridge) == []
    finally:
        dispose(window)
