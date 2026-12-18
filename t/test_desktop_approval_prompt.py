"""Desktop approval surface: pending approvals become actionable decisions."""

from __future__ import annotations

import concurrent.futures
import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication, QLayout, QWidget

from zara.desktop.chat_widgets import ApprovalBar
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.conversation.models import ApprovalRequest
from zara.desktop.windows import CopilotWindow, FullChatWindow, QuickCopilotWindow
from zara.database import DatabaseManager
from zara.runtime import events
from zara.runtime.commands import AllowToolAlways, ApproveTool, CommandReceipt, RejectTool


class FakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self) -> None:
        super().__init__()
        self.submitted: list[object] = []
        self._future: concurrent.futures.Future = concurrent.futures.Future()

    def submit(self, command):
        self.submitted.append(command)
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future

    def fail_next(self, request_id: str, message: str) -> None:
        self.command_failed.emit(request_id, message)


class RecordingBridge(FakeBridge):
    """Bridge whose submit returns futures carrying the command's request id."""

    def submit(self, command):
        self.submitted.append(command)
        future: concurrent.futures.Future = concurrent.futures.Future()
        from zara.runtime.commands import CommandReceipt

        future.set_result(
            CommandReceipt(request_id=command.request_id, detail="queued")
        )
        return future


def qt_app():
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_service(tmp_path) -> ConversationService:
    return ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "approval-chat.db"))
    )


def waiting_event(
    turn_id="turn-1",
    tool_run_id="call-1",
    tool_name="bash",
    conversation_id=None,
):
    fields: dict = {
        "turn_id": turn_id,
        "tool_run_id": tool_run_id,
        "tool_name": tool_name,
        "prompt": "Approve bash?",
    }
    if conversation_id is not None:
        fields["conversation_id"] = conversation_id
    return events.ToolWaitingForUser(**fields)


def make_window(tmp_path):
    application = qt_app()
    service = make_service(tmp_path)
    bridge = RecordingBridge()
    window = FullChatWindow(bridge, service)
    window.show()
    application.processEvents()
    return application, service, bridge, window


def close_window(window) -> None:
    window.close()
    window.deleteLater()
    qt_app().processEvents()


# ConversationService tracking -------------------------------------------------


def test_waiting_event_records_a_pending_approval(tmp_path):
    service = make_service(tmp_path)
    state = service.create_conversation()
    service.add_user_message(state.conversation.id, "run it", request_id="req-1")

    update = service.apply_event(waiting_event())

    assert update is not None and update.approvals_changed
    requests = service.pending_approvals(state.conversation.id)
    assert requests == (
        ApprovalRequest(
            tool_run_id="call-1", tool_name="bash", prompt="Approve bash?", turn_id="turn-1"
        ),
    )


def test_tool_started_clears_the_pending_approval(tmp_path):
    service = make_service(tmp_path)
    state = service.create_conversation()
    service.apply_event(waiting_event())

    update = service.apply_event(
        events.ToolStarted(turn_id="turn-1", tool_run_id="call-1", tool_name="bash")
    )

    assert update is not None and update.approvals_changed
    assert service.pending_approvals(state.conversation.id) == ()


def test_tool_cancelled_and_failed_clear_the_pending_approval(tmp_path):
    service = make_service(tmp_path)
    state = service.create_conversation()
    service.apply_event(waiting_event())
    service.apply_event(
        events.ToolCancelled(
            turn_id="turn-1", tool_run_id="call-1", reason="approval timeout"
        )
    )
    assert service.pending_approvals(state.conversation.id) == ()

    service.apply_event(waiting_event(tool_run_id="call-2"))
    service.apply_event(
        events.ToolFailed(turn_id="turn-1", tool_run_id="call-2", reason="boom")
    )
    assert service.pending_approvals(state.conversation.id) == ()


def test_turn_terminal_events_clear_that_turns_approvals(tmp_path):
    service = make_service(tmp_path)
    state = service.create_conversation()
    service.apply_event(waiting_event())

    update = service.apply_event(events.TurnCancelled(turn_id="turn-1"))

    assert update is not None and update.approvals_changed
    assert service.pending_approvals(state.conversation.id) == ()

    service.apply_event(waiting_event(turn_id="turn-2"))
    service.apply_event(
        events.AgentFailed(turn_id="turn-2", reason="assistant failed")
    )
    assert service.pending_approvals(state.conversation.id) == ()


def test_pending_approvals_are_process_local_and_not_persisted(tmp_path):
    service = make_service(tmp_path)
    state = service.create_conversation()
    service.apply_event(waiting_event())
    assert len(service.pending_approvals(state.conversation.id)) == 1

    revived = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "approval-chat.db"))
    )
    assert revived.pending_approvals(state.conversation.id) == ()


# ApprovalBar widget -----------------------------------------------------------


def test_approval_bar_renders_rows_and_emits_decisions():
    application = qt_app()
    bar = ApprovalBar()
    bar.set_requests(
        (ApprovalRequest("call-1", "bash", "Approve bash?"),)
    )
    application.processEvents()

    assert not bar.isHidden()
    assert bar.allow_button("call-1") is not None
    assert bar.always_button("call-1").accessibleName() == "Always allow bash"

    decisions: list[tuple[str, str]] = []
    bar.approval_decided.connect(lambda run_id, decision: decisions.append((run_id, decision)))
    bar.allow_button("call-1").click()
    bar.always_button("call-1").click()
    # The first decision disables the row; a second click emits nothing.
    assert decisions == [("call-1", "once")]
    bar.set_requests((ApprovalRequest("call-1", "bash", "Approve bash?"),), force=True)
    assert bar.allow_button("call-1").isEnabled()
    bar.always_button("call-1").click()
    assert decisions == [("call-1", "once"), ("call-1", "always")]


def test_approval_bar_renders_deny_and_emits_reject_decision():
    application = qt_app()
    bar = ApprovalBar()
    bar.set_requests((ApprovalRequest("call-1", "bash", "Approve bash?"),))
    application.processEvents()

    deny = bar.deny_button("call-1")
    assert deny.objectName() == "zaraApprovalDeny"
    assert deny.accessibleName() == "Deny bash"

    decisions: list[tuple[str, str]] = []
    bar.approval_decided.connect(lambda run_id, decision: decisions.append((run_id, decision)))
    deny.click()
    # The first decision disables the row; a second click emits nothing.
    assert decisions == [("call-1", "reject")]
    assert not deny.isEnabled()


def test_approval_bar_hides_without_requests():
    application = qt_app()
    bar = ApprovalBar()
    assert bar.isHidden()
    bar.set_requests((ApprovalRequest("call-1", "bash", "Approve bash?"),))
    assert not bar.isHidden()
    bar.set_requests(())
    assert bar.isHidden()


def test_approval_bar_expand_toggle_reveals_fetched_inputs():
    application = qt_app()
    bar = ApprovalBar()
    bar.set_requests((ApprovalRequest("call-1", "bash", "Approve bash?"),))
    assert not bar.inputs_visible("call-1")

    bar.set_inputs("call-1", '{"command": "rm -rf /tmp/x"}')
    assert not bar.inputs_visible("call-1")

    bar.expand_button("call-1").click()
    assert bar.inputs_visible("call-1")
    assert "rm -rf /tmp/x" in bar.inputs_text("call-1")
    bar.expand_button("call-1").click()
    assert not bar.inputs_visible("call-1")


# FullChatWindow wiring --------------------------------------------------------


def test_window_prompts_and_submits_allow_once(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(
            events.TurnStarted(turn_id="turn-1", conversation_id=conversation_id)
        )
    )
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    application.processEvents()

    assert not window.approval_bar.isHidden()
    window.approval_bar.allow_button("call-1").click()
    application.processEvents()

    submitted = [type(command) for command in bridge.submitted]
    assert ApproveTool in submitted
    command = next(c for c in bridge.submitted if isinstance(c, ApproveTool))
    assert command.tool_run_id == "call-1"
    close_window(window)


def test_window_always_allow_submits_allow_tool_always(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.always_button("call-1").click()
    application.processEvents()
    from zara.runtime.commands import AllowToolAlways

    command = next(c for c in bridge.submitted if isinstance(c, AllowToolAlways))
    assert command.tool_run_id == "call-1"
    assert command.tool_name == "bash"
    assert command.conversation_id == conversation_id
    close_window(window)


def test_window_resolves_bar_on_runtime_terminal(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.allow_button("call-1").click()
    assert not window.approval_bar.allow_button("call-1").isEnabled()

    window.apply_conversation_update(
        service.apply_event(
            events.ToolStarted(
                turn_id="turn-1", tool_run_id="call-1", tool_name="bash",
                conversation_id=conversation_id,
            )
        )
    )
    application.processEvents()
    assert window.approval_bar.isHidden()
    close_window(window)


def test_window_switch_renders_that_conversations_approvals(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    first = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=first))
    )
    second = service.create_conversation()
    window.load_conversation(second.conversation.id)
    application.processEvents()
    assert window.approval_bar.isHidden()

    window.load_conversation(first)
    application.processEvents()
    assert not window.approval_bar.isHidden()
    close_window(window)


def test_window_cleans_decision_map_on_decision_receipt(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.always_button("call-1").click()
    application.processEvents()
    command = next(c for c in bridge.submitted if isinstance(c, AllowToolAlways))
    assert window._approval_requests[command.request_id] == "call-1"

    window.handle_command_completed(
        CommandReceipt(request_id=command.request_id, detail="tool allowed always")
    )
    application.processEvents()
    assert window._approval_requests == {}
    close_window(window)


def test_window_surfaces_failed_decision_and_reenables(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.allow_button("call-1").click()
    application.processEvents()
    command = next(c for c in bridge.submitted if isinstance(c, ApproveTool))

    bridge.command_failed.emit(command.request_id, "approval no longer pending")
    application.processEvents()

    assert window.command_error_label.isVisible()
    assert "approval no longer pending" in window.command_error_label.text()
    assert window.approval_bar.allow_button("call-1").isEnabled()
    close_window(window)


def test_window_submits_reject_tool_on_deny(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.deny_button("call-1").click()
    application.processEvents()

    command = next(c for c in bridge.submitted if isinstance(c, RejectTool))
    assert command.tool_run_id == "call-1"
    assert command.reason == ""
    assert window._approval_requests[command.request_id] == "call-1"
    close_window(window)


def test_window_surfaces_failed_deny_and_reenables(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.deny_button("call-1").click()
    application.processEvents()
    command = next(c for c in bridge.submitted if isinstance(c, RejectTool))

    bridge.command_failed.emit(command.request_id, "approval no longer pending")
    application.processEvents()

    assert window.command_error_label.isVisible()
    assert "approval no longer pending" in window.command_error_label.text()
    assert window.approval_bar.deny_button("call-1").isEnabled()
    close_window(window)


def test_window_decisions_record_recent_history(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.allow_button("call-1").click()
    application.processEvents()
    window.apply_conversation_update(
        service.apply_event(waiting_event(tool_run_id="call-2", conversation_id=conversation_id))
    )
    window.approval_bar.always_button("call-2").click()
    application.processEvents()
    window.apply_conversation_update(
        service.apply_event(waiting_event(tool_run_id="call-3", conversation_id=conversation_id))
    )
    window.approval_bar.deny_button("call-3").click()
    application.processEvents()

    history = window.approval_history_bar
    assert not history.isHidden()
    assert [(entry.tool_name, entry.decision, entry.tool_run_id) for entry in history.entries()] == [
        ("bash", "allow", "call-1"),
        ("bash", "always", "call-2"),
        ("bash", "deny", "call-3"),
    ]
    close_window(window)


def test_window_approval_bar_resolves_on_reject_while_history_remains(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    window.apply_conversation_update(
        service.apply_event(waiting_event(conversation_id=conversation_id))
    )
    window.approval_bar.deny_button("call-1").click()
    application.processEvents()
    assert not window.approval_bar.isHidden()

    window.apply_conversation_update(
        service.apply_event(
            events.ToolCancelled(
                turn_id="turn-1",
                tool_run_id="call-1",
                conversation_id=conversation_id,
                reason="tool rejected",
            )
        )
    )
    application.processEvents()

    # The decision resolved the approval card; the recent-decisions strip
    # keeps its record independently of the pending-approval state.
    assert window.approval_bar.isHidden()
    assert not window.approval_history_bar.isHidden()
    assert window.approval_history_bar.entries()[0].decision == "deny"
    close_window(window)


def test_copilot_deny_submits_reject_and_records_history(tmp_path):
    application = qt_app()
    service = make_service(tmp_path)
    bridge = FakeBridge()
    window = QuickCopilotWindow(bridge, service)
    window.show()
    application.processEvents()
    conversation_id = window.current_conversation_id
    try:
        service.apply_event(waiting_event(conversation_id=conversation_id))
        window.sync_from_shared_state()
        application.processEvents()
        window.approval_bar.deny_button("call-1").click()
        application.processEvents()

        command = next(c for c in bridge.submitted if isinstance(c, RejectTool))
        assert command.tool_run_id == "call-1"
        assert window.approval_history_bar.entries()[0].decision == "deny"
    finally:
        close_window(window)


# Composer-row placement -------------------------------------------------------


def _row_layout_containing(window, *widgets):
    """Search every layout in the widget tree for the one holding all widgets."""

    for layout in window.findChildren(QLayout):
        if all(layout.indexOf(widget) != -1 for widget in widgets):
            return layout
    return None


def test_approval_bar_sits_right_of_attach_button_full_chat(tmp_path):
    application, _service, _bridge, window = make_window(tmp_path)
    try:
        row = _row_layout_containing(
            window, window.attach_bar.attach_button, window.approval_bar
        )
        assert row is not None
        attach_index = row.indexOf(window.attach_bar.attach_button)
        chip_index = row.indexOf(window.permission_chip)
        gadget_index = row.indexOf(window.provider_gadget)
        skills_index = row.indexOf(window.skills_button)
        approval_index = row.indexOf(window.approval_bar)
        # One merged permission control right of the attach button, the
        # provider gadget beside it (issue #619), the per-chat skills picker
        # beside that (settings_providers_pages), then the card.
        assert chip_index == attach_index + 1
        assert gadget_index == chip_index + 1
        assert skills_index == gadget_index + 1
        assert approval_index == skills_index + 1
        # The bar is no longer a full-width strip in the outer layout.
        assert window.layout().indexOf(window.approval_bar) == -1
    finally:
        close_window(window)


def test_approval_bar_sits_right_of_attach_button_copilot(tmp_path):
    application = qt_app()
    service = make_service(tmp_path)
    window = CopilotWindow(FakeBridge(), service)
    window.show()
    application.processEvents()
    try:
        row = _row_layout_containing(
            window, window.attach_bar.attach_button, window.approval_bar
        )
        assert row is not None
        attach_index = row.indexOf(window.attach_bar.attach_button)
        chip_index = row.indexOf(window.permission_chip)
        gadget_index = row.indexOf(window.provider_gadget)
        approval_index = row.indexOf(window.approval_bar)
        assert chip_index == attach_index + 1
        assert gadget_index == chip_index + 1
        assert approval_index == gadget_index + 1
        assert window.layout().indexOf(window.approval_bar) == -1
    finally:
        close_window(window)


# Redesigned row anatomy --------------------------------------------------------


def test_approval_row_separates_tool_name_from_prompt():
    application = qt_app()
    bar = ApprovalBar()
    bar.set_requests((ApprovalRequest("call-1", "bash", "Approve bash?"),))
    application.processEvents()

    tool = bar.tool_label("call-1")
    assert tool.objectName() == "zaraApprovalTool"
    assert tool.text() == "bash"

    prompt = bar.prompt_label("call-1")
    assert prompt.objectName() == "zaraApprovalPrompt"
    assert prompt.text() == "Approve bash?"

    glyph = bar.glyph_label("call-1")
    assert glyph.pixmap() is not None and not glyph.pixmap().isNull()
