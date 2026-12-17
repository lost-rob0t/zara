"""Revoke affordance: right-click an always-allowed tool row to revoke it."""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import concurrent.futures

from PySide6.QtCore import QEvent, QObject, QPointF, Qt, Signal
from PySide6.QtGui import QMouseEvent
from PySide6.QtWidgets import QApplication

from zara.desktop.chat_widgets import PermissionMenuButton
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.database import DatabaseManager
from zara.desktop.permissions import RemoteApprovalControl
from zara.desktop.windows import FullChatWindow
from zara.runtime.commands import ApprovalPolicyReceipt, ClearToolAlways


class FakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self) -> None:
        super().__init__()
        self.submitted: list[object] = []

    def submit(self, command):
        self.submitted.append(command)
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future


class DyingBridge(FakeBridge):
    """A daemon client whose handshake is not ready yet."""

    def __init__(self) -> None:
        super().__init__()
        from zara.zmq_transport import ClientNotReady

        self._error = ClientNotReady("client handshake is not ready")

    def submit(self, command):
        self.submitted.append(command)
        raise self._error


def qt_app():
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_window(tmp_path, bridge=None, approvals=None):
    application = qt_app()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "revoke-chat.db"))
    )
    bridge = bridge if bridge is not None else FakeBridge()
    control = approvals if approvals is not None else RemoteApprovalControl(bridge)
    window = FullChatWindow(bridge, service, approvals=control)
    window.show()
    application.processEvents()
    # Conversation load submits one goal-banner read (#650); fixtures assert
    # the stimulus under test, so the construction baseline is cleared.
    bridge.submitted.clear()
    return application, service, bridge, window


def close_window(window) -> None:
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def prime_allowed_tools(window, conversation_id, tools=("bash",), policy="ask"):
    window.handle_command_completed(
        ApprovalPolicyReceipt(
            request_id="prime-1",
            conversation_id=conversation_id,
            policy=policy,
            allowed_tools=tools,
        )
    )
    qt_app().processEvents()


def submit_revoke(window, tool="bash"):
    window.permission_chip.tool_revoke_requested.emit(tool)
    qt_app().processEvents()


def submitted_clear_tool_always(bridge):
    commands = [c for c in bridge.submitted if isinstance(c, ClearToolAlways)]
    assert commands, "no ClearToolAlways reached the bridge"
    return commands[-1]


def menu_actions_texts(menu):
    return [action.text() for action in menu.actions() if action.text()]


# Chip menu affordance ----------------------------------------------------------


def test_allowed_tool_rows_offer_revoke_context_menu():
    application = qt_app()
    chip = PermissionMenuButton()
    chip.set_scopes(
        approval_policy="ask",
        file_mode="ask",
        allowed_count=2,
        allowed_tools=("bash", "web_search"),
    )
    menu = chip.build_menu()
    texts = menu_actions_texts(menu)
    assert any("bash" in text for text in texts)
    assert any("web_search" in text for text in texts)
    assert any("right-click" in text.lower() for text in texts)

    row_menu = chip.build_row_menu("bash")
    assert any("Revoke always-allow" in action.text() for action in row_menu.actions())
    revoked: list[str] = []
    chip.tool_revoke_requested.connect(revoked.append)
    next(
        action
        for action in row_menu.actions()
        if "Revoke always-allow" in action.text()
    ).trigger()
    application.processEvents()
    assert revoked == ["bash"]


def test_right_press_on_row_opens_the_revoke_menu():
    application = qt_app()
    chip = PermissionMenuButton()
    chip.set_scopes(
        approval_policy="ask",
        file_mode=None,
        allowed_count=1,
        allowed_tools=("bash",),
    )
    menu = chip.build_menu()
    menu.ensurePolished()
    menu.adjustSize()
    row = next(action for action in menu.actions() if action.data() == "bash")
    pos = menu.actionGeometry(row).center()
    event = QMouseEvent(
        QEvent.Type.MouseButtonPress,
        QPointF(pos),
        menu.mapToGlobal(pos),
        Qt.MouseButton.RightButton,
        Qt.MouseButton.RightButton,
        Qt.NoModifier,
    )
    menu.mousePressEvent(event)
    application.processEvents()
    row_menu = chip.row_menu()
    assert row_menu is not None
    assert any("Revoke always-allow" in action.text() for action in row_menu.actions())

    plain = next(action for action in menu.actions() if action.data() is None)
    plain_pos = menu.actionGeometry(plain).center()
    plain_event = QMouseEvent(
        QEvent.Type.MouseButtonPress,
        QPointF(plain_pos),
        menu.mapToGlobal(plain_pos),
        Qt.MouseButton.RightButton,
        Qt.MouseButton.RightButton,
        Qt.NoModifier,
    )
    menu.mousePressEvent(plain_event)
    application.processEvents()
    assert chip.row_menu() is row_menu


def test_chip_without_allowed_tools_has_no_revoke_rows():
    application = qt_app()
    chip = PermissionMenuButton()
    chip.set_scopes(approval_policy="ask", file_mode="ask", allowed_count=0)
    menu = chip.build_menu()
    assert not any(action.data() for action in menu.actions())
    assert "right-click" not in " ".join(menu_actions_texts(menu)).lower()


# Window wiring -----------------------------------------------------------------


def test_revoke_emits_submit_clear_tool_always_command(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    prime_allowed_tools(window, conversation_id)

    window.permission_chip.tool_revoke_requested.emit("bash")
    application.processEvents()

    command = next(
        (c for c in bridge.submitted if isinstance(c, ClearToolAlways)), None
    )
    assert command is not None
    assert command.tool_name == "bash"
    assert command.conversation_id == conversation_id
    close_window(window)


def test_revoke_without_control_is_a_no_op(tmp_path):
    application = qt_app()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "revoke-nocontrol.db"))
    )
    bridge = FakeBridge()
    window = FullChatWindow(bridge, service)
    window.show()
    application.processEvents()
    try:
        window.revoke_tool_always("bash")
        application.processEvents()
        assert not any(isinstance(c, ClearToolAlways) for c in bridge.submitted)
    finally:
        close_window(window)


# Receipt handling --------------------------------------------------------------


def test_revoked_receipt_removes_the_row_and_refreshes_the_chip(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    prime_allowed_tools(window, conversation_id)

    submit_revoke(window, "bash")
    command = submitted_clear_tool_always(bridge)
    window.handle_command_completed(
        ApprovalPolicyReceipt(
            request_id=command.request_id,
            conversation_id=conversation_id,
            policy="ask",
            allowed_tools=(),
            revoked=True,
        )
    )
    application.processEvents()

    assert not window.command_error_label.isVisible()
    assert "1 tool(s)" not in window.permission_chip.accessibleName()
    menu = window.permission_chip.build_menu()
    assert not any(action.data() == "bash" for action in menu.actions())
    close_window(window)


def test_noop_revocation_receipt_reports_no_matching_grant(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    prime_allowed_tools(window, conversation_id)

    submit_revoke(window, "bash")
    command = submitted_clear_tool_always(bridge)
    window.handle_command_completed(
        ApprovalPolicyReceipt(
            request_id=command.request_id,
            conversation_id=conversation_id,
            policy="ask",
            allowed_tools=("bash",),
            revoked=False,
        )
    )
    application.processEvents()

    assert window.command_error_label.isVisible()
    assert "no matching allow-always grant" in window.command_error_label.text()
    menu = window.permission_chip.build_menu()
    assert any(action.data() == "bash" for action in menu.actions())
    close_window(window)


# Failure paths -----------------------------------------------------------------


def test_remote_failure_shows_structured_feedback_and_window_survives(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    prime_allowed_tools(window, conversation_id)

    submit_revoke(window, "bash")
    command = submitted_clear_tool_always(bridge)
    window.handle_command_failed(
        command.request_id,
        "protocol error: runtime_error — runtime command failed",
    )
    application.processEvents()

    assert window.command_error_label.isVisible()
    assert "runtime command failed" in window.command_error_label.text()
    assert window.permission_chip.isVisible()
    window.handle_command_completed(
        ApprovalPolicyReceipt(
            request_id="after-failure",
            conversation_id=conversation_id,
            policy="ask",
            allowed_tools=(),
        )
    )
    application.processEvents()
    assert "1 tool(s)" not in window.permission_chip.accessibleName()
    close_window(window)


def test_capability_denial_shows_structured_failure(tmp_path):
    application, service, bridge, window = make_window(tmp_path)
    conversation_id = window.current_conversation_id
    prime_allowed_tools(window, conversation_id)

    submit_revoke(window, "bash")
    command = submitted_clear_tool_always(bridge)
    window.handle_command_failed(
        command.request_id,
        "protocol error: authorization_denied — missing capability tool.approve",
    )
    application.processEvents()

    assert window.command_error_label.isVisible()
    assert "authorization_denied" in window.command_error_label.text()
    assert window.permission_chip.isVisible()
    close_window(window)


def test_submit_failure_degrades_without_crashing(tmp_path):
    bridge = DyingBridge()
    approvals = RemoteApprovalControl(bridge)
    application, service, _bridge, window = make_window(
        tmp_path, bridge=bridge, approvals=approvals
    )
    try:
        prime_allowed_tools(window, window.current_conversation_id)
        prime = next(
            (c for c in bridge.submitted if isinstance(c, ClearToolAlways)), None
        )
        assert prime is None
        window.revoke_tool_always("bash")
        application.processEvents()
        assert window.command_error_label.isVisible()
        assert "handshake" in window.command_error_label.text()
        assert window.isVisible()
    finally:
        close_window(window)
