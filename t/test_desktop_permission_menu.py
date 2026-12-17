"""Prompt-area permission menu: lock+person chip scoped to the current chat."""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication

from zara.agent.approval_policy import ChatApprovalPolicy
from zara.agent.tools.file_access import FileAccessPolicy
from zara.desktop.chat_widgets import PermissionMenuButton
from zara.desktop.file_access import InProcessFileAccessControl
from zara.desktop.permissions import (
    APPROVAL_POLICY_DESCRIPTIONS,
    APPROVAL_POLICY_ITEMS,
    ApprovalControl,
    InProcessApprovalControl,
    approval_control_for_host,
)
from zara.desktop.windows import CopilotWindow
from zara.desktop.windows.chat import FullChatWindow
from zara.runtime.commands import ApprovalPolicyReceipt, FileAccessReceipt


class FakeBridge:
    def submit(self, command):
        raise AssertionError("permission scopes must not submit runtime commands")

    runtime_event = None
    command_completed = None
    command_failed = None


def qt_app():
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


class _FakeHost:
    def __init__(self, backend) -> None:
        self.backend = backend


class _FakeBackend:
    def __init__(self, approval=None, file_access=None) -> None:
        self.approval_policy = approval
        self.file_access_policy = file_access


def test_policy_menu_items_and_descriptions_exist():
    assert APPROVAL_POLICY_ITEMS == (("ask", "Ask"), ("allow_all", "Allow all"))
    assert set(APPROVAL_POLICY_DESCRIPTIONS) == {"ask", "allow_all"}
    for policy, _label in APPROVAL_POLICY_ITEMS:
        assert APPROVAL_POLICY_DESCRIPTIONS[policy]


def test_in_process_control_reads_and_sets_policy():
    policy = ChatApprovalPolicy(default_enabled=True)
    control = InProcessApprovalControl(policy)
    assert control.available()
    assert control.policy_for("chat-1") == "ask"
    assert control.set_policy("chat-1", "allow_all") == ""
    assert control.policy_for("chat-1") == "allow_all"
    assert control.policy_for("chat-2") == "ask"
    assert "must be" in control.set_policy("chat-1", "chaos").lower()
    assert control.policy_for("chat-1") == "allow_all"


def test_approval_control_for_host_resolves_from_backend():
    policy = ChatApprovalPolicy()
    host = _FakeHost(_FakeBackend(approval=policy))
    control = approval_control_for_host(host)
    assert isinstance(control, InProcessApprovalControl)

    assert approval_control_for_host(_FakeHost(_FakeBackend())) is None
    assert approval_control_for_host(object()) is None


def test_chip_icon_and_menu_list_both_scopes():
    application = qt_app()
    chip = PermissionMenuButton()
    assert chip.icon().isNull() is False
    chip.set_scopes(approval_policy="ask", file_mode="sandbox", allowed_count=0)
    menu = chip.build_menu()
    texts = [action.text() for action in menu.actions() if action.text()]
    assert any("Ask" in text for text in texts)
    assert any("Allow all" in text for text in texts)
    assert any("Sandbox" in text for text in texts)
    assert any("Read-only" in text for text in texts)
    ask_action = next(a for a in menu.actions() if a.text().startswith("Ask"))
    allow_action = next(a for a in menu.actions() if a.text().startswith("Allow all"))
    sandbox_action = next(a for a in menu.actions() if a.text().startswith("Sandbox"))
    assert ask_action.isChecked()
    assert not allow_action.isChecked()
    assert sandbox_action.isChecked()
    assert chip.accessibleName().startswith("Permissions")


def test_chip_emits_scope_selections():
    application = qt_app()
    chip = PermissionMenuButton()
    policies: list[str] = []
    modes: list[str] = []
    chip.approval_policy_selected.connect(policies.append)
    chip.file_mode_selected.connect(modes.append)
    chip.set_scopes(approval_policy="ask", file_mode="sandbox", allowed_count=0)
    menu = chip.build_menu()
    next(a for a in menu.actions() if a.text().startswith("Allow all")).trigger()
    next(a for a in menu.actions() if a.text().startswith("Full access")).trigger()
    assert policies == ["allow_all"]
    assert modes == ["full"]


def test_chip_shows_allow_always_count_in_accessible_name():
    application = qt_app()
    chip = PermissionMenuButton()
    chip.set_scopes(approval_policy="ask", file_mode="ask", allowed_count=2)
    assert "2" in chip.accessibleName()
    chip.set_scopes(approval_policy="allow_all", file_mode="full", allowed_count=0)
    assert "Allow all" in chip.accessibleName()


def make_window(tmp_path, approval=None, file_access=None):
    application = qt_app()
    from zara.desktop.conversation import ConversationService, ConversationStore
    from zara.database import DatabaseManager

    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "perm-chat.db"))
    )
    window = CopilotWindow(
        FakeBridge(), service, file_access=file_access, approvals=approval
    )
    window.show()
    application.processEvents()
    return application, service, window


def close_window(window) -> None:
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def test_copilot_window_shows_scoped_chip_when_authority_exists(tmp_path):
    policy = ChatApprovalPolicy(default_enabled=True)
    file_policy = FileAccessPolicy(default_mode="sandbox")
    application, service, window = make_window(
        tmp_path,
        approval=InProcessApprovalControl(policy),
        file_access=InProcessFileAccessControl(file_policy),
    )
    assert not window.permission_chip.isHidden()
    assert "Ask" in window.permission_chip.accessibleName()
    close_window(window)


def test_copilot_window_hides_chip_without_authority(tmp_path):
    application, service, window = make_window(tmp_path)
    assert window.permission_chip.isHidden()
    close_window(window)


def test_copilot_window_menu_selection_applies_per_chat(tmp_path):
    policy = ChatApprovalPolicy(default_enabled=True)
    file_policy = FileAccessPolicy(default_mode="sandbox")
    control = InProcessApprovalControl(policy)
    application, service, window = make_window(
        tmp_path,
        approval=control,
        file_access=InProcessFileAccessControl(file_policy),
    )
    conversation_id = window.current_conversation_id
    window.permission_chip.approval_policy_selected.emit("allow_all")
    application.processEvents()
    assert control.policy_for(conversation_id) == "allow_all"

    window.permission_chip.file_mode_selected.emit("readonly")
    application.processEvents()
    assert file_policy.effective_mode(conversation_id).value == "readonly"
    close_window(window)


def test_chip_follows_conversation_switch(tmp_path):
    policy = ChatApprovalPolicy(default_enabled=True)
    control = InProcessApprovalControl(policy)
    application, service, window = make_window(tmp_path, approval=control)
    first = window.current_conversation_id
    control.set_policy(first, "allow_all")
    second = service.create_conversation()
    window.bind_conversation(second.conversation.id)
    application.processEvents()
    assert "Ask" in window.permission_chip.accessibleName()
    window.bind_conversation(first)
    application.processEvents()
    assert "Allow all" in window.permission_chip.accessibleName()
    close_window(window)


def scopeless_window_permits(command) -> bool:
    """The scope-less-window gate: a window with no approval scope may only
    submit the goal-banner read, anchored to the exact production template
    shape — a quoted conversation id followed by the `, T)` projection
    variable and nothing else. A goal that starts with the predicate but
    carries a trailing conjunction (e.g. a smuggled mutating call) or uses
    a different projection is rejected."""

    import re

    from zara.runtime.commands import RunPrologQuery

    return isinstance(command, RunPrologQuery) and bool(
        re.match(r'^goal_store:active_goal\("[^"]*", T\)$', command.goal)
    )


def test_scopeless_bridge_gate_rejects_trailing_conjunction():
    from zara.runtime.commands import RunPrologQuery

    assert not scopeless_window_permits(
        RunPrologQuery(
            goal='goal_store:active_goal("c", T), '
            'goal_store:set_conversation_goal("c", "x")',
            max_solutions=1,
        )
    )
    assert not scopeless_window_permits(
        RunPrologQuery(goal='goal_store:active_goal("c", X)', max_solutions=1)
    )


def test_scopeless_bridge_gate_is_prefix_strict():
    from zara.runtime.commands import RunPrologQuery, SubmitTurn

    assert scopeless_window_permits(
        RunPrologQuery(goal='goal_store:active_goal("conv", T)', max_solutions=1)
    )
    assert not scopeless_window_permits(
        RunPrologQuery(goal="evil(X), goal_store:active_goal(y)", max_solutions=1)
    )
    assert not scopeless_window_permits(
        RunPrologQuery(
            goal="format('goal_store:active_goal(~w)', [X])", max_solutions=1
        )
    )
    assert not scopeless_window_permits(SubmitTurn(text="hello"))


def test_full_chat_window_chip_hides_without_ports(tmp_path):
    application = qt_app()
    from zara.desktop.conversation import ConversationService, ConversationStore
    from zara.database import DatabaseManager
    from PySide6.QtCore import QObject, Signal

    class _Bridge(QObject):
        runtime_event = Signal(object)
        command_completed = Signal(object)
        command_failed = Signal(str, str)

        def submit(self, command):
            # Ambient per-chat pin/skill-catalog refreshes ride conversation
            # activation (settings_providers_pages), and a scope-less window
            # may only read the goal banner (#650); anything else means the
            # window took an action without its permission ports.
            from zara.runtime.commands import RequestConversationPin, RequestSkillCatalog

            if scopeless_window_permits(command):
                return None
            assert isinstance(command, (RequestConversationPin, RequestSkillCatalog)), (
                f"unexpected command from a scope-less window: {command!r}"
            )
            return None

    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "full-perm.db"))
    )
    window = FullChatWindow(_Bridge(), service)
    window.show()
    application.processEvents()
    assert window.permission_chip.isHidden()
    window.close()
    window.deleteLater()
    application.processEvents()


def test_file_access_control_is_a_protocol_shape():
    assert hasattr(ApprovalControl, "policy_for")
    assert hasattr(ApprovalControl, "set_policy")


class RecordingClient:
    def __init__(self) -> None:
        self.submitted: list[object] = []

    def submit(self, command):
        self.submitted.append(command)
        from concurrent.futures import Future

        future = Future()
        future.set_result(None)
        return future


def test_remote_control_pending_map_is_cleared_by_receipts():
    from zara.runtime.commands import SetChatApprovalPolicy
    from zara.desktop.permissions import RemoteApprovalControl

    client = RecordingClient()
    control = RemoteApprovalControl(client)
    assert control.set_policy("conv-1", "allow_all") == ""
    command = next(c for c in client.submitted if isinstance(c, SetChatApprovalPolicy))
    control.ingest_receipt(
        ApprovalPolicyReceipt(
            request_id=command.request_id,
            conversation_id="conv-1",
            policy="allow_all",
            allowed_tools=(),
        )
    )
    assert control._pending == {}


def test_remote_file_access_pending_map_is_cleared_by_receipts():
    from zara.runtime.commands import SetFileAccess, FileAccessReceipt
    from zara.desktop.permissions import RemoteFileAccessControl

    client = RecordingClient()
    control = RemoteFileAccessControl(client)
    assert control.set_mode("conv-1", "full") == ""
    command = next(c for c in client.submitted if isinstance(c, SetFileAccess))
    control.ingest_receipt(
        FileAccessReceipt(
            request_id=command.request_id,
            conversation_id="conv-1",
            mode="full",
            revision=1,
        )
    )
    assert control._pending == {}


def test_lost_prime_receipt_keeps_conversation_retryable():
    from zara.desktop.permissions import RemoteApprovalControl, RemoteFileAccessControl

    client = RecordingClient()
    approvals = RemoteApprovalControl(client)
    approvals.prime("conv-1")
    assert approvals.needs_prime("conv-1")
    approvals.ingest_receipt(
        ApprovalPolicyReceipt(
            request_id="r1",
            conversation_id="conv-1",
            policy="ask",
            allowed_tools=(),
        )
    )
    assert not approvals.needs_prime("conv-1")

    files = RemoteFileAccessControl(client)
    files.prime("conv-1")
    assert files.needs_prime("conv-1")
    files.ingest_receipt(
        FileAccessReceipt(
            request_id="r2", conversation_id="conv-1", mode="sandbox", revision=0
        )
    )
    assert not files.needs_prime("conv-1")


def test_remote_control_seeds_primes_and_ingests():
    from zara.runtime.commands import FetchChatApprovalPolicy
    from zara.desktop.permissions import RemoteApprovalControl

    client = RecordingClient()
    control = RemoteApprovalControl(client)
    assert control.available()
    assert control.policy_for("conv-1") == "ask"

    control.prime("conv-1")
    assert any(isinstance(c, FetchChatApprovalPolicy) for c in client.submitted)
    assert control.known("conv-1") is False

    control.ingest_receipt(
        ApprovalPolicyReceipt(
            request_id="r1",
            conversation_id="conv-1",
            policy="allow_all",
            allowed_tools=("bash",),
        )
    )
    assert control.known("conv-1")
    assert control.policy_for("conv-1") == "allow_all"
    assert control.allowed_tools("conv-1") == ("bash",)


def test_remote_control_optimistic_set_reverts_on_failure():
    from zara.runtime.commands import SetChatApprovalPolicy
    from zara.desktop.permissions import RemoteApprovalControl

    client = RecordingClient()
    control = RemoteApprovalControl(client)
    assert control.set_policy("conv-1", "allow_all") == ""
    assert control.policy_for("conv-1") == "allow_all"
    command = next(c for c in client.submitted if isinstance(c, SetChatApprovalPolicy))
    assert command.policy == "allow_all"

    assert control.handle_failure(command.request_id)
    assert control.policy_for("conv-1") == "ask"
    assert not control.handle_failure("unknown-request")

    assert "unknown policy" in control.set_policy("conv-1", "chaos")
    assert control.policy_for("conv-1") == "ask"


def test_window_ingests_remote_policy_receipt(tmp_path):
    application = qt_app()
    from concurrent.futures import Future

    from zara.desktop.conversation import ConversationService, ConversationStore
    from zara.database import DatabaseManager
    from zara.desktop.permissions import RemoteApprovalControl
    from zara.desktop.windows import CopilotWindow

    class _Bridge(QObject):
        runtime_event = Signal(object)
        command_completed = Signal(object)
        command_failed = Signal(str, str)

        def __init__(self) -> None:
            super().__init__()
            self.submitted: list[object] = []

        def submit(self, command):
            self.submitted.append(command)
            future = Future()
            future.set_result(None)
            return future

    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "remote-perm.db"))
    )
    bridge = _Bridge()
    control = RemoteApprovalControl(bridge)
    window = CopilotWindow(bridge, service, approvals=control)
    window.show()
    application.processEvents()

    assert not window.permission_chip.isHidden()
    assert "Ask" in window.permission_chip.accessibleName()

    window.handle_command_completed(
        ApprovalPolicyReceipt(
            request_id="r9",
            conversation_id=window.current_conversation_id,
            policy="allow_all",
            allowed_tools=(),
        )
    )
    application.processEvents()
    assert "Allow all" in window.permission_chip.accessibleName()

    window.close()
    window.deleteLater()
    application.processEvents()


def test_remote_file_access_control_seeds_optimistic_and_reverts():
    from zara.runtime.commands import FetchFileAccess, FileAccessReceipt, SetFileAccess
    from zara.desktop.permissions import RemoteFileAccessControl

    client = RecordingClient()
    control = RemoteFileAccessControl(client)
    assert control.available()
    assert control.mode_for("conv-1") == "sandbox"

    control.prime("conv-1")
    assert any(isinstance(c, FetchFileAccess) for c in client.submitted)
    assert control.ingest_receipt(
        FileAccessReceipt(
            request_id="r1", conversation_id="conv-1", mode="ask", revision=3
        )
    )
    assert control.mode_for("conv-1") == "ask"

    assert control.set_mode("conv-1", "full") == ""
    assert control.mode_for("conv-1") == "full"
    command = next(c for c in client.submitted if isinstance(c, SetFileAccess))
    assert command.mode == "full"
    assert command.conversation_id == "conv-1"

    assert control.handle_failure(command.request_id)
    assert control.mode_for("conv-1") == "ask"
    assert "unknown mode" in control.set_mode("conv-1", "chaos")
    assert not control.handle_failure("missing-request")


def test_window_ingests_remote_file_receipt(tmp_path):
    application = qt_app()
    from concurrent.futures import Future

    from zara.desktop.conversation import ConversationService, ConversationStore
    from zara.database import DatabaseManager
    from zara.desktop.permissions import (
        RemoteApprovalControl,
        RemoteFileAccessControl,
    )
    from zara.desktop.windows import CopilotWindow
    from zara.runtime.commands import FileAccessReceipt

    class _Bridge(QObject):
        runtime_event = Signal(object)
        command_completed = Signal(object)
        command_failed = Signal(str, str)

        def __init__(self) -> None:
            super().__init__()
            self.submitted: list[object] = []

        def submit(self, command):
            self.submitted.append(command)
            future = Future()
            future.set_result(None)
            return future

    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "remote-file.db"))
    )
    bridge = _Bridge()
    window = CopilotWindow(
        bridge,
        service,
        approvals=RemoteApprovalControl(bridge),
        file_access=RemoteFileAccessControl(bridge),
    )
    window.show()
    application.processEvents()

    assert "Sandbox" in window.permission_chip.accessibleName()
    window.handle_command_completed(
        FileAccessReceipt(
            request_id="r2",
            conversation_id=window.current_conversation_id,
            mode="readonly",
            revision=1,
        )
    )
    application.processEvents()
    assert "Read-only" in window.permission_chip.accessibleName()

    window.close()
    window.deleteLater()
    application.processEvents()


class DyingClient:
    """A daemon client whose handshake is not ready yet."""

    def __init__(self) -> None:
        from zara.zmq_transport import ClientNotReady

        self._error = ClientNotReady("client handshake is not ready")
        self.submitted: list[object] = []

    def submit(self, command):
        self.submitted.append(command)
        raise self._error


def test_remote_controls_survive_unready_client_and_retry():
    from zara.desktop.permissions import RemoteApprovalControl, RemoteFileAccessControl

    client = DyingClient()
    approvals = RemoteApprovalControl(client)
    approvals.prime("conv-1")
    assert approvals.policy_for("conv-1") == "ask"
    # The failed prime stays retryable.
    assert approvals.needs_prime("conv-1")

    assert approvals.set_policy("conv-1", "allow_all") != ""
    assert approvals.policy_for("conv-1") == "ask"

    files = RemoteFileAccessControl(client)
    files.prime("conv-1")
    assert files.mode_for("conv-1") == "sandbox"
    assert files.needs_prime("conv-1")
    assert files.set_mode("conv-1", "full") != ""
    assert files.mode_for("conv-1") == "sandbox"


def test_window_ctor_survives_unready_daemon(tmp_path):
    application = qt_app()
    from zara.desktop.conversation import ConversationService, ConversationStore
    from zara.database import DatabaseManager
    from zara.desktop.permissions import (
        RemoteApprovalControl,
        RemoteFileAccessControl,
    )
    from zara.desktop.windows import CopilotWindow

    client = DyingClient()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "unready.db"))
    )
    window = CopilotWindow(
        client,
        service,
        approvals=RemoteApprovalControl(client),
        file_access=RemoteFileAccessControl(client),
    )
    window.show()
    application.processEvents()
    assert not window.permission_chip.isHidden()
    window.set_status(window.status)
    application.processEvents()
    window.close()
    window.deleteLater()
    application.processEvents()
