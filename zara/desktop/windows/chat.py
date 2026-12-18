"""Persistent full-chat PySide6 surface driven only by RuntimeHost events/commands."""

from __future__ import annotations

from collections.abc import Iterable
from typing import Optional

from PySide6.QtCore import QSize, Qt, Signal
from PySide6.QtGui import QCloseEvent
from PySide6.QtWidgets import (
    QHBoxLayout,
    QMenu,
    QInputDialog,
    QFrame,
    QLabel,
    QLineEdit,
    QListWidget,
    QListWidgetItem,
    QPushButton,
    QScrollArea,
    QSplitter,
    QVBoxLayout,
    QWidget,
)

from zara.desktop.approval_actions import ApprovalDecisionSupport
from zara.desktop.approval_history import ApprovalHistoryBar
from zara.desktop.provider_actions import ProviderSelectionSupport
from zara.desktop.chat_widgets import (
    ApprovalBar,
    AttachmentBar,
    BottomPinScroller,
    ChatComposer,
    ComposerActionButton,
    MessageWidget,
    PermissionMenuButton,
    ProviderMenuButton,
    SteeringQueueBar,
    TranscriptRenderer,
)
from zara.desktop.conversation import ConversationService, ConversationUpdate
from zara.desktop.file_access import FileAccessControl
from zara.desktop.permissions import ApprovalControl
from zara.desktop.chat_widgets import SlashCommandMenu
from zara.desktop.qt_bridge import QtRuntimeBridge
from zara.desktop.slash_support import SlashCommandController
from zara.desktop.icons import (
    SpinnerIcon,
    announcement_for_state,
    glyph_for_state,
    icon,
    make_icon_button,
    role_for_state,
)
from zara.desktop.state import DesktopStatus, INITIAL_STATUS
from zara.desktop.theme import refresh_dynamic_style
from zara.desktop.windows.fork import fork_conversation_here
from zara.desktop.windows.regenerate import replay_latest_user_turn
from zara.runtime.commands import (
    CancelTurn,
    CommandReceipt,
    ConversationSkillsReceipt,
    RequestSkillCatalog,
    SetConversationSkills,
    SkillCatalogReceipt,
    SubmitTurn,
)


class FullChatWindow(QWidget, ApprovalDecisionSupport, ProviderSelectionSupport):
    """Native durable conversation surface shared with Quick Copilot."""

    restart_requested = Signal()
    diagnostics_requested = Signal()
    settings_requested = Signal()
    conversation_changed = Signal(object)

    def __init__(
        self,
        bridge: QtRuntimeBridge,
        conversations: ConversationService,
        parent: Optional[QWidget] = None,
        *,
        manage_runtime_events: bool = True,
        approvals: Optional[ApprovalControl] = None,
        file_access: Optional[FileAccessControl] = None,
    ) -> None:
        super().__init__(parent)
        self.bridge = bridge
        self.conversations = conversations
        self._manage_runtime_events = manage_runtime_events
        self._approvals = approvals
        self._file_access = file_access
        self._allow_close = False
        self._status = INITIAL_STATUS
        self._current_conversation_id: Optional[str] = None
        self._cancel_request_id: Optional[str] = None
        self._cancel_conversation_id: Optional[str] = None
        self._tool_activity_expanded = False
        self._pin_endpoint = ""
        self._pin_key_source = ""
        self._init_approval_decisions()

        self.setObjectName("zaraFullChat")
        self.setWindowTitle("Zara")
        self.setMinimumSize(760, 520)
        self.resize(980, 700)

        self.search_edit = QLineEdit()
        self.search_edit.setObjectName("zaraConversationSearch")
        self.search_edit.setPlaceholderText("Search chats")
        self.history_list = QListWidget()
        self.history_list.setObjectName("zaraConversationHistory")
        self.new_chat_button = QPushButton()
        self.new_chat_button.setObjectName("zaraPrimaryAction")
        self.new_chat_button.setAccessibleName("Start a new chat")
        self.new_chat_button.setToolTip("Start a new chat")
        self.rename_button = QPushButton()
        self.rename_button.setObjectName("zaraSecondaryAction")
        self.rename_button.setAccessibleName("Rename conversation")
        self.rename_button.setToolTip("Rename this conversation")
        self.settings_button = QPushButton()
        self.settings_button.setObjectName("zaraSecondaryAction")
        self.settings_button.setAccessibleName("Open settings")
        self.settings_button.setToolTip("Settings")
        make_icon_button(self.new_chat_button, "new-chat")
        make_icon_button(self.rename_button, "rename")
        make_icon_button(self.settings_button, "settings")

        sidebar_buttons = QHBoxLayout()
        sidebar_buttons.addWidget(self.new_chat_button)
        sidebar_buttons.addWidget(self.rename_button)

        self.sidebar = QWidget()
        self.sidebar.setObjectName("zaraConversationSidebar")
        sidebar_layout = QVBoxLayout(self.sidebar)
        sidebar_layout.setContentsMargins(16, 18, 16, 16)
        sidebar_layout.setSpacing(10)
        self.brand_label = QLabel("ZARA")
        self.brand_label.setObjectName("zaraBrandName")
        self.history_label = QLabel("Conversations")
        self.history_label.setObjectName("zaraSurfaceName")
        sidebar_layout.addWidget(self.brand_label)
        sidebar_layout.addWidget(self.history_label)
        sidebar_layout.addWidget(self.search_edit)
        sidebar_layout.addWidget(self.history_list, 1)
        sidebar_layout.addLayout(sidebar_buttons)
        sidebar_layout.addWidget(self.settings_button)

        self.title_label = QLabel("Zara")
        self.title_label.setObjectName("zaraConversationTitle")
        self.provider_label = QLabel("Provider: runtime default")
        self.provider_label.setObjectName("zaraProviderStatus")
        self.runtime_status_label = QLabel()
        self.runtime_status_label.setObjectName("zaraRuntimeStatus")
        self.runtime_status_label.setMinimumWidth(18)
        self.runtime_status_spinner: SpinnerIcon | None = None
        self.runtime_detail_label = QLabel()
        self.runtime_detail_label.setObjectName("zaraRuntimeDetail")
        self.runtime_detail_label.setWordWrap(True)
        self.command_error_label = QLabel()
        self.command_error_label.setObjectName("zaraCommandError")
        self.command_error_label.setWordWrap(True)
        self.command_error_label.hide()

        self.restart_button = QPushButton()
        self.restart_button.setAccessibleName("Restart runtime")
        self.restart_button.setToolTip("Restart the Zara runtime")
        self.diagnostics_button = QPushButton()
        self.diagnostics_button.setAccessibleName("Runtime diagnostics")
        self.diagnostics_button.setToolTip("Runtime diagnostics")
        self.thoughts_button = QPushButton()
        self.thoughts_button.setObjectName("zaraThoughtsToggle")
        make_icon_button(self.thoughts_button, "chevron-down")
        make_icon_button(self.restart_button, "regenerate")
        make_icon_button(self.diagnostics_button, "inspector")
        self.thoughts_button.setAccessibleName("Expand all tool activity")
        self.thoughts_button.setToolTip("Expand or collapse every tool call and thought")
        self.restart_button.setObjectName("zaraSecondaryAction")
        self.diagnostics_button.setObjectName("zaraSecondaryAction")

        self.header_frame = QFrame()
        self.header_frame.setObjectName("zaraConversationHeader")
        header_top = QHBoxLayout(self.header_frame)
        header_top.setContentsMargins(0, 0, 0, 12)
        header_top.setSpacing(10)
        header_top.addWidget(self.title_label, 1)
        header_top.addWidget(self.provider_label)
        header_top.addWidget(self.thoughts_button)

        self.status_frame = QFrame()
        self.status_frame.setObjectName("zaraRuntimeRail")
        runtime_row = QHBoxLayout(self.status_frame)
        runtime_row.setContentsMargins(12, 8, 12, 8)
        runtime_row.setSpacing(10)
        self.status_lamp = QFrame()
        self.status_lamp.setObjectName("zaraStatusLamp")
        self.status_lamp.setFixedSize(8, 8)
        runtime_row.addWidget(self.status_lamp)
        runtime_row.addWidget(self.runtime_status_label)
        runtime_row.addWidget(self.runtime_detail_label, 1)
        runtime_row.addWidget(self.restart_button)
        runtime_row.addWidget(self.diagnostics_button)

        self.message_container = QWidget()
        self.message_container.setObjectName("zaraMessageContainer")
        self.message_layout = QVBoxLayout(self.message_container)
        self.message_layout.setAlignment(Qt.AlignmentFlag.AlignTop)
        self.message_layout.setContentsMargins(4, 6, 10, 6)
        self.message_layout.setSpacing(11)
        self._transcript = TranscriptRenderer(
            self.message_layout,
            widget_factory=self._make_message_widget,
        )

        self.message_scroll = QScrollArea()
        self.message_scroll.setObjectName("zaraConversationViewport")
        self.message_scroll.setFrameShape(QFrame.Shape.NoFrame)
        self.message_scroll.setWidgetResizable(True)
        self.message_scroll.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self.message_scroll.setWidget(self.message_container)
        self._bottom_pin = BottomPinScroller(self.message_scroll)

        self.composer = ChatComposer(minimum_height=70)
        self.composer.setPlaceholderText("Message Zara…")
        self.composer.setMinimumWidth(160)
        self.composer.setMaximumHeight(200)
        self.slash_menu = SlashCommandMenu()
        self.goal_label = QLabel()
        self.goal_label.setObjectName("zaraGoalBanner")
        self.goal_label.setWordWrap(True)
        self.goal_label.hide()
        self.action_button = ComposerActionButton()
        self.action_button.setEnabled(False)
        self.attach_bar = AttachmentBar()
        self.attach_bar.error_reported.connect(self._show_command_error)
        self.steering_bar = SteeringQueueBar()
        self.steering_bar.removal_requested.connect(self._remove_steering_entry)
        self.steering_bar.send_now_requested.connect(self._send_steering_entry_now)
        self.approval_bar = ApprovalBar()
        self.approval_bar.approval_decided.connect(self._decide_approval)
        self.approval_history_bar = ApprovalHistoryBar()
        self.permission_chip = PermissionMenuButton()
        self.permission_chip.approval_policy_selected.connect(self.set_approval_policy)
        self.permission_chip.file_mode_selected.connect(self.set_file_mode)
        self.permission_chip.tool_revoke_requested.connect(self.revoke_tool_always)
        self.provider_gadget = ProviderMenuButton()
        self.provider_gadget.provider_selected.connect(self.pin_current_conversation)
        self.provider_gadget.refresh_hook = self.refresh_provider_catalog
        self._init_provider_selection()
        self.skills_button = QPushButton("Skills")
        self.skills_button.setObjectName("zaraSkillsButton")
        self.skills_button.setAccessibleName("Skills for this chat")
        self.skills_button.setToolTip("Pick which skills this chat loads")
        self.skills_button.clicked.connect(self.show_skills_menu)
        self._skill_entries: tuple = ()
        self._skill_catalog_request_id: Optional[str] = None
        self._skill_catalog_supported: Optional[bool] = None
        self._skill_requests: dict[str, Optional[tuple[str, ...]]] = {}
        self.current_conversation_skills: Optional[frozenset] = None


        composer_buttons = QVBoxLayout()
        composer_buttons.addWidget(self.action_button)
        composer_buttons.addStretch(1)

        self.composer_shell = QFrame()
        self.composer_shell.setObjectName("zaraComposerShell")
        self.composer_shell.setMaximumHeight(320)
        shell_layout = QVBoxLayout(self.composer_shell)
        shell_layout.setContentsMargins(8, 8, 8, 8)
        shell_layout.setSpacing(4)
        shell_layout.addWidget(self.attach_bar)
        composer_row = QHBoxLayout()
        composer_row.setSpacing(8)
        composer_row.addWidget(
            self.attach_bar.attach_button, 0, Qt.AlignmentFlag.AlignBottom
        )
        composer_row.addWidget(self.permission_chip, 0, Qt.AlignmentFlag.AlignBottom)
        composer_row.addWidget(self.provider_gadget, 0, Qt.AlignmentFlag.AlignBottom)
        composer_row.addWidget(self.skills_button, 0, Qt.AlignmentFlag.AlignBottom)
        composer_row.addWidget(self.approval_bar, 3, Qt.AlignmentFlag.AlignBottom)
        composer_row.addWidget(self.composer, 1)
        composer_row.addLayout(composer_buttons)
        shell_layout.addLayout(composer_row)

        conversation = QWidget()
        conversation.setObjectName("zaraConversationSurface")
        conversation_layout = QVBoxLayout(conversation)
        conversation_layout.setContentsMargins(22, 18, 22, 20)
        conversation_layout.setSpacing(12)
        conversation_layout.addWidget(self.header_frame)
        conversation_layout.addWidget(self.status_frame)
        conversation_layout.addWidget(self.command_error_label)
        conversation_layout.addWidget(self.message_scroll, 1)
        conversation_layout.addWidget(self.steering_bar)
        conversation_layout.addWidget(self.goal_label)
        conversation_layout.addWidget(self.slash_menu)
        conversation_layout.addWidget(self.approval_history_bar)
        conversation_layout.addWidget(self.composer_shell)

        self.splitter = QSplitter()
        self.splitter.setObjectName("zaraConversationSplitter")
        self.splitter.addWidget(self.sidebar)
        self.splitter.addWidget(conversation)
        self.splitter.setStretchFactor(0, 0)
        self.splitter.setStretchFactor(1, 1)
        self.splitter.setSizes([240, 740])

        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(self.splitter)

        self.search_edit.textChanged.connect(self.refresh_history)
        self.history_list.itemActivated.connect(self._activate_history_item)
        self.history_list.currentItemChanged.connect(self._history_selection_changed)
        self.new_chat_button.clicked.connect(self.new_chat)
        self.rename_button.clicked.connect(lambda _checked=False: self.rename_current())
        self.composer.submit_requested.connect(self.submit_current_text)
        self.composer.textChanged.connect(self._sync_controls)
        self.slash_controller = SlashCommandController(
            composer=self.composer,
            menu=self.slash_menu,
            submit_turn=self._submit_turn_text,
            submit_composer=self.submit_current_text,
            query=self.bridge.submit,
            conversation_id=lambda: self._current_conversation_id,
            report_error=self._show_command_error,
            system_notice=self._slash_system_notice,
            parent=self,
        )
        self.slash_controller.goal_changed.connect(self._on_goal_changed)
        self.action_button.clicked.connect(self._activate_composer_action)
        self.restart_button.clicked.connect(self.restart_requested.emit)
        self.diagnostics_button.clicked.connect(self.diagnostics_requested.emit)
        self.thoughts_button.clicked.connect(self.toggle_all_tool_activity)
        self.settings_button.clicked.connect(self.settings_requested.emit)

        if self._manage_runtime_events:
            self.bridge.runtime_event.connect(self._on_runtime_envelope)
            self.bridge.command_completed.connect(self._on_command_completed)
            self.bridge.command_failed.connect(self._on_command_failed)

        self._open_initial_conversation()
        self.set_status(INITIAL_STATUS)

    @property
    def status(self) -> DesktopStatus:
        return self._status

    @property
    def current_conversation_id(self) -> str:
        assert self._current_conversation_id is not None
        return self._current_conversation_id

    @property
    def message_widgets(self) -> dict[str, MessageWidget]:
        return self._transcript.widgets

    @property
    def _message_widgets(self) -> dict[str, MessageWidget]:
        return self._transcript.widgets

    def set_status(self, status: DesktopStatus) -> None:
        self._status = status
        state_value = status.state.value
        self.status_lamp.setProperty("runtimeState", state_value)
        self.runtime_status_label.setProperty("runtimeState", state_value)
        glyph = glyph_for_state(state_value)
        role = role_for_state(state_value)
        self.runtime_status_label.setAccessibleName(
            announcement_for_state(state_value)
        )
        self.runtime_status_label.setAccessibleDescription(status.detail)
        if self.runtime_status_spinner is None:
            self.runtime_status_spinner = SpinnerIcon(
                self.runtime_status_label, glyph=glyph, role=role
            )
        self.runtime_status_spinner._glyph = glyph
        self.runtime_status_spinner._role = role
        animated = state_value in {"starting", "thinking", "tool-running", "listening"}
        self.runtime_status_spinner.set_running(animated)
        if not animated:
            self.runtime_status_label.setPixmap(icon(glyph, role).pixmap(QSize(16, 16)))
        self.runtime_detail_label.setText(status.detail or "Zara is ready.")
        self.restart_button.setEnabled(state_value != "starting")
        refresh_dynamic_style(self.status_lamp)
        refresh_dynamic_style(self.runtime_status_label)
        self.resync_permissions_when_unprimed()
        if state_value in {"idle", "ready"} and self._catalog_supported is None:
            self.refresh_provider_catalog()

    def show_raised(self) -> None:
        self.show()
        if self.isMinimized():
            self.showNormal()
        self.raise_()
        self.activateWindow()
        self.composer.setFocus()

    def toggle_visibility(self) -> None:
        if self.isVisible():
            self.hide()
        else:
            self.show_raised()

    def prepare_for_quit(self) -> None:
        self._allow_close = True

    def closeEvent(self, event: QCloseEvent) -> None:  # noqa: N802 - Qt API
        if self._allow_close:
            event.accept()
            return
        self.hide()
        event.ignore()

    def new_chat(self) -> None:
        state = self.conversations.create_conversation()
        self.load_conversation(state.conversation.id)
        self.refresh_history()
        self.conversation_changed.emit(
            ConversationUpdate(
                conversation_id=state.conversation.id,
                metadata_changed=True,
                full_reload=True,
            )
        )
        self.composer.setFocus()

    def open_conversation(self, conversation_id: str) -> None:
        self.load_conversation(conversation_id)
        self.refresh_history()
        self.show_raised()

    def load_conversation(self, conversation_id: str) -> None:
        state = self.conversations.get_state(conversation_id)
        self._current_conversation_id = conversation_id
        self.title_label.setText(state.conversation.title)
        self._update_provider_label()
        self.command_error_label.hide()
        self._render_current()
        self._refresh_approval_bar()
        self.sync_permission_scopes()
        self._refresh_steering_bar()
        self._sync_controls()
        self._flush_steering_when_idle()
        self._select_history_id(conversation_id)
        self.refresh_conversation_pin(conversation_id)
        self.refresh_skill_catalog()
        state = self.conversations.get_state(conversation_id)
        skills = state.conversation.skills
        self.current_conversation_skills = frozenset(skills) if skills else None
        self._sync_skills_button()
        self.slash_controller.refresh_goal()

    def rename_current(self, title: Optional[str] = None) -> None:
        if title is None:
            state = self.conversations.get_state(self.current_conversation_id)
            title, accepted = QInputDialog.getText(
                self,
                "Rename chat",
                "Title",
                text=state.conversation.title,
            )
            if not accepted:
                return
        try:
            update = self.conversations.rename_conversation(self.current_conversation_id, title)
        except ValueError:
            return
        self._render_update(update)
        self.refresh_history()
        self.conversation_changed.emit(update)

    def refresh_history(self, query: Optional[str] = None) -> None:
        if query is None:
            query = self.search_edit.text()
        records = self.conversations.list_conversations(query)
        current_id = self._current_conversation_id
        self.history_list.blockSignals(True)
        self.history_list.clear()
        for record in records:
            item = QListWidgetItem(record.title)
            item.setData(Qt.ItemDataRole.UserRole, record.id)
            self.history_list.addItem(item)
            if record.id == current_id:
                self.history_list.setCurrentItem(item)
        self.history_list.blockSignals(False)

    def submit_current_text(self) -> None:
        text = self.composer.toPlainText().strip()
        if not text and not self.attach_bar.files():
            return
        if self.slash_controller.handle_submission(text):
            return
        self._submit_turn_text(text)

    def regenerate_from_message(self, message_id: str) -> None:
        """Replay the latest user turn on explicit request from a reply."""
        submitted = replay_latest_user_turn(self)
        if submitted is None:
            return
        _command, update = submitted
        self._render_update(update)
        self._sync_controls()
        self._scroll_to_bottom()

    def fork_from_message(self, message_id: str) -> None:
        """Branch the conversation at a user message and bind the fork."""
        fork_conversation_here(self, message_id)

    def toggle_all_tool_activity(self) -> None:
        """Expand or collapse every activity gap and tool call in this surface."""
        self._tool_activity_expanded = not self._tool_activity_expanded
        self._transcript.set_all_activity_expanded(self._tool_activity_expanded)
        self._sync_thoughts_button()

    def refresh_code_theme(self, theme_key: str) -> None:
        """Re-render every visible chat code block with one theme's colors."""
        self._transcript.refresh_code_theme(theme_key)

    def _make_message_widget(self, message) -> MessageWidget:
        widget = MessageWidget(message)
        widget.regenerate_requested.connect(self.regenerate_from_message)
        widget.fork_requested.connect(self.fork_from_message)
        widget.set_expanded(self._tool_activity_expanded)
        return widget

    def _sync_thoughts_button(self) -> None:
        expanded = self._tool_activity_expanded
        self.thoughts_button.setText("")
        self.thoughts_button.setIcon(
            icon("chevron-up" if expanded else "chevron-down")
        )
        self.thoughts_button.setAccessibleName(
            "Collapse all tool activity" if expanded else "Expand all tool activity"
        )

    def _submit_turn_text(self, text: str) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        if state.active_turn_id:
            # Steer only for a genuinely active turn. A stale submit receipt
            # (has_pending_request) with no active turn means the runtime
            # already finished the work and the host serializes the next
            # turn; queueing here would strand the text mid-event lag.
            self._enqueue_steering(text)
            return

        try:
            turn_text = self.attach_bar.composed_text(text)
        except ValueError as error:
            self._show_command_error(str(error))
            return

        command = SubmitTurn(text=turn_text, conversation_id=self.current_conversation_id)
        _, update = self.conversations.add_user_message(
            self.current_conversation_id,
            turn_text,
            request_id=command.request_id,
        )
        self.composer.clear()
        self.attach_bar.clear()
        self.command_error_label.hide()
        self._render_update(update)
        self._sync_controls()
        self._scroll_to_bottom()
        self.conversation_changed.emit(update)
        self.bridge.submit(command)

    def _enqueue_steering(self, text: str) -> None:
        """Park one mid-generation message above the prompt for the next turn."""
        clean_text = text.strip()
        if not clean_text:
            return
        try:
            self.conversations.enqueue_steering(self.current_conversation_id, clean_text)
        except ValueError:
            return
        self.composer.clear()
        self.command_error_label.hide()
        self._refresh_steering_bar()

    def _remove_steering_entry(self, entry_id: str) -> None:
        self.conversations.remove_steering(self.current_conversation_id, entry_id)
        self._refresh_steering_bar()

    def _send_steering_entry_now(self, entry_id: str) -> None:
        """Submit one queued entry immediately instead of waiting for idle."""
        conversation_id = self.current_conversation_id
        entry = next(
            (
                candidate
                for candidate in self.conversations.steering_entries(conversation_id)
                if candidate.id == entry_id
            ),
            None,
        )
        if entry is None:
            return
        state = self.conversations.get_state(conversation_id)
        if state.active_turn_id:
            # "Don't wait": interrupt the in-flight turn with the same
            # CancelTurn command the stop button uses, and hoist this entry
            # to the front so the post-cancellation flush delivers it first.
            self.conversations.prioritize_steering(conversation_id, entry_id)
            self._refresh_steering_bar()
            self.cancel_active_turn()
            return
        self.conversations.remove_steering(conversation_id, entry_id)
        # Guard the direct submit like the idle flush does: the controller
        # syncs synchronously on conversation_changed, before the submit
        # receipt makes the turn active, and must not flush a sibling here.
        self._steering_flushing = True
        try:
            self._submit_turn_text(entry.text)
        finally:
            self._steering_flushing = False

    def _refresh_steering_bar(self) -> None:
        self.steering_bar.set_entries(
            self.conversations.steering_entries(self.current_conversation_id)
        )

    def _flush_steering_when_idle(self) -> None:
        """Deliver the next queued steering message once no turn is in flight."""
        if getattr(self, "_steering_flushing", False):
            return
        state = self.conversations.get_state(self.current_conversation_id)
        if state.active_turn_id:
            return
        entry = self.conversations.pop_steering(self.current_conversation_id)
        if entry is None:
            return
        self._steering_flushing = True
        try:
            self._submit_turn_text(entry.text)
        finally:
            self._steering_flushing = False

    def cancel_active_turn(self) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        if not state.active_turn_id or state.cancel_request_id is not None:
            return
        command = CancelTurn(turn_id=state.active_turn_id)
        state.cancel_request_id = command.request_id
        self._cancel_request_id = command.request_id
        self._cancel_conversation_id = self.current_conversation_id
        self._sync_controls()
        self.conversation_changed.emit(
            ConversationUpdate(
                conversation_id=self.current_conversation_id,
                active_turn_changed=True,
            )
        )
        self.bridge.submit(command)

    def apply_conversation_update(self, update: Optional[ConversationUpdate]) -> None:
        if update is not None and update.conversation_id == self._current_conversation_id:
            self._render_update(update)
        self._sync_controls()
        self._refresh_approval_bar()
        self._refresh_steering_bar()
        self._flush_steering_when_idle()

    def handle_command_completed(
        self,
        receipt: object,
        update: Optional[ConversationUpdate] = None,
    ) -> None:
        request_id = getattr(receipt, "request_id", None)
        if request_id == self._cancel_request_id:
            self._clear_owned_cancellation()
        if self.slash_controller.handle_receipt(receipt):
            self.apply_conversation_update(update)
            return
        self._handle_approval_receipt(receipt)
        self._handle_skill_receipt(receipt)
        self._handle_provider_receipt(receipt)
        self.apply_conversation_update(update)

    def handle_command_failed(
        self,
        request_id: str,
        message: str,
        update: Optional[ConversationUpdate] = None,
    ) -> None:
        if request_id == self._cancel_request_id:
            self._clear_owned_cancellation()
            self.command_error_label.setText(message or "Cancellation failed")
            self.command_error_label.show()
            self._sync_controls()
            return
        if self._handle_skill_failure(request_id, message):
            return
        if self.slash_controller.handle_failure(request_id, message):
            self.apply_conversation_update(update)
            return
        if self._handle_provider_failure(request_id, message):
            return
        if self._handle_approval_failure(request_id, message):
            return
        if update is not None and update.conversation_id == self._current_conversation_id:
            self.command_error_label.setText(message or "Message could not be sent")
            self.command_error_label.show()
        self.apply_conversation_update(update)

    def _on_goal_changed(self, goal_text: str) -> None:
        clean = (goal_text or "").strip()
        if clean:
            self.goal_label.setText(f"Active goal: {clean}")
            self.goal_label.show()
        else:
            self.goal_label.clear()
            self.goal_label.hide()

    def _slash_system_notice(self, content: str, error: str) -> None:
        """Land one system row so failed slash commands stay in history."""
        conversation_id = self._current_conversation_id
        if not conversation_id:
            return
        update = self.conversations.add_system_notice(conversation_id, content, error)
        if update is None:
            return
        self._render_update(update)
        self.conversation_changed.emit(update)

    def _open_initial_conversation(self) -> None:
        history = self.conversations.list_conversations(limit=1)
        if history:
            self.load_conversation(history[0].id)
        else:
            state = self.conversations.create_conversation()
            self.load_conversation(state.conversation.id)
        self.refresh_history()

    def _activate_history_item(self, item: QListWidgetItem) -> None:
        conversation_id = item.data(Qt.ItemDataRole.UserRole)
        if conversation_id:
            self.load_conversation(str(conversation_id))

    def _history_selection_changed(
        self,
        current: Optional[QListWidgetItem],
        _previous: Optional[QListWidgetItem],
    ) -> None:
        if current is None:
            return
        conversation_id = current.data(Qt.ItemDataRole.UserRole)
        if conversation_id and str(conversation_id) != self._current_conversation_id:
            self.load_conversation(str(conversation_id))

    def _on_runtime_envelope(self, envelope) -> None:
        event = getattr(envelope, "event", None)
        if event is None:
            return
        self.apply_conversation_update(self.conversations.apply_event(event))

    def _on_command_completed(self, receipt) -> None:
        if not isinstance(receipt, CommandReceipt):
            return
        update = self.conversations.bind_receipt(receipt)
        self.handle_command_completed(receipt, update)

    def _on_command_failed(self, request_id: str, message: str) -> None:
        if request_id == self._cancel_request_id:
            self.handle_command_failed(request_id, message)
            return
        update = self.conversations.mark_command_failed(request_id, message)
        self.handle_command_failed(request_id, message, update)

    def _render_update(self, update: Optional[ConversationUpdate] = None) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        if update is not None and update.full_reload:
            self._transcript.reset()
        self._transcript.render(state.messages)
        if update is not None and update.metadata_changed:
            self.title_label.setText(state.conversation.title)
            self._update_provider_label()
            self.refresh_history()

    def _render_current(self) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        self._transcript.reset()
        self._transcript.render(state.messages)
        self.title_label.setText(state.conversation.title)
        self._update_provider_label()
        self._scroll_to_bottom()

    def show_skills_menu(self) -> None:
        menu = self.build_skills_menu()
        menu.exec(self.skills_button.mapToGlobal(self.skills_button.rect().bottomLeft()))

    def refresh_skill_catalog(self) -> None:
        if self._skill_catalog_request_id is not None or self._skill_catalog_supported is False:
            return
        command = RequestSkillCatalog()
        self._skill_catalog_request_id = command.request_id
        self._submit_ambient(command)

    def build_skills_menu(self) -> QMenu:
        menu = QMenu(self)
        inherit = menu.addAction("Inherit default (all skills)")
        inherit.setCheckable(True)
        inherit.setChecked(self.current_conversation_skills is None)
        inherit.triggered.connect(lambda _checked=False: self.apply_local_skill_selection(None))
        if self._skill_entries:
            menu.addSeparator()
        for entry in self._skill_entries:
            name = str(getattr(entry, "name", "") or "")
            if not name:
                continue
            description = str(getattr(entry, "description", "") or "")
            label = f"{name} — {description}" if description else name
            action = menu.addAction(label)
            action.setCheckable(True)
            action.setChecked(
                self.current_conversation_skills is not None and name in self.current_conversation_skills
            )
            action.triggered.connect(
                lambda _checked=False, value=name: self._toggle_skill(value)
            )
        if not self._skill_entries:
            unavailable = menu.addAction("No skill catalog available")
            unavailable.setEnabled(False)
        return menu

    def _toggle_skill(self, name: str) -> None:
        current = set(self.current_conversation_skills or ())
        if name in current:
            current.discard(name)
        else:
            current.add(name)
        self.apply_local_skill_selection(tuple(sorted(current)))

    def apply_local_skill_selection(self, skills: Optional[Iterable[str]]) -> None:
        selection = None if skills is None else tuple(sorted(set(skills)))
        conversation_id = self._current_conversation_id
        if conversation_id is None:
            return
        command = SetConversationSkills(
            conversation_id=str(conversation_id),
            skills=selection,
        )
        self._skill_requests[command.request_id] = selection
        self.current_conversation_skills = frozenset(selection) if selection else None
        self._sync_skills_button()
        self.conversations.set_conversation_skills(
            str(conversation_id), list(selection) if selection else None
        )
        self.bridge.submit(command)

    def _sync_skills_button(self) -> None:
        if self.current_conversation_skills is None:
            self.skills_button.setText("Skills")
            self.skills_button.setToolTip("This chat loads skills automatically")
            return
        names = ", ".join(sorted(self.current_conversation_skills))
        self.skills_button.setText(f"Skills ({len(self.current_conversation_skills)})")
        self.skills_button.setToolTip(f"Pinned: {names}")

    def _handle_skill_receipt(self, receipt: object) -> bool:
        request_id = getattr(receipt, "request_id", None)
        if isinstance(receipt, SkillCatalogReceipt):
            self._skill_catalog_request_id = None
            self._skill_catalog_supported = True
            self._skill_entries = tuple(receipt.skills)
            return True
        if isinstance(receipt, ConversationSkillsReceipt):
            requested = self._skill_requests.pop(request_id, None)
            if receipt.applied:
                skills = receipt.skills or ()
                self.current_conversation_skills = frozenset(skills) if skills else None
                self._sync_skills_button()
                return True
            if requested is not None and self._current_conversation_id is not None:
                self.current_conversation_skills = None
                self._sync_skills_button()
                try:
                    self.conversations.set_conversation_skills(
                        str(self._current_conversation_id), None
                    )
                except KeyError:
                    pass
                self.command_error_label.setText(
                    receipt.error or "Skill selection was not applied"
                )
                self.command_error_label.show()
            return True
        if request_id in self._skill_requests:
            self._skill_requests.pop(request_id)
            self.command_error_label.setText("Skill selection failed")
            self.command_error_label.show()
            return True
        return False

    def _handle_skill_failure(self, request_id: str, message: str) -> bool:
        requested = self._skill_requests.pop(request_id, None)
        catalog_stale = request_id == self._skill_catalog_request_id
        if requested is None and not catalog_stale:
            return False
        self._skill_catalog_request_id = None
        if requested is not None:
            self.current_conversation_skills = None
            self._sync_skills_button()
            self.command_error_label.setText(message or "Skill selection failed")
            self.command_error_label.show()
        return True

    def _update_provider_label(self) -> None:
        if self._current_conversation_id is None:
            self.provider_label.setText("Provider: runtime default")
            return
        state = self.conversations.get_state(self._current_conversation_id)
        provider = state.provider or "runtime default"
        suffix = f" / {state.model}" if state.model else ""
        details = self._pin_detail_suffix()
        self.provider_label.setText(f"Provider: {provider}{suffix}{details}")

    def _pin_detail_suffix(self) -> str:
        parts = []
        if self._pin_endpoint:
            parts.append(self._pin_endpoint)
        if self._pin_key_source:
            parts.append(f"key: {self._pin_key_source}")
        return f" · {', '.join(parts)}" if parts else ""

    def _apply_pin_snapshot(
        self,
        provider: str,
        model: str,
        endpoint: str,
        key_source: str,
    ) -> None:
        super()._apply_pin_snapshot(provider, model, endpoint, key_source)
        self._pin_endpoint = endpoint or ""
        self._pin_key_source = key_source or ""
        if self._current_conversation_id is not None:
            suffix = f" / {model}" if model else ""
            details = self._pin_detail_suffix()
            self.provider_label.setText(f"Provider: {provider or 'runtime default'}{suffix}{details}")

    def _sync_controls(self) -> None:
        if self._current_conversation_id is None:
            self.action_button.set_action_mode("send")
            self.action_button.setEnabled(False)
            return
        state = self.conversations.get_state(self.current_conversation_id)
        pending = self.conversations.has_pending_request(self.current_conversation_id)
        active = bool(state.active_turn_id)
        has_text = bool(self.composer.toPlainText().strip())
        if not active:
            state.cancel_request_id = None
        self.action_button.set_action_mode("stop" if active else "send")
        self.action_button.setEnabled(
            active and state.cancel_request_id is None
            or has_text and not pending and not active
        )

    def _activate_composer_action(self) -> None:
        if self.action_button.action_mode == "stop":
            self.cancel_active_turn()
            return
        self.submit_current_text()

    def _clear_owned_cancellation(self) -> None:
        if self._cancel_conversation_id is not None:
            try:
                state = self.conversations.get_state(self._cancel_conversation_id)
            except KeyError:
                state = None
            if state is not None and state.cancel_request_id == self._cancel_request_id:
                state.cancel_request_id = None
        self._cancel_request_id = None
        self._cancel_conversation_id = None

    def _select_history_id(self, conversation_id: str) -> None:
        for index in range(self.history_list.count()):
            item = self.history_list.item(index)
            if str(item.data(Qt.ItemDataRole.UserRole)) == conversation_id:
                self.history_list.blockSignals(True)
                self.history_list.setCurrentItem(item)
                self.history_list.blockSignals(False)
                return

    def _show_command_error(self, message: str) -> None:
        self.command_error_label.setText(message)
        self.command_error_label.show()

    def _scroll_to_bottom(self) -> None:
        self._bottom_pin.scroll_to_bottom()


__all__ = ["FullChatWindow"]
