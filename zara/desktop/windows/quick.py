"""Compact Quick Copilot surface over Zara's shared desktop conversation state."""

from __future__ import annotations

from dataclasses import replace
from typing import Optional, Sequence

from PySide6.QtCore import QRect, QSettings, QSize, Qt, QTimer, Signal
from PySide6.QtGui import QCloseEvent, QCursor, QHideEvent, QKeyEvent, QResizeEvent, QShowEvent
from PySide6.QtWidgets import (
    QApplication,
    QComboBox,
    QFrame,
    QHBoxLayout,
    QLabel,
    QPushButton,
    QScrollArea,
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
    ContextMeter,
    MessageWidget,
    PermissionMenuButton,
    ProviderMenuButton,
    SlashCommandMenu,
    SteeringQueueBar,
    TranscriptRenderer,
)
from zara.desktop.slash_support import SlashCommandController
from zara.desktop.conversation import ConversationService, ConversationUpdate
from zara.desktop.file_access import FileAccessControl
from zara.desktop.permissions import ApprovalControl
from zara.desktop.qt_bridge import QtRuntimeBridge
from zara.desktop.icons import (
    SpinnerIcon,
    announcement_for_state,
    glyph_for_state,
    icon,
    make_icon_button,
    role_for_state,
)
from zara.desktop.state import DesktopRuntimeState, DesktopStatus, INITIAL_STATUS
from zara.desktop.theme import refresh_dynamic_style
from zara.desktop.windows.fork import fork_conversation_here
from zara.desktop.windows.regenerate import replay_latest_user_turn
from zara.runtime.commands import (
    CancelTurn,
    CompactContext,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchContextUsage,
    SetContextAutoCompact,
    SubmitTurn,
)

_DEFAULT_SIZE = QSize(680, 460)
_GEOMETRY_KEY = "desktop/quick-copilot/geometry"
_MAX_VISIBLE_MESSAGES = 6
_CONTEXT_REFRESH_INTERVAL_MS = 1500


def recover_quick_geometry(
    saved: Optional[QRect],
    screens: Sequence[QRect],
    *,
    preferred_screen: Optional[QRect] = None,
    default_size: QSize = _DEFAULT_SIZE,
    margin: int = 12,
) -> QRect:
    """Recover a Quick Copilot window inside the current virtual desktop."""
    available = [QRect(screen) for screen in screens if screen.isValid()]
    if not available:
        if saved is not None and saved.isValid():
            return QRect(saved)
        return QRect(0, 0, default_size.width(), default_size.height())

    target: Optional[QRect] = None
    candidate = QRect(saved) if saved is not None and saved.isValid() else None
    if candidate is not None:
        intersections = [candidate.intersected(screen) for screen in available]
        areas = [rect.width() * rect.height() if rect.isValid() else 0 for rect in intersections]
        best_index = max(range(len(areas)), key=areas.__getitem__)
        if areas[best_index] > 0:
            target = available[best_index]

    if target is None:
        if preferred_screen is not None:
            for screen in available:
                if screen == preferred_screen or screen.intersects(preferred_screen):
                    target = screen
                    break
        target = target or available[0]
        width = min(default_size.width(), max(1, target.width() - 2 * margin))
        height = min(default_size.height(), max(1, target.height() - 2 * margin))
        x = target.x() + (target.width() - width) // 2
        y = target.y() + (target.height() - height) // 2
        candidate = QRect(x, y, width, height)

    assert candidate is not None
    width = min(candidate.width(), max(1, target.width() - 2 * margin))
    height = min(candidate.height(), max(1, target.height() - 2 * margin))
    left = target.left() + margin
    top = target.top() + margin
    right = target.right() - margin - width + 1
    bottom = target.bottom() - margin - height + 1
    x = max(left, min(candidate.x(), right))
    y = max(top, min(candidate.y(), bottom))
    return QRect(x, y, width, height)


class QuickComposer(ChatComposer):
    """Quick composer with Escape-to-hide in addition to chat key behavior."""

    escape_requested = Signal()

    def keyPressEvent(self, event: QKeyEvent) -> None:  # noqa: N802 - Qt API
        if event.key() == Qt.Key.Key_Escape:
            menu = self.slash_menu
            if menu is not None and menu.is_open():
                menu.dismiss()
            else:
                self.escape_requested.emit()
            event.accept()
            return
        super().keyPressEvent(event)


class QuickCopilotWindow(QWidget, ApprovalDecisionSupport, ProviderSelectionSupport):
    """Keyboard-first projection over the shared ConversationService."""

    expand_requested = Signal(str)
    conversation_changed = Signal(object)
    settings_requested = Signal()

    def __init__(
        self,
        bridge: QtRuntimeBridge,
        conversations: ConversationService,
        *,
        initial_conversation_id: Optional[str] = None,
        settings: Optional[QSettings] = None,
        file_access: Optional[FileAccessControl] = None,
        approvals: Optional[ApprovalControl] = None,
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.bridge = bridge
        self.conversations = conversations
        self._settings = settings or QSettings()
        self._file_access = file_access
        self._approvals = approvals
        self._status = INITIAL_STATUS
        self._allow_close = False
        self._conversation_id = self._resolve_initial_conversation(initial_conversation_id)
        self._cancel_request_id: Optional[str] = None
        self._cancel_conversation_id: Optional[str] = None
        self._submit_request_id: Optional[str] = None
        self._tool_activity_expanded = False

        self.setObjectName("zaraQuickCopilot")
        self.setWindowTitle("Ask Zara")
        self.setWindowFlag(Qt.WindowType.Tool, True)
        self.setWindowFlag(Qt.WindowType.WindowStaysOnTopHint, True)
        self.setAttribute(Qt.WidgetAttribute.WA_DeleteOnClose, False)
        self.setMinimumSize(480, 320)
        self.resize(_DEFAULT_SIZE)

        self.brand_label = QLabel()
        self.brand_label.setObjectName("zaraBrandName")
        self.brand_label.hide()
        self.title_label = QLabel("New chat")
        self.title_label.setObjectName("zaraQuickTitle")
        self.provider_label = QLabel()
        self.provider_label.setObjectName("zaraQuickProvider")
        self.new_chat_button = QPushButton()
        self.new_chat_button.setObjectName("zaraSecondaryAction")
        self.new_chat_button.setAccessibleName("Start a new chat")
        self.new_chat_button.setToolTip("Start a new chat")
        self.expand_button = QPushButton()
        self.expand_button.setObjectName("zaraSecondaryAction")
        self.expand_button.setAccessibleName("Change conversation view")
        self.expand_button.setToolTip("Conversation history and view")
        self.thoughts_button = QPushButton()
        self.thoughts_button.setObjectName("zaraThoughtsToggle")
        self.thoughts_button.setAccessibleName("Expand all tool activity")
        self.thoughts_button.setToolTip("Expand or collapse every tool call and thought")
        self.thoughts_button.setCheckable(True)
        self.settings_button = QPushButton()
        self.settings_button.setObjectName("zaraSecondaryAction")
        self.settings_button.setAccessibleName("Open settings")
        self.settings_button.setToolTip("Settings")
        make_icon_button(self.new_chat_button, "new-chat")
        make_icon_button(self.expand_button, "history")
        make_icon_button(self.thoughts_button, "chevron-down")
        make_icon_button(self.settings_button, "settings")

        self.header_frame = QFrame()
        self.header_frame.setObjectName("zaraQuickHeader")
        header = QHBoxLayout(self.header_frame)
        header.setContentsMargins(0, 0, 0, 12)
        header.setSpacing(8)
        header.addWidget(self.brand_label)
        header.addWidget(self.title_label)
        header.addStretch(1)
        header.addWidget(self.provider_label)
        header.addWidget(self.new_chat_button)
        header.addWidget(self.expand_button)
        header.addWidget(self.thoughts_button)
        header.addWidget(self.settings_button)

        self.runtime_status_label = QLabel()
        self.runtime_status_label.setObjectName("zaraQuickRuntimeStatus")
        self.runtime_status_label.setMinimumWidth(18)
        self.runtime_status_spinner: SpinnerIcon | None = None
        self.runtime_detail_label = QLabel()
        self.runtime_detail_label.setObjectName("zaraQuickRuntimeDetail")
        self.runtime_detail_label.setWordWrap(True)
        self.command_error_label = QLabel()
        self.command_error_label.setObjectName("zaraQuickCommandError")
        self.command_error_label.setWordWrap(True)
        self.command_error_label.hide()

        self.status_frame = QFrame()
        self.status_frame.setObjectName("zaraRuntimeRail")
        self.status_frame.setAccessibleName("Zara runtime status")
        status_row = QHBoxLayout(self.status_frame)
        status_row.setContentsMargins(9, 5, 9, 5)
        status_row.setSpacing(7)
        self.status_lamp = QFrame()
        self.status_lamp.setObjectName("zaraStatusLamp")
        self.status_lamp.setFixedSize(8, 8)
        status_row.addWidget(self.status_lamp)
        status_row.addWidget(self.runtime_status_label)
        status_row.addWidget(self.runtime_detail_label, 1)
        header.insertWidget(3, self.status_frame)

        self.message_container = QWidget()
        self.message_container.setObjectName("zaraMessageContainer")
        self.message_layout = QVBoxLayout(self.message_container)
        self.message_layout.setAlignment(Qt.AlignmentFlag.AlignTop)
        self.message_layout.setContentsMargins(10, 8, 8, 8)
        self.message_layout.setSpacing(6)

        self.empty_state = QFrame()
        self.empty_state.setObjectName("zaraConversationEmptyState")
        empty_layout = QVBoxLayout(self.empty_state)
        empty_layout.setContentsMargins(24, 24, 24, 24)
        empty_layout.setSpacing(6)
        empty_title = QLabel("What can I help with?")
        empty_title.setObjectName("zaraEmptyStateTitle")
        empty_detail = QLabel("Start a conversation or choose one from your history.")
        empty_detail.setObjectName("zaraEmptyStateDetail")
        empty_detail.setWordWrap(True)
        empty_title.setAlignment(Qt.AlignmentFlag.AlignCenter)
        empty_detail.setAlignment(Qt.AlignmentFlag.AlignCenter)
        empty_layout.addWidget(empty_title)
        empty_layout.addWidget(empty_detail)
        self.empty_state.hide()

        self._transcript = TranscriptRenderer(
            self.message_layout,
            widget_factory=self._make_message_widget,
            empty_state=self.empty_state,
        )

        self.message_scroll = QScrollArea()
        self.message_scroll.setObjectName("zaraConversationViewport")
        self.message_scroll.setFrameShape(QFrame.Shape.NoFrame)
        self.message_scroll.setWidgetResizable(True)
        self.message_scroll.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self.message_scroll.setWidget(self.message_container)
        self._bottom_pin = BottomPinScroller(self.message_scroll)

        self.composer = QuickComposer()
        self.composer.setPlaceholderText("Ask Zara…")
        self.composer.setMinimumHeight(32)
        self.composer.setMinimumWidth(160)
        self.composer.setMaximumHeight(80)
        self.slash_menu = SlashCommandMenu()
        self.setFocusProxy(self.composer)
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
        self.context_meter = ContextMeter()
        self.context_meter.auto_compact_toggled.connect(self._toggle_context_auto_compact)
        self._context_refresh_timer = QTimer(self)
        self._context_refresh_timer.setSingleShot(True)
        self._context_refresh_timer.setInterval(_CONTEXT_REFRESH_INTERVAL_MS)
        self._context_refresh_timer.timeout.connect(self._refresh_context_usage_mid_turn)
        self.context_compact_button = QPushButton()
        self.context_compact_button.setObjectName("zaraContextCompact")
        self.context_compact_button.setAccessibleName("Compact conversation context")
        self.context_compact_button.setToolTip("Compact the conversation context now")
        make_icon_button(self.context_compact_button, "compact")
        self.context_compact_button.clicked.connect(self._compact_context)
        self._context_usage = None
        self._context_fetch_request_ids: set[str] = set()
        self._context_compact_request_id: Optional[str] = None
        self._context_toggle_request_id: Optional[str] = None
        self._context_usage_primed = False
        self._turn_was_active = False
        self.provider_gadget = ProviderMenuButton()
        self.provider_gadget.provider_selected.connect(self.select_provider)
        self.provider_gadget.refresh_hook = self.refresh_provider_catalog
        self._init_provider_selection()

        buttons = QVBoxLayout()
        buttons.addWidget(self.action_button)
        buttons.addStretch(1)

        self.composer_shell = QFrame()
        self.composer_shell.setObjectName("zaraComposerShell")
        self.composer_shell.setMaximumHeight(220)
        shell_layout = QVBoxLayout(self.composer_shell)
        shell_layout.setContentsMargins(8, 8, 8, 8)
        shell_layout.setSpacing(4)
        shell_layout.addWidget(self.attach_bar)
        composer_row = QHBoxLayout()
        composer_row.setSpacing(8)
        composer_row.addWidget(
            self.attach_bar.attach_button, 0, Qt.AlignmentFlag.AlignVCenter
        )
        composer_row.addWidget(self.permission_chip, 0, Qt.AlignmentFlag.AlignVCenter)
        composer_row.addWidget(self.provider_gadget, 0, Qt.AlignmentFlag.AlignVCenter)
        composer_row.addWidget(self.approval_bar, 3, Qt.AlignmentFlag.AlignVCenter)
        composer_row.addWidget(self.context_meter, 0, Qt.AlignmentFlag.AlignVCenter)
        composer_row.addWidget(self.context_compact_button, 0, Qt.AlignmentFlag.AlignVCenter)
        composer_row.addWidget(self.composer, 2)
        composer_row.addLayout(buttons)
        shell_layout.addLayout(composer_row)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(18, 16, 18, 18)
        layout.setSpacing(12)
        layout.addWidget(self.header_frame)
        layout.addWidget(self.command_error_label)
        layout.addWidget(self.message_scroll, 1)
        layout.addWidget(self.steering_bar)
        layout.addWidget(self.slash_menu)
        layout.addWidget(self.approval_history_bar)
        layout.addWidget(self.composer_shell)

        self.composer.submit_requested.connect(self.submit_current_text)
        self.composer.textChanged.connect(self._sync_controls)
        self.composer.escape_requested.connect(self.hide)
        self.slash_controller = SlashCommandController(
            composer=self.composer,
            menu=self.slash_menu,
            submit_turn=self._submit_turn_text,
            submit_composer=self.submit_current_text,
            query=self.bridge.submit,
            conversation_id=lambda: self._conversation_id,
            report_error=self._show_command_error,
            parent=self,
        )
        self.action_button.clicked.connect(self._activate_composer_action)
        self.new_chat_button.clicked.connect(self.new_chat)
        self.expand_button.clicked.connect(self._request_expand)
        self.thoughts_button.clicked.connect(self.toggle_all_tool_activity)
        self.settings_button.clicked.connect(self.settings_requested.emit)
        self.set_status(INITIAL_STATUS)
        self._init_approval_decisions()
        self.sync_from_shared_state()
        self.sync_permission_scopes()
        self._apply_header_density()

    @property
    def current_conversation_id(self) -> str:
        return self._conversation_id

    @property
    def message_widgets(self) -> dict[str, MessageWidget]:
        return self._transcript.widgets

    @property
    def _message_widgets(self) -> dict[str, MessageWidget]:
        return self._transcript.widgets

    @property
    def status(self) -> DesktopStatus:
        return self._status

    def bind_conversation(self, conversation_id: str) -> None:
        self.conversations.get_state(conversation_id)
        self._conversation_id = conversation_id
        self.command_error_label.hide()
        self._transcript.reset()
        self._context_refresh_timer.stop()
        self._context_usage = None
        self.context_meter.set_usage(None)
        self.sync_from_shared_state()
        self._scroll_to_bottom()
        self.sync_permission_scopes()

    def new_chat(self) -> None:
        state = self.conversations.create_conversation()
        self.bind_conversation(state.conversation.id)
        self._scroll_to_bottom()
        self.conversation_changed.emit(
            ConversationUpdate(
                conversation_id=state.conversation.id,
                metadata_changed=True,
                full_reload=True,
            )
        )
        self.composer.setFocus()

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
        command, _update = submitted
        self._submit_request_id = command.request_id
        self.command_error_label.hide()
        self.sync_from_shared_state()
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

    def _sync_thoughts_button(self) -> None:
        expanded = self._tool_activity_expanded
        full = "Collapse thoughts" if expanded else "Expand thoughts"
        self.thoughts_button.setText("")
        self.thoughts_button.setIcon(
            icon("chevron-up" if expanded else "chevron-down")
        )
        self.thoughts_button.setAccessibleName(
            "Collapse all tool activity" if expanded else "Expand all tool activity"
        )
        self.thoughts_button.setToolTip(full)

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
        self._submit_request_id = command.request_id
        self.composer.clear()
        self.attach_bar.clear()
        self.command_error_label.hide()
        self.sync_from_shared_state()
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
            self.runtime_status_label.setPixmap(
                icon(glyph, role).pixmap(QSize(16, 16))
            )
        self.runtime_detail_label.setText(status.detail or "Zara is ready.")
        self.runtime_detail_label.setVisible(status.state.value in {"error", "disconnected"})
        self.status_frame.setToolTip(status.detail or "Zara is ready.")
        refresh_dynamic_style(self.status_lamp)
        refresh_dynamic_style(self.runtime_status_label)
        self.resync_permissions_when_unprimed()
        self._resync_context_usage_when_unprimed(status)
        if state_value in {"idle", "ready"} and self._catalog_supported is None:
            self.refresh_provider_catalog()

    def _resync_context_usage_when_unprimed(self, status: DesktopStatus) -> None:
        """Prime the meter once the client can answer a snapshot request."""
        if self._context_usage_primed or status.state is DesktopRuntimeState.STARTING:
            return
        self.sync_context_usage()

    def sync_context_usage(self) -> None:
        """Fetch one bounded usage snapshot for the open conversation."""
        if self._context_fetch_request_ids:
            return
        command = FetchContextUsage(conversation_id=self.current_conversation_id)
        try:
            self.bridge.submit(command)
        except Exception:
            return
        self._context_fetch_request_ids.add(command.request_id)

    def _refresh_context_usage_mid_turn(self) -> None:
        """One bounded mid-turn usage refresh; re-arms while the turn runs.

        The meter never fetches per token (issue #655): a single-shot
        timer bounds the refresh rate, and only genuine turn terminals
        stop it.
        """
        self.sync_context_usage()
        state = self.conversations.get_state(self.current_conversation_id)
        if state.active_turn_id:
            self._context_refresh_timer.start()

    def apply_context_usage(self, snapshot) -> None:
        """Apply one runtime snapshot; foreign-conversation snapshots stay cold."""
        if (
            snapshot is None
            or (
                snapshot.active_conversation_id
                and snapshot.active_conversation_id != self.current_conversation_id
            )
        ):
            self._context_usage = None
            self.context_meter.set_usage(None)
            return
        self._context_usage = snapshot
        self.context_meter.set_usage(snapshot)
        supported = snapshot.compaction_supported
        self.context_meter.setEnabled(supported)
        self.context_compact_button.setEnabled(supported)

    def _compact_context(self) -> None:
        if self._context_compact_request_id is not None:
            return
        command = CompactContext(conversation_id=self.current_conversation_id)
        try:
            self.bridge.submit(command)
        except Exception as error:
            self._show_command_error(str(error))
            return
        self._context_compact_request_id = command.request_id
        self.context_compact_button.setEnabled(False)

    def _toggle_context_auto_compact(self) -> None:
        if self._context_toggle_request_id is not None:
            return
        current = self._context_usage
        enabled = False if current is None else bool(current.auto_compact)
        command = SetContextAutoCompact(enabled=not enabled)
        try:
            self.bridge.submit(command)
        except Exception as error:
            self._show_command_error(str(error))
            return
        self._context_toggle_request_id = command.request_id
        if current is not None:
            self.apply_context_usage(replace(current, auto_compact=not enabled))

    def sync_from_shared_state(self, _event: object = None) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        visible = self._project_messages(state)
        if self._transcript.render(visible):
            self._scroll_to_bottom()
        self._update_provider_label()
        self._refresh_approval_bar()
        self._refresh_steering_bar()
        self._sync_controls()
        self._flush_steering_when_idle()
        turn_active = state.active_turn_id is not None
        if turn_active:
            if not self._context_refresh_timer.isActive():
                self._context_refresh_timer.start()
        elif self._turn_was_active:
            self._context_refresh_timer.stop()
            self.sync_context_usage()
        self._turn_was_active = turn_active

    def _apply_context_receipt(self, receipt: object) -> bool:
        if isinstance(receipt, ContextUsageReceipt):
            self._context_fetch_request_ids.discard(receipt.request_id)
            self._context_usage_primed = True
            self.apply_context_usage(receipt.snapshot)
            return True
        if isinstance(receipt, ContextCompactedReceipt):
            self._context_compact_request_id = None
            self._context_usage_primed = True
            self.apply_context_usage(receipt.snapshot)
            return True
        if isinstance(receipt, ContextAutoCompactReceipt):
            self._context_toggle_request_id = None
            self._context_usage_primed = True
            self.apply_context_usage(receipt.snapshot)
            return True
        return False

    def handle_command_completed(self, receipt: object) -> None:
        request_id = getattr(receipt, "request_id", None)
        if request_id == self._cancel_request_id:
            self._clear_owned_cancellation()
        if request_id == self._submit_request_id:
            self._submit_request_id = None
        if self.slash_controller.handle_receipt(receipt):
            return
        self._handle_approval_receipt(receipt)
        if self._apply_context_receipt(receipt):
            return
        self._handle_provider_receipt(receipt)
        self.sync_from_shared_state()

    def handle_command_failed(self, request_id: str, message: str) -> None:
        relevant = False
        if request_id == self._cancel_request_id:
            self._clear_owned_cancellation()
            relevant = True
        if request_id == self._submit_request_id:
            self._submit_request_id = None
            relevant = True
        if self.slash_controller.handle_failure(request_id, message):
            return
        if self._handle_provider_failure(request_id, message):
            self.sync_from_shared_state()
            return
        if self._handle_approval_failure(request_id, message):
            self.sync_from_shared_state()
            return
        if request_id in self._context_fetch_request_ids:
            self._context_fetch_request_ids.discard(request_id)
            return
        if request_id == self._context_compact_request_id:
            self._context_compact_request_id = None
            self.context_compact_button.setEnabled(
                self._context_usage.compaction_supported if self._context_usage else True
            )
            self.command_error_label.setText(message or "Context compaction failed")
            self.command_error_label.show()
            relevant = True
        if request_id == self._context_toggle_request_id:
            self._context_toggle_request_id = None
            self.command_error_label.setText(message or "Auto-compaction toggle failed")
            self.command_error_label.show()
            relevant = True
        if relevant:
            self.command_error_label.setText(message or "Runtime command failed")
            self.command_error_label.show()
        self.sync_from_shared_state()

    def show_raised(self) -> None:
        self._recover_geometry()
        self.show()
        if self.isMinimized():
            self.showNormal()
        self._focus_composer()
        QTimer.singleShot(0, self._focus_composer)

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
        self._save_geometry()
        self.hide()
        event.ignore()

    def hideEvent(self, event: QHideEvent) -> None:  # noqa: N802 - Qt API
        self._save_geometry()
        super().hideEvent(event)

    def showEvent(self, event: QShowEvent) -> None:  # noqa: N802 - Qt API
        super().showEvent(event)
        QTimer.singleShot(0, self._focus_composer)

    def resizeEvent(self, event: QResizeEvent) -> None:  # noqa: N802 - Qt API
        super().resizeEvent(event)
        self._apply_header_density()

    def keyPressEvent(self, event: QKeyEvent) -> None:  # noqa: N802 - Qt API
        if event.key() == Qt.Key.Key_Escape:
            self.hide()
            event.accept()
            return
        super().keyPressEvent(event)

    def _focus_composer(self) -> None:
        if not self.isVisible():
            return
        app = QApplication.instance()
        if isinstance(app, QApplication):
            app.setActiveWindow(self)
        self.raise_()
        self.activateWindow()
        self.composer.setFocus(Qt.FocusReason.ActiveWindowFocusReason)

    def _apply_header_density(self) -> None:
        compact = self.width() < 560
        narrow = self.width() < 720
        self.brand_label.hide()
        self.runtime_status_label.setVisible(not compact)
        self._sync_thoughts_button()

    def _request_expand(self) -> None:
        self.expand_requested.emit(self.current_conversation_id)

    def _resolve_initial_conversation(self, requested: Optional[str]) -> str:
        if requested:
            self.conversations.get_state(requested)
            return requested
        history = self.conversations.list_conversations(limit=1)
        if history:
            return history[0].id
        return self.conversations.create_conversation().conversation.id

    def _project_messages(self, state):
        return state.messages[-_MAX_VISIBLE_MESSAGES:]

    def _make_message_widget(self, message) -> MessageWidget:
        widget = MessageWidget(message)
        widget.regenerate_requested.connect(self.regenerate_from_message)
        widget.fork_requested.connect(self.fork_from_message)
        widget.set_expanded(self._tool_activity_expanded)
        return widget

    def _update_provider_label(self) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        provider = state.provider or "runtime default"
        suffix = f" / {state.model}" if state.model else ""
        self.provider_label.setText(f"{provider}{suffix}")
        self.provider_label.hide()
        self.status_frame.setToolTip(
            f"{self.runtime_detail_label.text()}\nProvider: {provider}{suffix}"
        )

    def _sync_controls(self) -> None:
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

    def _show_command_error(self, message: str) -> None:
        self.command_error_label.setText(message)
        self.command_error_label.show()

    def _scroll_to_bottom(self) -> None:
        self._bottom_pin.scroll_to_bottom()

    def _saved_geometry(self) -> Optional[QRect]:
        value = self._settings.value(_GEOMETRY_KEY)
        if isinstance(value, QRect) and value.isValid():
            return QRect(value)
        return None

    def _save_geometry(self) -> None:
        geometry = self.geometry()
        if geometry.isValid():
            self._settings.setValue(_GEOMETRY_KEY, geometry)

    def _recover_geometry(self) -> None:
        app = QApplication.instance()
        if not isinstance(app, QApplication):
            return
        screens = [screen.availableGeometry() for screen in app.screens()]
        preferred = app.screenAt(QCursor.pos()) or app.primaryScreen()
        preferred_geometry = preferred.availableGeometry() if preferred is not None else None
        recovered = recover_quick_geometry(
            self._saved_geometry(),
            screens,
            preferred_screen=preferred_geometry,
            default_size=self.size() if self.size().isValid() else _DEFAULT_SIZE,
        )
        self.setGeometry(recovered)


__all__ = ["QuickCopilotWindow", "QuickComposer", "recover_quick_geometry"]
