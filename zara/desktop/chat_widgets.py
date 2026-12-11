"""Native Qt widgets used by Zara's full conversation surface."""

from __future__ import annotations

import math
import re
from pathlib import Path
from typing import Optional

from PySide6.QtCore import QObject, QPoint, QSize, QRect, Qt, QTimer, Signal
from PySide6.QtGui import QFontDatabase, QFontMetrics, QKeyEvent, QResizeEvent
from PySide6.QtWidgets import (
    QApplication,
    QFileDialog,
    QFrame,
    QHBoxLayout,
    QLabel,
    QLayout,
    QPlainTextEdit,
    QPushButton,
    QSizePolicy,
    QStyle,
    QTextBrowser,
    QVBoxLayout,
    QWidget,
)

from zara.desktop.attachments import MAX_ATTACHMENT_BYTES, MAX_ATTACHMENT_FILES, compose_turn_text
from zara.desktop.conversation import MessageRecord, MessageRole, MessageStatus, SteeringEntry
from zara.desktop.org_markup import detect_markup, highlight_code, org_to_html, split_org_blocks
from zara.desktop.icons import icon, make_icon_button
from zara.desktop.theme import refresh_dynamic_style

_FENCE_RE = re.compile(r"```([^\n`]*)\n(.*?)```", re.DOTALL)


class _MessageBody(QTextBrowser):
    """Rich message text that follows document height instead of filling the viewport.

    A ``maximum_height`` clamp embeds inner scrolling for bubble classes;
    ``None`` (assistant column bodies) removes the clamp and the scrollbars
    entirely: the body always grows to its document height.
    """

    def __init__(self, *, maximum_height: Optional[int] = 280) -> None:
        super().__init__()
        self._maximum_body_height = maximum_height
        if maximum_height is None:
            self.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
            self.setVerticalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self._fit_timer = QTimer(self)
        self._fit_timer.setSingleShot(True)
        self._fit_timer.timeout.connect(self._fit_document)
        self.setObjectName("zaraMessageBody")
        self.setOpenExternalLinks(True)
        self.setFrameShape(QFrame.Shape.NoFrame)
        self.viewport().setAutoFillBackground(False)
        self.viewport().setStyleSheet("background: transparent;")
        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.document().documentLayout().documentSizeChanged.connect(self._fit_document)

    def resizeEvent(self, event: QResizeEvent) -> None:  # noqa: N802 - Qt API
        super().resizeEvent(event)
        self._fit_timer.start(0)

    def _fit_document(self) -> None:
        viewport_width = self.viewport().width()
        if viewport_width > 0:
            self.document().setTextWidth(viewport_width)
        target = math.ceil(self.document().size().height()) + self.frameWidth() * 2 + 4
        if self._maximum_body_height is None:
            self.setFixedHeight(max(32, target))
        else:
            self.setFixedHeight(max(32, min(self._maximum_body_height, target)))


class _CodeBody(QTextBrowser):
    """Highlighted code that never scrolls: the height follows its document."""

    def __init__(self) -> None:
        super().__init__()
        self.setObjectName("zaraCodeEditor")
        self.setReadOnly(True)
        self.setOpenExternalLinks(False)
        self.setFrameShape(QFrame.Shape.NoFrame)
        self.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self.setVerticalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.setFont(QFontDatabase.systemFont(QFontDatabase.SystemFont.FixedFont))
        self.document().documentLayout().documentSizeChanged.connect(self._fit_height)

    def set_code_html(self, html_text: str) -> None:
        self.setHtml(html_text)
        self._fit_height()

    def resizeEvent(self, event: QResizeEvent) -> None:  # noqa: N802 - Qt API
        super().resizeEvent(event)
        self._fit_height()

    def _fit_height(self) -> None:
        viewport_width = self.viewport().width()
        if viewport_width > 0:
            self.document().setTextWidth(viewport_width)
        target = math.ceil(self.document().size().height()) + self.frameWidth() * 2 + 10
        self.setFixedHeight(max(40, target))


class BottomPinScroller(QObject):
    """Keep a scroll area pinned to its bottom until the user scrolls away.

    Layout churn above the viewport (composer growth, streaming content,
    message body re-fits) changes the scrollbar range without a scroll
    command; a pinned viewport follows every range change instead of
    drifting up. Scrolling away unpins, scrolling back to the bottom
    repins.
    """

    def __init__(
        self,
        scroll_area,
        *,
        tolerance: int = 16,
        parent: Optional[QObject] = None,
    ) -> None:
        super().__init__(parent or scroll_area)
        self._scroll_area = scroll_area
        self._tolerance = tolerance
        self._pinned = True
        bar = self._bar()
        bar.valueChanged.connect(self._on_value_changed)
        bar.rangeChanged.connect(self._on_range_changed)

    @property
    def pinned(self) -> bool:
        return self._pinned

    def _bar(self):
        return self._scroll_area.verticalScrollBar()

    def _on_value_changed(self, value: int) -> None:
        bar = self._bar()
        self._pinned = value >= bar.maximum() - self._tolerance

    def _on_range_changed(self, _minimum: int, maximum: int) -> None:
        if self._pinned:
            self._bar().setValue(maximum)

    def scroll_to_bottom(self) -> None:
        """Re-pin and jump to the bottom now and after pending layout."""
        self._pinned = True
        bar = self._bar()
        bar.setValue(bar.maximum())
        QTimer.singleShot(0, lambda: self._bar().setValue(self._bar().maximum()))


class ChatComposer(QPlainTextEdit):
    """Multiline composer: Enter submits, Shift+Enter inserts a newline."""

    submit_requested = Signal()

    def __init__(
        self,
        parent: Optional[QWidget] = None,
        *,
        minimum_height: int = 32,
    ) -> None:
        super().__init__(parent)
        self._preferred_height = minimum_height
        self._minimum_composer_height = minimum_height
        self.setMinimumHeight(minimum_height)
        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.document().documentLayout().documentSizeChanged.connect(self._fit_document)
        self.textChanged.connect(self._fit_document)
        QTimer.singleShot(0, self._fit_document)

    def sizeHint(self) -> QSize:  # noqa: N802 - Qt API
        hint = super().sizeHint()
        hint.setHeight(self._preferred_height)
        return hint

    def minimumSizeHint(self) -> QSize:  # noqa: N802 - Qt API
        hint = super().minimumSizeHint()
        hint.setHeight(self.minimumHeight())
        return hint

    def keyPressEvent(self, event: QKeyEvent) -> None:  # noqa: N802 - Qt API
        if event.key() in {Qt.Key.Key_Return, Qt.Key.Key_Enter}:
            if event.modifiers() & Qt.KeyboardModifier.ShiftModifier:
                super().keyPressEvent(event)
                return
            self.submit_requested.emit()
            event.accept()
            return
        super().keyPressEvent(event)

    def _fit_document(self, *_args) -> None:
        line_count = max(1, self.document().lineCount())
        text_height = line_count * self.fontMetrics().lineSpacing()
        target = max(self._minimum_composer_height, text_height + 12)
        preferred_height = min(self.maximumHeight(), target)
        if preferred_height == self._preferred_height:
            return
        self._preferred_height = preferred_height
        self.setMinimumHeight(preferred_height)
        self.resize(self.width(), preferred_height)
        self.updateGeometry()


class ChipFlowLayout(QLayout):
    """Left-to-right wrapping layout for short chips; never scrolls."""

    def __init__(self, parent: Optional[QWidget] = None, *, spacing: int = 6) -> None:
        super().__init__(parent)
        self._items: list = []
        self._spacing = spacing
        self.setContentsMargins(0, 0, 0, 0)

    def addItem(self, item) -> None:  # noqa: N802 - Qt API
        self._items.append(item)

    def count(self) -> int:
        return len(self._items)

    def itemAt(self, index):  # noqa: N802 - Qt API
        if 0 <= index < len(self._items):
            return self._items[index]
        return None

    def takeAt(self, index):  # noqa: N802 - Qt API
        if 0 <= index < len(self._items):
            return self._items.pop(index)
        return None

    def expandingDirections(self) -> Qt.Orientation:  # noqa: N802 - Qt API
        return Qt.Orientation(0)

    def hasHeightForWidth(self) -> bool:  # noqa: N802 - Qt API
        return True

    def heightForWidth(self, width: int) -> int:  # noqa: N802 - Qt API
        return self._do_layout(QRect(0, 0, width, 0), test_only=True)

    def setGeometry(self, rect: QRect) -> None:  # noqa: N802 - Qt API
        super().setGeometry(rect)
        self._do_layout(rect, test_only=False)

    def sizeHint(self) -> QSize:  # noqa: N802 - Qt API
        return self.minimumSize()

    def minimumSize(self) -> QSize:  # noqa: N802 - Qt API
        size = QSize()
        for item in self._items:
            size = size.expandedTo(item.minimumSize())
        margins = self.contentsMargins()
        size += QSize(margins.left() + margins.right(), margins.top() + margins.bottom())
        return size

    def _do_layout(self, rect: QRect, *, test_only: bool) -> int:
        margins = self.contentsMargins()
        effective = rect.adjusted(
            margins.left(), margins.top(), -margins.right(), -margins.bottom()
        )
        x = effective.x()
        y = effective.y()
        line_height = 0
        for item in self._items:
            hint = item.sizeHint()
            next_x = x + hint.width() + self._spacing
            if next_x - self._spacing > effective.right() + 1 and line_height > 0:
                x = effective.x()
                y = y + line_height + self._spacing
                next_x = x + hint.width() + self._spacing
                line_height = 0
            if not test_only:
                item.setGeometry(QRect(QPoint(x, y), hint))
            x = next_x
            line_height = max(line_height, hint.height())
        return y + line_height - rect.y() + margins.bottom()


class AttachmentBar(QWidget):
    """Composer attachment state: removable wrapping chips, no scrollbars.

    The attach ("+") button is owned here but embedded by the windows in
    the prompt row; the chip strip hides itself while no files are chosen.
    """

    error_reported = Signal(str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraAttachmentBar")
        self._files: list[str] = []
        self._remove_buttons: dict[str, QPushButton] = {}

        self.attach_button = QPushButton()
        self.attach_button.setObjectName("zaraAttachButton")
        self.attach_button.setAccessibleName("Attach files")
        self.attach_button.setToolTip(
            f"Attach up to {MAX_ATTACHMENT_FILES} small text files"
        )
        make_icon_button(self.attach_button, "new-chat")
        self.attach_button.setFocusPolicy(Qt.FocusPolicy.TabFocus)

        self.file_label = QLabel()
        self.file_label.setObjectName("zaraAttachmentFiles")
        self.file_label.setWordWrap(True)

        self.chips_host = QWidget(self)
        self.chips_host.setLayout(ChipFlowLayout(self.chips_host))

        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(4)
        layout.addWidget(self.file_label)
        layout.addWidget(self.chips_host)

        self.attach_button.clicked.connect(self._attach_from_dialog)
        self._sync_label()

    def files(self) -> tuple[str, ...]:
        return tuple(self._files)

    def remove_button(self, path: str) -> QPushButton:
        return self._remove_buttons[path]

    def clear(self) -> None:
        for button in self._remove_buttons.values():
            button.deleteLater()
        self._remove_buttons.clear()
        self._files.clear()
        self.file_label.clear()

    def composed_text(self, base_text: str) -> str:
        return compose_turn_text(base_text, self._files)

    def add_files(self, paths) -> None:
        for path in paths:
            candidate = str(path)
            if candidate in self._files:
                continue
            if len(self._files) >= MAX_ATTACHMENT_FILES:
                self.error_reported.emit(
                    f"attachment limit is {MAX_ATTACHMENT_FILES} files"
                )
                return
            try:
                stat = Path(candidate).stat()
            except OSError as error:
                self.error_reported.emit(f"Attachment cannot be read: {error}")
                continue
            if stat.st_size > MAX_ATTACHMENT_BYTES:
                self.error_reported.emit(
                    f"Attachment {Path(candidate).name} is too large "
                    f"({stat.st_size} bytes, limit {MAX_ATTACHMENT_BYTES})"
                )
                continue
            self._files.append(candidate)
            self._add_chip(candidate)
        self._sync_label()

    def _add_chip(self, path: str) -> None:
        name = Path(path).name
        chip = QPushButton(f"{name} ×")
        chip.setObjectName("zaraAttachmentChip")
        chip.setToolTip(f"Remove attachment {name}")
        chip.setAccessibleName(f"Remove attachment {name}")
        chip.clicked.connect(lambda _checked=False, target=path: self._remove(target))
        self._remove_buttons[path] = chip
        self.chips_host.layout().addWidget(chip)

    def _remove(self, path: str) -> None:
        button = self._remove_buttons.pop(path, None)
        if button is not None:
            button.deleteLater()
        if path in self._files:
            self._files.remove(path)
        self._sync_label()

    def _sync_label(self) -> None:
        if self._files:
            names = ", ".join(Path(path).name for path in self._files)
            self.file_label.setText(f"Attached: {names}")
            self.setVisible(True)
        else:
            self.file_label.clear()
            self.setVisible(False)

    def _attach_from_dialog(self) -> None:
        self.add_files(self._choose_files())

    def _choose_files(self) -> list[str]:
        selected, _filter = QFileDialog.getOpenFileNames(self, "Attach files")
        return list(selected)


class SteeringQueueBar(QFrame):
    """Queued mid-generation messages, piled up directly above the prompt.

    Each steering entry renders as a removable row; the bar hides itself
    while the queue is empty so the prompt area keeps its density.
    """

    removal_requested = Signal(str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraSteeringQueue")
        self._entries: tuple[SteeringEntry, ...] = ()
        self._remove_buttons: dict[str, QPushButton] = {}

        self.queue_label = QLabel()
        self.queue_label.setObjectName("zaraSteeringQueueLabel")

        self.rows_host = QWidget(self)
        self.rows_layout = QVBoxLayout(self.rows_host)
        self.rows_layout.setContentsMargins(0, 0, 0, 0)
        self.rows_layout.setSpacing(4)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(10, 8, 10, 8)
        layout.setSpacing(6)
        layout.addWidget(self.queue_label)
        layout.addWidget(self.rows_host)
        self._sync_visibility()

    def entries(self) -> tuple[SteeringEntry, ...]:
        return self._entries

    def remove_button(self, entry_id: str) -> QPushButton:
        return self._remove_buttons[entry_id]

    def set_entries(self, entries: tuple[SteeringEntry, ...]) -> None:
        if entries == self._entries:
            return
        self._entries = tuple(entries)
        for button in self._remove_buttons.values():
            button.deleteLater()
        self._remove_buttons.clear()
        while self.rows_layout.count():
            item = self.rows_layout.takeAt(0)
            widget = item.widget()
            if widget is not None:
                widget.setParent(None)
                widget.deleteLater()
        for entry in self._entries:
            row = QWidget(self.rows_host)
            row_layout = QHBoxLayout(row)
            row_layout.setContentsMargins(0, 0, 0, 0)
            row_layout.setSpacing(6)
            text_label = QLabel(entry.text)
            text_label.setObjectName("zaraSteeringQueueText")
            metrics = QFontMetrics(text_label.font())
            text_label.setText(metrics.elidedText(entry.text, Qt.TextElideMode.ElideRight, 420))
            text_label.setToolTip(entry.text)
            row_layout.addWidget(text_label, 1)
            remove = QPushButton("×")
            remove.setObjectName("zaraSteeringRemove")
            remove.setAccessibleName(f"Remove queued message {entry.text}")
            remove.setToolTip("Remove this queued message")
            remove.clicked.connect(
                lambda _checked=False, entry_id=entry.id: self.removal_requested.emit(entry_id)
            )
            self._remove_buttons[entry.id] = remove
            row_layout.addWidget(remove)
            self.rows_layout.addWidget(row)
        self._sync_visibility()

    def _sync_visibility(self) -> None:
        if self._entries:
            count = len(self._entries)
            self.queue_label.setText(f"Queued for after this reply ({count})")
            self.setVisible(True)
        else:
            self.queue_label.clear()
            self.setVisible(False)


class ComposerActionButton(QPushButton):
    """One familiar composer control that becomes Stop during generation."""

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraComposerAction")
        self.setIconSize(QSize(17, 17))
        self.set_action_mode("send")

    @property
    def action_mode(self) -> str:
        return str(self.property("actionMode"))

    def set_action_mode(self, mode: str) -> None:
        if mode not in {"send", "stop"}:
            raise ValueError(f"unsupported composer action mode: {mode}")
        if mode == self.action_mode:
            return
        self.setProperty("actionMode", mode)
        if mode == "stop":
            icon = self.style().standardIcon(QStyle.StandardPixmap.SP_MediaStop)
            label = "Stop generating"
        else:
            icon = self.style().standardIcon(QStyle.StandardPixmap.SP_ArrowUp)
            label = "Send message"
        self.setIcon(icon)
        self.setToolTip(label)
        self.setAccessibleName(label)
        refresh_dynamic_style(self)


class MessageWidget(QFrame):
    """Render one message without requiring WebEngine or rebuilding its siblings."""

    regenerate_requested = Signal(str)
    fork_requested = Signal(str)

    def __init__(self, message: MessageRecord, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraMessage")
        self.setFrameShape(QFrame.Shape.NoFrame)
        self._message: Optional[MessageRecord] = None
        self._rendered_signature: Optional[tuple[MessageRole, str]] = None
        self._expanded = False
        self._content_available = True
        self.code_copy_buttons: list[QPushButton] = []
        self.code_blocks: list[str] = []
        self.code_bodies: list[_CodeBody] = []
        self.body_text = ""

        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)

        self.bubble = QFrame()
        self.bubble.setObjectName("zaraMessageBubble")
        self.bubble.setFrameShape(QFrame.Shape.NoFrame)
        self.bubble.setSizePolicy(QSizePolicy.Policy.Fixed, QSizePolicy.Policy.Fixed)

        self.role_label = QLabel()
        self.role_label.setObjectName("zaraMessageRole")
        self.status_label = QLabel()
        self.status_label.setObjectName("zaraMessageStatus")
        self.error_label = QLabel()
        self.error_label.setObjectName("zaraMessageError")
        self.error_label.setWordWrap(True)

        header = QHBoxLayout()
        self.expand_toggle = QPushButton()
        self.expand_toggle.setObjectName("zaraExpandActivity")
        self.expand_toggle.setAccessibleName("Expand activity")
        self.expand_toggle.setToolTip("Expand tool activity")
        self.expand_toggle.setVisible(False)
        self.expand_toggle.clicked.connect(
            lambda _checked=False: self.set_expanded(not self._expanded)
        )
        header.addWidget(self.expand_toggle)
        header.addWidget(self.role_label)
        header.addStretch(1)
        header.addWidget(self.status_label)

        self.content_widget = QWidget()
        self.content_widget.setObjectName("zaraMessageContent")
        self.content_layout = QVBoxLayout(self.content_widget)
        self.content_layout.setContentsMargins(0, 0, 0, 0)
        self.content_layout.setSpacing(6)

        bubble_layout = QVBoxLayout(self.bubble)
        bubble_layout.setContentsMargins(14, 10, 14, 11)
        bubble_layout.setSpacing(7)
        bubble_layout.addLayout(header)
        bubble_layout.addWidget(self.content_widget)
        bubble_layout.addWidget(self.error_label)

        self.reply_actions = QWidget(self)
        self.reply_actions.setObjectName("zaraReplyActions")
        actions_row = QHBoxLayout(self.reply_actions)
        actions_row.setContentsMargins(0, 0, 0, 0)
        actions_row.setSpacing(6)
        self.copy_button = QPushButton()
        self.copy_button.setObjectName("zaraMessageAction")
        self.copy_button.setAccessibleName("Copy reply")
        self.copy_button.setToolTip("Copy this reply")
        make_icon_button(self.copy_button, "copy")
        self.copy_button.clicked.connect(self._copy_reply)
        self.regenerate_button = QPushButton()
        self.regenerate_button.setObjectName("zaraMessageAction")
        self.regenerate_button.setAccessibleName("Regenerate reply")
        self.regenerate_button.setToolTip("Ask Zara again with the same message")
        make_icon_button(self.regenerate_button, "regenerate")
        self.regenerate_button.clicked.connect(self._request_regenerate)
        self.fork_button = QPushButton(self)
        self.fork_button.setObjectName("zaraMessageAction")
        self.fork_button.setAccessibleName("Fork conversation here")
        self.fork_button.setToolTip("Fork conversation here")
        make_icon_button(self.fork_button, "fork")
        self.fork_button.clicked.connect(self._request_fork)
        actions_row.addStretch(1)
        actions_row.addWidget(self.copy_button)
        actions_row.addWidget(self.regenerate_button)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(4, 2, 4, 2)
        layout.setSpacing(3)
        if message.role is MessageRole.USER:
            user_row = QHBoxLayout()
            user_row.setContentsMargins(0, 0, 0, 0)
            user_row.setSpacing(6)
            user_row.addStretch(1)
            user_row.addWidget(self.bubble)
            user_row.addWidget(self.fork_button, 0, Qt.AlignmentFlag.AlignVCenter)
            layout.addLayout(user_row)
        else:
            layout.addWidget(self.bubble)
            layout.addWidget(self.reply_actions)

        self.set_message(message)

    @property
    def message_id(self) -> str:
        return self._message.id

    @property
    def message(self) -> MessageRecord:
        return self._message

    def _uses_bubble(self) -> bool:
        """Bubble classes: every message except ordinary assistant output.

        Assistant messages sent via chat tools carry tool_run_id and keep
        the bubble treatment; plain assistant replies render as a
        full-width column with no bubble frame.
        """
        message = self._message
        if message.role is MessageRole.ASSISTANT:
            return bool(message.tool_run_id)
        return True

    def _width_policy(self) -> str:
        return "bubble" if self._uses_bubble() else "column"

    def set_message(self, message: MessageRecord) -> None:
        # ConversationState mutates MessageRecord instances in place, so
        # record equality cannot detect changes; compare immutable snapshots.
        signature = (message.role, message.content)
        content_unchanged = signature == self._rendered_signature
        visible_unchanged = (
            content_unchanged
            and self._message is not None
            and message.status == self._message.status
            and message.error == self._message.error
        )
        self._message = message
        if visible_unchanged:
            return
        self._rendered_signature = signature
        policy = self._width_policy()
        self.setProperty("messageRole", message.role.value)
        message_kind = "activity" if message.role is MessageRole.TOOL else "chat"
        self.setProperty("messageKind", message_kind)
        self.bubble.setProperty("messageRole", message.role.value)
        self.bubble.setProperty("messageKind", message_kind)
        self.bubble.setProperty("bubblePolicy", policy)
        self.status_label.setProperty("messageStatus", message.status.value)
        role_text, body_text = self._presentation_text(message)
        self.body_text = body_text
        self.role_label.setText(role_text)
        self.role_label.setVisible(message.role is not MessageRole.USER)
        reply_role = message.role is MessageRole.ASSISTANT
        self.reply_actions.setVisible(reply_role)
        self.copy_button.setVisible(reply_role)
        self.regenerate_button.setVisible(reply_role)
        self.fork_button.setVisible(message.role is MessageRole.USER)
        if message.role is not MessageRole.TOOL:
            self._expanded = True
        self.status_label.setText(self._status_text(message.role, message.status))
        self.status_label.setVisible(bool(self.status_label.text()))
        self.error_label.setText(message.error)
        self.error_label.setVisible(bool(message.error))
        if not content_unchanged:
            self._render_content(message, body_text)
        self._apply_expansion()
        self.setAccessibleName(f"{role_text or 'You'} message")
        if policy == "column":
            self.layout().setAlignment(self.bubble, Qt.AlignmentFlag.AlignHCenter)
        elif message.role is not MessageRole.USER:
            self.layout().setAlignment(self.bubble, Qt.AlignmentFlag.AlignLeft)
        self._fit_bubble_width()
        refresh_dynamic_style(self)
        refresh_dynamic_style(self.bubble)
        refresh_dynamic_style(self.status_label)

    def set_expanded(self, expanded: bool) -> None:
        """Expand or collapse this message's detail body (tool activity)."""
        self._expanded = bool(expanded)
        self._apply_expansion()

    def _apply_expansion(self) -> None:
        is_tool = self._message.role is MessageRole.TOOL
        self.expand_toggle.setVisible(is_tool)
        if not is_tool:
            self.content_widget.setVisible(True)
            return
        expanded = self._expanded
        self.expand_toggle.setText("")
        self.expand_toggle.setIcon(
            icon("chevron-up" if expanded else "chevron-down")
        )
        self.expand_toggle.setAccessibleName("Collapse activity" if expanded else "Expand activity")
        self.expand_toggle.setToolTip(
            "Collapse tool activity" if expanded else "Expand tool activity"
        )
        self.content_widget.setVisible(expanded and self._content_available)

    def copy_code(self, index: int) -> None:
        if not 0 <= index < len(self.code_blocks):
            return
        QApplication.clipboard().setText(self.code_blocks[index])

    def _copy_code_text(self, code: str) -> None:
        QApplication.clipboard().setText(code)

    def _copy_reply(self) -> None:
        QApplication.clipboard().setText(self._message.content)

    def _request_regenerate(self) -> None:
        self.regenerate_requested.emit(self._message.id)

    def _request_fork(self) -> None:
        self.fork_requested.emit(self._message.id)

    def resizeEvent(self, event: QResizeEvent) -> None:  # noqa: N802 - Qt API
        super().resizeEvent(event)
        self._fit_bubble_width()

    def _render_content(self, message: MessageRecord, content: str) -> None:
        while self.content_layout.count():
            item = self.content_layout.takeAt(0)
            widget = item.widget()
            if widget is not None:
                widget.setParent(None)
                widget.deleteLater()
        self.code_copy_buttons.clear()
        self.code_blocks.clear()
        self.code_bodies.clear()

        self._content_available = not (
            message.role is MessageRole.TOOL
            and content.lower() in {
                "queued",
                "running",
                "waiting for approval",
                "completed",
                "failed",
                "cancelled",
            }
        )
        if not self._content_available:
            return

        if message.role is MessageRole.ASSISTANT:
            self._render_reply_markup(content or "...")
            return

        text = _MessageBody(maximum_height=220)
        if message.role is MessageRole.USER:
            text.setPlainText(content)
        else:
            text.setMarkdown(content)
        self.content_layout.addWidget(text)

    def _render_reply_markup(self, content: str) -> None:
        """Render assistant content in Org mode or Markdown, per its markers."""

        if detect_markup(content) == "org":
            for kind, payload, language in split_org_blocks(content):
                if kind == "code":
                    self._add_code_block(language, payload)
                else:
                    self._add_html(org_to_html(payload))
            return
        self._render_markdown_with_code(content)

    def _reply_body(self) -> _MessageBody:
        """Assistant reply text bodies: uncapped for the column policy."""
        return _MessageBody(maximum_height=None if self._width_policy() == "column" else 280)

    def _add_html(self, html_text: str) -> None:
        view = self._reply_body()
        view.setHtml(html_text)
        self.content_layout.addWidget(view)

    def _render_markdown_with_code(self, content: str) -> None:
        cursor = 0
        matches = list(_FENCE_RE.finditer(content))
        if not matches:
            self._add_markdown(content)
            return

        for match in matches:
            prefix = content[cursor : match.start()]
            if prefix:
                self._add_markdown(prefix)
            language = match.group(1).strip()
            code = match.group(2)
            self._add_code_block(language, code)
            cursor = match.end()
        suffix = content[cursor:]
        if suffix:
            self._add_markdown(suffix)

    def _add_markdown(self, markdown: str) -> None:
        view = self._reply_body()
        view.setMarkdown(markdown)
        self.content_layout.addWidget(view)

    def _add_code_block(self, language: str, code: str) -> None:
        container = QFrame()
        container.setObjectName("zaraCodeBlock")
        container.setFrameShape(QFrame.Shape.NoFrame)
        layout = QVBoxLayout(container)
        layout.setContentsMargins(11, 10, 11, 11)
        layout.setSpacing(8)

        header = QHBoxLayout()
        header.addWidget(QLabel(language or "code"))
        header.addStretch(1)
        copy_button = QPushButton()
        copy_button.setObjectName("zaraSecondaryAction")
        copy_button.setAccessibleName("Copy code")
        copy_button.setToolTip("Copy code")
        make_icon_button(copy_button, "copy")
        copy_button.clicked.connect(
            lambda _checked=False, block=code: self._copy_code_text(block)
        )
        header.addWidget(copy_button)

        editor = _CodeBody()
        editor.set_code_html(highlight_code(code, language))

        self.code_blocks.append(code)
        self.code_copy_buttons.append(copy_button)
        self.code_bodies.append(editor)
        layout.addLayout(header)
        layout.addWidget(editor)
        self.content_layout.addWidget(container)

    def _fit_bubble_width(self) -> None:
        available = max(220, self.width() - 8)
        if self._width_policy() == "column":
            self.bubble.setFixedWidth(available)
            self.reply_actions.setFixedWidth(available)
            return
        ratio = 0.72 if self._message.role is MessageRole.USER else 0.84
        if self._message.role in {MessageRole.SYSTEM, MessageRole.TOOL}:
            ratio = 0.76
        maximum = max(180, int(available * ratio))
        metrics = QFontMetrics(self.font())
        longest_line = max(self.body_text.splitlines() or [""], key=len)
        body_width = metrics.horizontalAdvance(longest_line) + 48
        header_width = (
            metrics.horizontalAdvance(self.role_label.text())
            + metrics.horizontalAdvance(self.status_label.text())
            + 68
        )
        desired = max(body_width, header_width)
        self.bubble.setFixedWidth(max(150, min(maximum, desired)))
        self.reply_actions.setFixedWidth(self.bubble.width())

    @staticmethod
    def _presentation_text(message: MessageRecord) -> tuple[str, str]:
        if message.role is MessageRole.TOOL:
            name, separator, detail = message.content.partition(":")
            if separator and name.strip():
                return name.strip(), detail.strip() or "Working"
            return "Activity", message.content
        return {
            MessageRole.USER: ("You", message.content),
            MessageRole.ASSISTANT: ("Zara", message.content),
            MessageRole.SYSTEM: ("System", message.content),
        }[message.role]

    @staticmethod
    def _status_text(role: MessageRole, status: MessageStatus) -> str:
        if role is MessageRole.TOOL:
            return {
                MessageStatus.PENDING: "Waiting",
                MessageStatus.STREAMING: "Running",
                MessageStatus.COMPLETE: "Done",
                MessageStatus.ERROR: "Failed",
                MessageStatus.CANCELLED: "Cancelled",
            }[status]
        return {
            MessageStatus.PENDING: "Pending",
            MessageStatus.STREAMING: "Generating...",
            MessageStatus.COMPLETE: "",
            MessageStatus.ERROR: "Error",
            MessageStatus.CANCELLED: "Cancelled",
        }[status]


__all__ = [
    "AttachmentBar",
    "BottomPinScroller",
    "ChatComposer",
    "ChipFlowLayout",
    "ComposerActionButton",
    "MessageWidget",
    "SteeringQueueBar",
]
