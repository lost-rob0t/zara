"""Native Qt widgets used by Zara's full conversation surface."""

from __future__ import annotations

import math
import re
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Optional

from PySide6.QtCore import QObject, QPoint, QSize, QRect, Qt, QTimer, Signal
from PySide6.QtGui import QFontDatabase, QFontMetrics, QKeyEvent, QResizeEvent
from PySide6.QtWidgets import (
    QApplication,
    QFileDialog,
    QFrame,
    QHBoxLayout,
    QLabel,
    QLayout,
    QListWidget,
    QListWidgetItem,
    QMenu,
    QPlainTextEdit,
    QPushButton,
    QScrollArea,
    QSizePolicy,
    QStyle,
    QTextBrowser,
    QVBoxLayout,
    QWidget,
)

from zara.desktop.attachments import MAX_ATTACHMENT_BYTES, MAX_ATTACHMENT_FILES, compose_turn_text
from zara.desktop.conversation import (
    ApprovalRequest,
    MessageRecord,
    MessageRole,
    MessageStatus,
    SteeringEntry,
)
from zara.desktop.file_access import FILE_ACCESS_MODE_ITEMS
from zara.desktop.icons import icon, make_icon_button
from zara.desktop.org_markup import detect_markup, highlight_code, highlight_diff, org_to_html, split_org_blocks
from zara.desktop.permissions import APPROVAL_POLICY_DESCRIPTIONS, APPROVAL_POLICY_ITEMS
from zara.desktop.theme import refresh_dynamic_style
from zara.agent.context import ContextUsageSnapshot

_FENCE_RE = re.compile(r"```([^\n`]*)\n(.*?)```", re.DOTALL)

BASH_TOOL_NAMES = frozenset({"bash"})
THOUGHT_TOOL_NAMES = frozenset({"thought"})
# Subagent runs (#647): the runtime publishes their lifecycle on the generic
# tool-event family with tool_name "subagent"; rows carry content
# "subagent: <status-or-result>".
SUBAGENT_TOOL_NAMES = frozenset({"subagent"})
_THOUGHT_CLOCK_INTERVAL_MS = 1000


def _record_name(record) -> str:
    return record.content.partition(":")[0].strip().lower()


def is_thought_record(record) -> bool:
    """A reasoning segment row (#471): the "Thought: " activity carrier."""
    return record.role is MessageRole.TOOL and _record_name(record) in THOUGHT_TOOL_NAMES


def is_subagent_record(record) -> bool:
    """One subagent run row (#647): the "subagent: " activity carrier."""
    return record.role is MessageRole.TOOL and _record_name(record) in SUBAGENT_TOOL_NAMES


_SUBAGENT_STATUS_WORDS = {
    MessageStatus.PENDING: "queued",
    MessageStatus.STREAMING: "running",
    MessageStatus.COMPLETE: "completed",
    MessageStatus.ERROR: "failed",
    MessageStatus.CANCELLED: "cancelled",
}


def subagent_status_text(status: MessageStatus) -> str:
    """The lifecycle word for one subagent run row (shared UI vocabulary)."""
    return _SUBAGENT_STATUS_WORDS[status]


def subagent_child_call_counts(messages) -> dict[str, int]:
    """Map each subagent run row id to its child tool-call count.

    Child turns run under their own coordinator turn ids with no
    conversation binding (#647), so their tool rows carry turn ids no
    user/assistant leg claims. Each child row attributes to the nearest
    preceding subagent row, which is exact for sequential spawns (the
    bounded default flow); concurrent spawns keep every row visible and
    truthful even if the nesting attribution is approximate.
    """
    chat_turn_ids = {
        message.turn_id
        for message in messages
        if message.role in _CHAT_ROLES and message.turn_id
    }
    counts: dict[str, int] = {}
    current: Optional[str] = None
    for message in messages:
        if message.role is not MessageRole.TOOL:
            continue
        if is_subagent_record(message):
            current = message.id
            counts[current] = counts.get(current, 0)
        elif (
            current is not None
            and message.turn_id
            and message.turn_id not in chat_turn_ids
        ):
            counts[current] += 1
    return counts


@dataclass(frozen=True)
class TurnActivityCounts:
    """One transcript gap's live activity tally."""

    commands: int = 0
    thoughts: int = 0
    tool_calls: int = 0
    subagents: int = 0


def turn_activity_counts(records) -> TurnActivityCounts:
    """Count a gap's intermediate steps for its summary row.

    Commands counts ``bash`` invocations only; thoughts count reasoning
    segments (#471); subagents count bounded subagent runs (#647); tool
    calls counts every other tool invocation.
    """
    commands = 0
    thoughts = 0
    tool_calls = 0
    subagents = 0
    for record in records:
        if record.role is not MessageRole.TOOL:
            continue
        name = _record_name(record)
        if name in THOUGHT_TOOL_NAMES:
            thoughts += 1
        elif name in BASH_TOOL_NAMES:
            commands += 1
        elif name in SUBAGENT_TOOL_NAMES:
            subagents += 1
        else:
            tool_calls += 1
    return TurnActivityCounts(
        commands=commands, thoughts=thoughts, tool_calls=tool_calls, subagents=subagents
    )


def activity_summary_label(counts: TurnActivityCounts) -> str:
    """Render counts as one inline summary, omitting zero segments."""
    segments = []
    for value, singular, plural in (
        (counts.commands, "command", "commands"),
        (counts.thoughts, "thought", "thoughts"),
        (counts.tool_calls, "tool call", "tool calls"),
        (counts.subagents, "subagent", "subagents"),
    ):
        if value:
            segments.append(f"{value} {singular if value == 1 else plural}")
    return ", ".join(segments) or "Activity"


_BARE_TOOL_STATUS_TEXTS = frozenset(
    {"queued", "running", "waiting for approval", "completed", "failed", "cancelled"}
)


class ContextMeter(QLabel):
    """Prompt-area context usage meter.

    One bounded snapshot from the runtime, rendered as a percentage with the
    absolute numbers in the tooltip and accessible name. Right-click toggles
    the runtime-owned auto-compaction switch. Backends without a token-counted
    compaction target render a disabled, honestly labeled meter instead of a
    guess.
    """

    auto_compact_toggled = Signal()

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraContextMeter")
        self.setAlignment(Qt.AlignmentFlag.AlignCenter)
        self.setMinimumWidth(46)
        self.setFocusPolicy(Qt.FocusPolicy.NoFocus)
        self._usage: Optional[ContextUsageSnapshot] = None
        self._render(None)

    def set_usage(self, usage: Optional[ContextUsageSnapshot]) -> None:
        if usage == self._usage:
            return
        self._usage = usage
        self._render(usage)

    def mousePressEvent(self, event) -> None:  # noqa: N802 - Qt API
        if event.button() == Qt.MouseButton.RightButton and self.isEnabled():
            self.auto_compact_toggled.emit()
            event.accept()
            return
        super().mousePressEvent(event)

    def _render(self, usage: Optional[ContextUsageSnapshot]) -> None:
        supported = usage is not None and usage.compaction_supported
        if not supported:
            self.setText("–")
            self.setEnabled(False)
            self.setToolTip(
                "Context usage is not tracked on this projection runtime; "
                "compaction is unavailable."
            )
            self.setAccessibleName("Context usage unavailable")
            self.setAccessibleDescription(
                "This runtime keeps a bounded projection without a token budget, "
                "so compaction is disabled."
            )
            self.setProperty("autoCompact", False)
            refresh_dynamic_style(self)
            return
        percent = round(usage.used_tokens * 100 / usage.budget_tokens)
        state = "on" if usage.auto_compact else "off"
        threshold = round(usage.auto_compact_threshold * 100)
        summary = (
            f"Context: {usage.used_tokens:,} of {usage.budget_tokens:,} tokens "
            f"({percent}%). Auto-compact {state}"
            + (f" at {threshold}% of the budget" if usage.auto_compact else "")
            + ". Right-click to toggle auto-compaction."
        )
        self.setText(f"{percent}%")
        self.setEnabled(True)
        self.setToolTip(summary)
        self.setAccessibleName(f"Context {percent} percent used")
        self.setAccessibleDescription(summary)
        self.setProperty("autoCompact", usage.auto_compact)
        refresh_dynamic_style(self)


def _active_theme_key() -> str:
    """Current desktop theme key from the app property, defaulting to outrun."""

    app = QApplication.instance()
    value = app.property("zaraTheme") if app is not None else None
    return str(value) if value else "outrun"


class _MessageBody(QTextBrowser):
    """Rich message text that never scrolls and never clips.

    The body always grows to its document height: scrollbars are removed
    entirely and the fixed height tracks the document, so long messages
    overflow the conversation viewport (which scrolls vertically) instead
    of being cut off behind an inner scrollbar.
    """

    def __init__(self) -> None:
        super().__init__()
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
        if viewport_width > 0 and self.document().textWidth() != viewport_width:
            self.document().setTextWidth(viewport_width)
        target = math.ceil(self.document().size().height()) + self.frameWidth() * 2 + 4
        self.setFixedHeight(max(32, target))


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
        if viewport_width > 0 and self.document().textWidth() != viewport_width:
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


class SlashCommandMenu(QFrame):
    """Registry-driven command menu shown above the composer (#652).

    The menu reads the same Prolog command registry the runtime resolves
    against: user-config commands appear with zero UI changes. It lives in
    the layout directly above the composer shell, so it grows and shrinks
    with the filtered list without ever covering the transcript anchor.
    """

    command_chosen = Signal(object)

    _ROW_HEIGHT = 30
    _MENU_PADDING = 10
    _MAX_VISIBLE_ROWS = 8

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraSlashMenu")
        self._commands: list = []
        self._filtered: list = []
        self._active = 0
        self.dismissed_callback: Optional[Callable[[], None]] = None
        layout = QVBoxLayout(self)
        layout.setContentsMargins(4, 4, 4, 4)
        self._list = QListWidget(self)
        self._list.setObjectName("zaraSlashMenuList")
        self._list.setFrameShape(QFrame.Shape.NoFrame)
        self._list.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        self._list.itemClicked.connect(self._on_item_clicked)
        layout.addWidget(self._list)
        self.hide()

    def set_commands(self, commands) -> None:
        """Replace the registry projection and re-apply the live filter."""

        self._commands = list(commands)
        self._refilter()

    def open_for(self, composer_text: str) -> bool:
        """Open with the filter implied by one composer query; False closes."""

        prefix = composer_text[1:] if composer_text.startswith("/") else None
        if prefix is None or any(character.isspace() for character in prefix):
            self.dismiss()
            return False
        self._filter_prefix = prefix.strip().lower()
        self._refilter()
        if not self._filtered:
            self.hide()
            return False
        self.show()
        return True

    def dismiss(self) -> None:
        self.hide()
        self._list.clear()
        callback = self.dismissed_callback
        if callback is not None:
            callback()

    def is_open(self) -> bool:
        return self.isVisible()

    def row_count(self) -> int:
        return self._list.count()

    def command_name(self, row: int) -> str:
        item = self._list.item(row)
        return str(item.data(Qt.ItemDataRole.UserRole)) if item is not None else ""

    def command_description(self, row: int) -> str:
        item = self._list.item(row)
        if item is None:
            return ""
        command = item.data(Qt.ItemDataRole.UserRole + 1)
        return str(getattr(command, "description", ""))

    def active_command(self):
        if not self._filtered:
            return None
        index = min(max(self._active, 0), len(self._filtered) - 1)
        return self._filtered[index]

    def completion_text(self, command) -> str:
        return f"/{getattr(command, 'name', '')}"

    def move_selection(self, delta: int) -> None:
        if not self._filtered:
            return
        count = len(self._filtered)
        self._active = (self._active + delta) % count
        self._list.setCurrentRow(self._active)

    def choose_active(self) -> None:
        command = self.active_command()
        if command is None:
            return
        self.command_chosen.emit(command)

    def _on_item_clicked(self, item) -> None:
        name = str(item.data(Qt.ItemDataRole.UserRole))
        for index, command in enumerate(self._filtered):
            if getattr(command, "name", "") == name:
                self._active = index
                break
        self.choose_active()

    def _refilter(self) -> None:
        prefix = getattr(self, "_filter_prefix", "")
        self._filtered = [
            command
            for command in self._commands
            if not prefix
            or command.name.lower().startswith(prefix)
            or prefix in getattr(command, "description", "").lower()
        ]
        self._filtered.sort(key=lambda command: str(command.name))
        self._active = 0
        self._list.clear()
        for command in self._filtered:
            kind = getattr(command, "kind", "")
            label = f"/{command.name} — {getattr(command, 'description', '')} ({kind})"
            item = QListWidgetItem(label)
            item.setData(Qt.ItemDataRole.UserRole, str(command.name))
            item.setData(Qt.ItemDataRole.UserRole + 1, command)
            self._list.addItem(item)
        if self._filtered:
            self._list.setCurrentRow(0)
        visible = min(len(self._filtered), self._MAX_VISIBLE_ROWS)
        height = visible * self._ROW_HEIGHT + self._MENU_PADDING * 2
        self.setFixedHeight(max(height, self._MENU_PADDING * 2))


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
        self.slash_menu: Optional["SlashCommandMenu"] = None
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
        menu = self.slash_menu
        if menu is not None and menu.is_open():
            if event.key() in {Qt.Key.Key_Return, Qt.Key.Key_Enter}:
                active = menu.active_command()
                typed = self.toPlainText()
                if active is not None and typed == menu.completion_text(active):
                    menu.dismiss()
                    self.submit_requested.emit()
                else:
                    menu.choose_active()
                event.accept()
                return
            if event.key() == Qt.Key.Key_Up:
                menu.move_selection(-1)
                event.accept()
                return
            if event.key() == Qt.Key.Key_Down:
                menu.move_selection(1)
                event.accept()
                return
            if event.key() == Qt.Key.Key_Escape:
                menu.dismiss()
                event.accept()
                return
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
    send_now_requested = Signal(str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraSteeringQueue")
        self._entries: tuple[SteeringEntry, ...] = ()
        self._remove_buttons: dict[str, QPushButton] = {}
        self._send_buttons: dict[str, QPushButton] = {}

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

    def send_button(self, entry_id: str) -> QPushButton:
        return self._send_buttons[entry_id]

    def set_entries(self, entries: tuple[SteeringEntry, ...]) -> None:
        if entries == self._entries:
            return
        self._entries = tuple(entries)
        for button in self._remove_buttons.values():
            button.deleteLater()
        for button in self._send_buttons.values():
            button.deleteLater()
        self._remove_buttons.clear()
        self._send_buttons.clear()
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
            send_now = QPushButton("➤")
            send_now.setObjectName("zaraSteeringSendNow")
            send_now.setAccessibleName(f"Send now queued message {entry.text}")
            send_now.setToolTip("Send this queued message now")
            send_now.clicked.connect(
                lambda _checked=False, entry_id=entry.id: self.send_now_requested.emit(entry_id)
            )
            self._send_buttons[entry.id] = send_now
            row_layout.addWidget(send_now)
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


class ApprovalBar(QFrame):
    """Pending runtime approvals as a compact card beside the prompt.

    The bar lives in the composer row, right of the attach button, so the
    decision sits where the operator's hands already are. Each request
    renders one row: a shield glyph, the tool name in mono, the prompt on
    its own line, an expandable on-demand inputs section, and the three
    operator decisions (allow once, always allow, deny). The bar hides
    itself while nothing is pending so the composer keeps its space.
    """

    approval_decided = Signal(str, str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraApprovalBar")
        self._requests: tuple[ApprovalRequest, ...] = ()
        self._rows: dict[str, QWidget] = {}
        self._glyph_labels: dict[str, QLabel] = {}
        self._tool_labels: dict[str, QLabel] = {}
        self._prompt_labels: dict[str, QLabel] = {}
        self._allow_buttons: dict[str, QPushButton] = {}
        self._always_buttons: dict[str, QPushButton] = {}
        self._deny_buttons: dict[str, QPushButton] = {}
        self._expand_buttons: dict[str, QPushButton] = {}
        self._inputs_bodies: dict[str, QLabel] = {}
        self._inputs: dict[str, str] = {}
        self._expanded: dict[str, bool] = {}

        self.rows_host = QWidget(self)
        self.rows_layout = QVBoxLayout(self.rows_host)
        self.rows_layout.setContentsMargins(0, 0, 0, 0)
        self.rows_layout.setSpacing(4)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(10, 8, 10, 8)
        layout.setSpacing(4)
        layout.addWidget(self.rows_host)
        self._sync_visibility()

    def allow_button(self, tool_run_id: str) -> QPushButton:
        return self._allow_buttons[tool_run_id]

    def always_button(self, tool_run_id: str) -> QPushButton:
        return self._always_buttons[tool_run_id]

    def deny_button(self, tool_run_id: str) -> QPushButton:
        return self._deny_buttons[tool_run_id]

    def expand_button(self, tool_run_id: str) -> QPushButton:
        return self._expand_buttons[tool_run_id]

    def tool_label(self, tool_run_id: str) -> QLabel:
        return self._tool_labels[tool_run_id]

    def prompt_label(self, tool_run_id: str) -> QLabel:
        return self._prompt_labels[tool_run_id]

    def glyph_label(self, tool_run_id: str) -> QLabel:
        return self._glyph_labels[tool_run_id]

    def inputs_visible(self, tool_run_id: str) -> bool:
        body = self._inputs_bodies.get(tool_run_id)
        return body is not None and body.isVisible()

    def inputs_text(self, tool_run_id: str) -> str:
        return self._inputs.get(tool_run_id, "")

    def set_inputs(self, tool_run_id: str, inputs: str) -> None:
        self._inputs[tool_run_id] = inputs
        body = self._inputs_bodies.get(tool_run_id)
        if body is not None:
            body.setText(inputs or "No inputs recorded")
        if self._expanded.get(tool_run_id):
            self._sync_visibility()

    def set_requests(self, requests, *, force: bool = False) -> None:
        requests = tuple(requests)
        if requests == self._requests and not force:
            return
        self._requests = requests
        for button in self._allow_buttons.values():
            button.deleteLater()
        for button in self._always_buttons.values():
            button.deleteLater()
        for button in self._deny_buttons.values():
            button.deleteLater()
        for button in self._expand_buttons.values():
            button.deleteLater()
        for label in self._inputs_bodies.values():
            label.deleteLater()
        for label in self._tool_labels.values():
            label.deleteLater()
        for label in self._prompt_labels.values():
            label.deleteLater()
        for label in self._glyph_labels.values():
            label.deleteLater()
        for row in self._rows.values():
            row.deleteLater()
        self._rows.clear()
        self._glyph_labels.clear()
        self._tool_labels.clear()
        self._prompt_labels.clear()
        self._allow_buttons.clear()
        self._always_buttons.clear()
        self._deny_buttons.clear()
        self._expand_buttons.clear()
        self._inputs_bodies.clear()
        for request in self._requests:
            self._build_row(request)
        self._sync_visibility()

    def _build_row(self, request: ApprovalRequest) -> None:
        row = QWidget(self.rows_host)
        row_layout = QVBoxLayout(row)
        row_layout.setContentsMargins(0, 0, 0, 0)
        row_layout.setSpacing(3)
        top = QHBoxLayout()
        top.setContentsMargins(0, 0, 0, 0)
        top.setSpacing(6)

        glyph = QLabel()
        glyph.setObjectName("zaraApprovalGlyph")
        glyph.setPixmap(icon("shield-check", "active").pixmap(QSize(15, 15)))
        glyph.setToolTip("Zara needs your approval to run this tool")
        top.addWidget(glyph, 0, Qt.AlignmentFlag.AlignVCenter)
        self._glyph_labels[request.tool_run_id] = glyph

        tool = QLabel(request.tool_name)
        tool.setObjectName("zaraApprovalTool")
        top.addWidget(tool, 0, Qt.AlignmentFlag.AlignVCenter)
        self._tool_labels[request.tool_run_id] = tool

        top.addStretch(1)

        expand = QPushButton()
        expand.setObjectName("zaraApprovalExpand")
        expand.setAccessibleName(f"Show tool inputs for {request.tool_name}")
        expand.setToolTip("Show the inputs this tool would run with")
        make_icon_button(expand, "chevron-down")
        expand.clicked.connect(
            lambda _checked=False, run_id=request.tool_run_id: self._toggle_expand(run_id)
        )
        self._expand_buttons[request.tool_run_id] = expand
        top.addWidget(expand)

        allow = QPushButton("Allow once")
        allow.setObjectName("zaraApprovalAllow")
        allow.setAccessibleName(f"Allow once {request.tool_name}")
        allow.setToolTip("Run this tool one time")
        allow.clicked.connect(
            lambda _checked=False, run_id=request.tool_run_id: self._decide(run_id, "once")
        )
        self._allow_buttons[request.tool_run_id] = allow
        top.addWidget(allow)

        always = QPushButton("Always allow")
        always.setObjectName("zaraApprovalAlways")
        always.setAccessibleName(f"Always allow {request.tool_name}")
        always.setToolTip(
            f"Run {request.tool_name} without asking again in this chat"
        )
        always.clicked.connect(
            lambda _checked=False, run_id=request.tool_run_id: self._decide(run_id, "always")
        )
        self._always_buttons[request.tool_run_id] = always
        top.addWidget(always)

        deny = QPushButton("Deny")
        deny.setObjectName("zaraApprovalDeny")
        deny.setAccessibleName(f"Deny {request.tool_name}")
        deny.setToolTip(f"Refuse to run {request.tool_name}")
        deny.clicked.connect(
            lambda _checked=False, run_id=request.tool_run_id: self._decide(run_id, "reject")
        )
        self._deny_buttons[request.tool_run_id] = deny
        top.addWidget(deny)

        prompt_text = request.prompt or "Approve this tool?"
        prompt = QLabel(prompt_text)
        prompt.setObjectName("zaraApprovalPrompt")
        metrics = QFontMetrics(prompt.font())
        prompt.setText(metrics.elidedText(prompt_text, Qt.TextElideMode.ElideRight, 300))
        prompt.setToolTip(prompt_text)
        self._prompt_labels[request.tool_run_id] = prompt

        body = QLabel()
        body.setObjectName("zaraApprovalInputs")
        body.setWordWrap(True)
        body.setText(self._inputs.get(request.tool_run_id, "Inputs not fetched yet"))
        body.hide()
        self._inputs_bodies[request.tool_run_id] = body

        detail = QWidget(row)
        detail_layout = QVBoxLayout(detail)
        detail_layout.setContentsMargins(21, 0, 0, 0)
        detail_layout.setSpacing(2)
        detail_layout.addWidget(prompt)
        detail_layout.addWidget(body)

        row_layout.addLayout(top)
        row_layout.addWidget(detail)
        self._rows[request.tool_run_id] = row
        self.rows_layout.addWidget(row)
        refresh_dynamic_style(body)

    def _decide(self, tool_run_id: str, decision: str) -> None:
        allow = self._allow_buttons.get(tool_run_id)
        always = self._always_buttons.get(tool_run_id)
        deny = self._deny_buttons.get(tool_run_id)
        if allow is not None:
            allow.setEnabled(False)
        if always is not None:
            always.setEnabled(False)
        if deny is not None:
            deny.setEnabled(False)
        self.approval_decided.emit(tool_run_id, decision)

    def _toggle_expand(self, tool_run_id: str) -> None:
        expanded = not self._expanded.get(tool_run_id)
        self._expanded[tool_run_id] = expanded
        body = self._inputs_bodies.get(tool_run_id)
        button = self._expand_buttons.get(tool_run_id)
        if body is not None:
            body.setVisible(expanded)
        if button is not None:
            make_icon_button(button, "chevron-up" if expanded else "chevron-down")
            button.setAccessibleName(
                "Hide tool inputs" if expanded else "Show tool inputs"
            )

    def _sync_visibility(self) -> None:
        for tool_run_id, expanded in self._expanded.items():
            body = self._inputs_bodies.get(tool_run_id)
            if body is not None:
                body.setVisible(expanded)
        if self._requests:
            self.setVisible(True)
        else:
            self.setVisible(False)


class PermissionMenu(QMenu):
    """The permission chip's menu; right-pressing an always-allowed tool row revokes it.

    Left clicks keep the normal menu semantics; a right press over a revocable
    row (rows carry their tool name in action data) closes the chip menu and
    pops up the per-tool row menu offering the revoke action.
    """

    def __init__(self, chip: PermissionMenuButton) -> None:
        super().__init__(chip)
        self._chip = chip

    def mousePressEvent(self, event) -> None:  # noqa: N802 - Qt API
        if event.button() == Qt.MouseButton.RightButton:
            action = self.actionAt(event.position().toPoint())
            tool_name = action.data() if action is not None else None
            if tool_name:
                self.close()
                self._chip.open_row_menu(tool_name, event.globalPosition().toPoint())
                event.accept()
                return
        super().mousePressEvent(event)


class PermissionMenuButton(QPushButton):
    """Lock+person chip opening the per-chat permission scopes.

    The menu carries two scoped sections: the per-chat approval policy
    (Ask / Allow all) and the per-chat file access mode. Both bind to the
    conversation the chip currently belongs to; switching chats re-syncs
    the checks.
    """

    approval_policy_selected = Signal(str)
    file_mode_selected = Signal(str)
    tool_revoke_requested = Signal(str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraPermissionChip")
        self.setIconSize(QSize(17, 17))
        self.setIcon(icon("permissions"))
        self._approval_policy = "ask"
        self._file_mode: Optional[str] = None
        self._allowed_count = 0
        self._allowed_tools: tuple[str, ...] = ()
        self._row_menu: Optional[QMenu] = None
        self._sync_chip()

    def build_menu(self) -> QMenu:
        menu = PermissionMenu(self)
        approvals_header = menu.addAction("Approvals for this chat")
        approvals_header.setEnabled(False)
        for policy, label in APPROVAL_POLICY_ITEMS:
            action = menu.addAction(f"{label} — {APPROVAL_POLICY_DESCRIPTIONS[policy]}")
            action.setCheckable(True)
            action.setChecked(policy == self._approval_policy)
            action.triggered.connect(
                lambda _checked=False, value=policy: self.approval_policy_selected.emit(value)
            )
        if self._file_mode is not None:
            menu.addSeparator()
            files_header = menu.addAction("File access for this chat")
            files_header.setEnabled(False)
            for mode, label in FILE_ACCESS_MODE_ITEMS:
                action = menu.addAction(label)
                action.setCheckable(True)
                action.setChecked(mode == self._file_mode)
                action.triggered.connect(
                    lambda _checked=False, value=mode: self.file_mode_selected.emit(value)
                )
        if self._allowed_tools:
            menu.addSeparator()
            tools_header = menu.addAction(
                "Always allowed in this chat — right-click a tool to revoke"
            )
            tools_header.setEnabled(False)
            for tool_name in self._allowed_tools:
                row = menu.addAction(tool_name)
                row.setData(tool_name)
                row.setToolTip("Right-click to revoke the always-allow")
        return menu

    def build_row_menu(self, tool_name: str) -> QMenu:
        row_menu = QMenu(self)
        revoke = row_menu.addAction("Revoke always-allow")
        revoke.setToolTip(f"Revoke the always-allow for {tool_name}")
        revoke.triggered.connect(
            lambda _checked=False, name=tool_name: self.tool_revoke_requested.emit(name)
        )
        return row_menu

    def open_row_menu(self, tool_name: str, global_pos) -> None:
        if self._row_menu is not None:
            self._row_menu.deleteLater()
        self._row_menu = self.build_row_menu(tool_name)
        self._row_menu.popup(global_pos)

    def row_menu(self) -> Optional[QMenu]:
        return self._row_menu

    def mousePressEvent(self, event) -> None:  # noqa: N802 - Qt API
        menu = self.build_menu()
        menu.exec(self.mapToGlobal(QPoint(0, self.height())))
        super().mousePressEvent(event)

    def set_scopes(
        self,
        *,
        approval_policy: str,
        file_mode: Optional[str],
        allowed_count: int,
        allowed_tools: tuple[str, ...] = (),
    ) -> None:
        self._approval_policy = approval_policy
        self._file_mode = file_mode
        self._allowed_count = allowed_count
        self._allowed_tools = tuple(allowed_tools)
        self._sync_chip()

    def _sync_chip(self) -> None:
        policy_label = dict(APPROVAL_POLICY_ITEMS).get(
            self._approval_policy, self._approval_policy
        )
        if self._allowed_count:
            summary = (
                f"Permissions: {policy_label} — "
                f"{self._allowed_count} tool(s) always allowed"
            )
        else:
            summary = f"Permissions: {policy_label}"
        if self._file_mode is not None:
            file_label = dict(FILE_ACCESS_MODE_ITEMS).get(self._file_mode)
            if file_label:
                summary += f" — files: {file_label}"
        self.setToolTip(summary)
        self.setAccessibleName(summary)
        refresh_dynamic_style(self)


PROVIDER_LABELS = {
    "anthropic": "Anthropic",
    "openai": "OpenAI",
    "openrouter": "OpenRouter",
    "ollama": "Ollama",
}


class ProviderMenuButton(QPushButton):
    """Provider/model gadget opening the session provider picker.

    The menu carries one section per supported provider; each model is a
    checkable action and the active provider/model is marked. Selection
    emits (provider, model) where an empty model string means the
    provider's default.
    """

    provider_selected = Signal(str, str)

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraProviderGadget")
        self.setIconSize(QSize(17, 17))
        self.setIcon(icon("provider"))
        self.refresh_hook = None
        self._providers: tuple = ()
        self._active_provider: Optional[str] = None
        self._active_model: Optional[str] = None
        self._sync_chip()

    def set_catalog(
        self,
        providers,
        *,
        active_provider: Optional[str],
        active_model: Optional[str],
    ) -> None:
        self._providers = tuple(providers)
        self._active_provider = active_provider
        self._active_model = active_model
        self._sync_chip()

    def build_menu(self) -> QMenu:
        menu = QMenu(self)
        header = menu.addAction("Model for this session")
        header.setEnabled(False)
        if not self._providers:
            unavailable = menu.addAction("Provider catalog unavailable")
            unavailable.setEnabled(False)
            return menu
        for entry in self._providers:
            provider_id = entry.id
            section = menu.addAction(
                f"{PROVIDER_LABELS.get(provider_id, provider_id)}"
                + (" — needs API key" if entry.requires_key else "")
            )
            section.setEnabled(False)
            default_action = menu.addAction(f"{PROVIDER_LABELS.get(provider_id, provider_id)} default")
            default_action.setCheckable(True)
            default_action.setChecked(
                provider_id == self._active_provider
                and (self._active_model in (None, ""))
            )
            default_action.triggered.connect(
                lambda _checked=False, value=provider_id: self.provider_selected.emit(value, "")
            )
            for model in entry.models:
                action = menu.addAction(model)
                action.setCheckable(True)
                action.setChecked(
                    provider_id == self._active_provider and model == self._active_model
                )
                action.triggered.connect(
                    lambda _checked=False, value=provider_id, choice=model: (
                        self.provider_selected.emit(value, choice)
                    )
                )
        return menu

    def mousePressEvent(self, event) -> None:  # noqa: N802 - Qt API
        hook = self.refresh_hook
        if callable(hook):
            hook()
        menu = self.build_menu()
        menu.exec(self.mapToGlobal(QPoint(0, self.height())))
        super().mousePressEvent(event)

    def _sync_chip(self) -> None:
        if not self._providers:
            summary = "Model: provider catalog unavailable"
        else:
            model = self._active_model or "default"
            summary = f"Model: {self._active_provider or '?'}/{model}"
        self.setToolTip(summary)
        self.setAccessibleName(summary)
        refresh_dynamic_style(self)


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


class _BubbleFrame(QFrame):
    """Bubble frame whose preferred width carries the fitted bubble width.

    The layout hint holds the desired width so the bubble packs at its
    heuristic target when space allows; the minimum hint stays small and
    the maximum width is capped, so the message row can always shrink
    back below the hint. A hard minimum (``setFixedWidth``) wedges the
    conversation viewport instead: the container could never shrink below
    the widest bubble ever fitted, so resize events stopped firing and
    wide messages stayed clipped after the window narrowed.
    """

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self._preferred_width = 0

    def set_preferred_width(self, width: int) -> None:
        if width == self._preferred_width:
            return
        self._preferred_width = width
        self.updateGeometry()

    def sizeHint(self) -> QSize:  # noqa: N802 - Qt API
        hint = super().sizeHint()
        if self._preferred_width > 0:
            hint.setWidth(self._preferred_width)
        return hint

    def minimumSizeHint(self) -> QSize:  # noqa: N802 - Qt API
        hint = super().minimumSizeHint()
        hint.setWidth(0)
        return hint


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
        self._rendered_status: Optional[MessageStatus] = None
        self._rendered_error: Optional[str] = None
        self._child_call_count = 0
        self._expanded = False
        self._content_available = True
        self._stream_render_timer: Optional[QTimer] = None
        self._thought_clock: Optional[QTimer] = None
        self._thought_started_monotonic: Optional[float] = None
        self.code_copy_buttons: list[QPushButton] = []
        self.code_blocks: list[str] = []
        self.code_languages: list[str] = []
        self.code_bodies: list[_CodeBody] = []
        self.diff_blocks: list[str] = []
        self.diff_bodies: list[_CodeBody] = []
        self.body_text = ""

        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)

        self.bubble = _BubbleFrame()
        self.bubble.setObjectName("zaraMessageBubble")
        self.bubble.setFrameShape(QFrame.Shape.NoFrame)
        self.bubble.setSizePolicy(QSizePolicy.Policy.Preferred, QSizePolicy.Policy.Fixed)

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
        self.fork_button.setAccessibleName("Fork conversation")
        self.fork_button.setToolTip("Fork conversation")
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
        # Status and error are tracked separately: a completion is often a
        # status-only transition on the same mutated record (a thought card
        # freezing its clock), which must still refresh the chrome.
        signature = (
            message.role,
            message.content,
            message.tool_inputs,
            message.tool_diff,
            self._child_call_count,
        )
        content_unchanged = signature == self._rendered_signature
        visible_unchanged = (
            content_unchanged
            and message.status is self._rendered_status
            and message.error == self._rendered_error
        )
        self._message = message
        if visible_unchanged:
            return
        self._rendered_signature = signature
        self._rendered_status = message.status
        self._rendered_error = message.error
        policy = self._width_policy()
        self.setProperty("messageRole", message.role.value)
        message_kind = "activity" if message.role is MessageRole.TOOL else "chat"
        self.setProperty("messageKind", message_kind)
        self.bubble.setProperty("messageRole", message.role.value)
        self.bubble.setProperty("messageKind", message_kind)
        self.bubble.setProperty("bubblePolicy", policy)
        self.status_label.setProperty("messageStatus", message.status.value)
        role_text, body_text = self._presentation_text(message)
        if is_subagent_record(message):
            body_text = self._subagent_segment_text(message, body_text)
        self.body_text = body_text
        self.role_label.setText(role_text)
        if is_thought_record(message):
            self._sync_thought_header(message)
        else:
            self._stop_thought_clock()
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
            streaming_body = message.status is MessageStatus.STREAMING and (
                message.role is MessageRole.ASSISTANT or is_thought_record(message)
            )
            if streaming_body:
                self._schedule_stream_render()
            else:
                self._cancel_stream_render()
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

    def set_child_call_count(self, count: int) -> None:
        """Publish one subagent run's child tool-call tally (#647)."""
        count = max(0, int(count))
        if count == self._child_call_count:
            return
        self._child_call_count = count
        if self._message is not None and is_subagent_record(self._message):
            self._rendered_signature = None
            self.set_message(self._message)

    def _schedule_stream_render(self) -> None:
        """Coalesce streaming body re-renders into one pass per event batch.

        Token deltas arrive in drain bursts (the bridge polls at 16ms and
        emits each batch in one event-loop pass), so a zero-interval
        single-shot collapses each burst to one markdown rebuild instead
        of one rebuild per token (issue #649).
        """
        if self._stream_render_timer is None:
            timer = QTimer(self)
            timer.setSingleShot(True)
            timer.timeout.connect(self._render_stream_body)
            self._stream_render_timer = timer
        self._stream_render_timer.start(0)

    def _cancel_stream_render(self) -> None:
        if self._stream_render_timer is not None:
            self._stream_render_timer.stop()

    def _sync_thought_header(self, message: MessageRecord) -> None:
        """Live "Thought for Ns" header (#651): ticks while reasoning streams,
        freezes at the final duration, and drops the duration after reload
        (the elapsed clock is presentation state, not history)."""
        if message.status is MessageStatus.STREAMING:
            if self._thought_started_monotonic is None:
                self._thought_started_monotonic = time.monotonic()
            self._tick_thought_clock()
            self._ensure_thought_clock().start(_THOUGHT_CLOCK_INTERVAL_MS)
            return
        started = self._thought_started_monotonic
        self._stop_thought_clock()
        if started is not None:
            seconds = max(1, int(time.monotonic() - started))
            self.role_label.setText(f"Thought for {seconds}s")

    def _ensure_thought_clock(self) -> QTimer:
        if self._thought_clock is None:
            timer = QTimer(self)
            timer.setSingleShot(True)
            timer.timeout.connect(self._on_thought_clock_tick)
            self._thought_clock = timer
        return self._thought_clock

    def _on_thought_clock_tick(self) -> None:
        self._tick_thought_clock()
        message = self._message
        if (
            message is not None
            and message.status is MessageStatus.STREAMING
            and is_thought_record(message)
        ):
            self._ensure_thought_clock().start(_THOUGHT_CLOCK_INTERVAL_MS)

    def _tick_thought_clock(self) -> None:
        started = self._thought_started_monotonic
        if started is None:
            return
        seconds = max(1, int(time.monotonic() - started))
        self.role_label.setText(f"Thought for {seconds}s")

    def _stop_thought_clock(self) -> None:
        if self._thought_clock is not None:
            self._thought_clock.stop()

    def _render_stream_body(self) -> None:
        if self._message is not None:
            self._render_content(self._message, self.body_text)

    def mousePressEvent(self, event) -> None:  # noqa: N802 - Qt API
        if (
            self._message.role is MessageRole.TOOL
            and event.button() == Qt.MouseButton.LeftButton
        ):
            self.set_expanded(not self._expanded)
            event.accept()
            return
        super().mousePressEvent(event)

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

    def refresh_code_theme(self, theme_key: str) -> None:
        """Re-render every tracked code block with one theme's token colors."""

        for code, language, body in zip(
            self.code_blocks, self.code_languages, self.code_bodies
        ):
            body.set_code_html(highlight_code(code, language, theme_key))
        for diff_text, body in zip(self.diff_blocks, self.diff_bodies):
            body.set_code_html(highlight_diff(diff_text, theme_key))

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
        self.code_languages.clear()
        self.code_bodies.clear()
        self.diff_blocks.clear()
        self.diff_bodies.clear()

        if message.role is MessageRole.TOOL:
            if is_subagent_record(message):
                self._render_subagent_activity(message, content)
                return
            self._content_available = self._tool_content_available(message, content)
            if not self._content_available:
                return
            self._render_tool_activity(message, content)
            return

        self._content_available = True

        if message.role is MessageRole.ASSISTANT:
            self._render_reply_markup(content or "...")
            return

        text = _MessageBody()
        if message.role is MessageRole.USER:
            text.setPlainText(content)
        else:
            text.setMarkdown(content)
        self.content_layout.addWidget(text)

    @staticmethod
    def _tool_content_available(message: MessageRecord, content: str) -> bool:
        bare_status = content.lower() in _BARE_TOOL_STATUS_TEXTS
        if not bare_status:
            return True
        return bool(message.tool_inputs or message.tool_diff)

    def _subagent_segment_text(
        self, message: MessageRecord, detail: str
    ) -> str:
        """One inspectable subagent segment's text: status, tally, result."""
        parts = [f"Status: {subagent_status_text(message.status)}"]
        if self._child_call_count:
            noun = "call" if self._child_call_count == 1 else "calls"
            parts.append(f"{self._child_call_count} child {noun}")
        if detail and detail.lower() not in _BARE_TOOL_STATUS_TEXTS:
            parts.append(detail)
        return "\n".join(parts)

    def _render_subagent_activity(self, message: MessageRecord, content: str) -> None:
        """The inspectable subagent segment (#647).

        Status word, child tool-call tally, and the child's synthesized
        result inline — the segment is always available, so a running
        subagent is inspectable instead of hiding behind a bare status.
        """
        self._content_available = True
        self.content_layout.addWidget(
            self._section_label(f"Status: {subagent_status_text(message.status)}")
        )
        if self._child_call_count:
            noun = "call" if self._child_call_count == 1 else "calls"
            self.content_layout.addWidget(
                self._section_label(f"{self._child_call_count} child {noun}")
            )
        result = content.partition(":")[2].strip()
        if result and result.lower() not in _BARE_TOOL_STATUS_TEXTS:
            body = _MessageBody()
            body.setMarkdown(result)
            self.content_layout.addWidget(body)

    def _render_tool_activity(self, message: MessageRecord, content: str) -> None:
        if message.tool_inputs:
            self.content_layout.addWidget(self._section_label("Inputs"))
            inputs_body = _CodeBody()
            inputs_body.setObjectName("zaraToolInputs")
            inputs_body.setPlainText(message.tool_inputs)
            self.content_layout.addWidget(inputs_body)

        if content.lower() not in _BARE_TOOL_STATUS_TEXTS:
            if message.tool_inputs:
                self.content_layout.addWidget(self._section_label("Output"))
            text = _MessageBody()
            text.setMarkdown(content)
            self.content_layout.addWidget(text)

        if message.tool_diff:
            self.content_layout.addWidget(self._build_diff_block(message.tool_diff))

    @staticmethod
    def _section_label(title: str) -> QLabel:
        label = QLabel(title)
        label.setObjectName("zaraToolSection")
        return label

    def _build_diff_block(self, diff_text: str) -> QFrame:
        container = QFrame()
        container.setObjectName("zaraCodeBlock")
        container.setFrameShape(QFrame.Shape.NoFrame)
        layout = QVBoxLayout(container)
        layout.setContentsMargins(11, 10, 11, 11)
        layout.setSpacing(8)

        header = QHBoxLayout()
        header.addWidget(QLabel("diff"))
        header.addStretch(1)
        copy_button = QPushButton()
        copy_button.setObjectName("zaraSecondaryAction")
        copy_button.setAccessibleName("Copy diff")
        copy_button.setToolTip("Copy diff")
        make_icon_button(copy_button, "copy")
        copy_button.clicked.connect(
            lambda _checked=False, block=diff_text: self._copy_code_text(block)
        )
        header.addWidget(copy_button)

        body = _CodeBody()
        body.set_code_html(highlight_diff(diff_text, _active_theme_key()))
        self.diff_blocks.append(diff_text)
        self.diff_bodies.append(body)

        layout.addLayout(header)
        layout.addWidget(body)
        return container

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
        """Assistant reply text bodies: uncapped and never scrolling."""
        return _MessageBody()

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
        editor.set_code_html(highlight_code(code, language, _active_theme_key()))

        self.code_blocks.append(code)
        self.code_copy_buttons.append(copy_button)
        self.code_languages.append(language or "code")
        self.code_bodies.append(editor)
        layout.addLayout(header)
        layout.addWidget(editor)
        self.content_layout.addWidget(container)

    def _viewport_width_limit(self) -> Optional[int]:
        """Visible width of the nearest ancestor scroll viewport, if nested."""
        parent = self.parentWidget()
        while parent is not None:
            if isinstance(parent, QScrollArea):
                return parent.viewport().width()
            parent = parent.parentWidget()
        return None

    def _fit_bubble_width(self) -> None:
        available = max(220, self.width() - 8)
        viewport_limit = self._viewport_width_limit()
        if viewport_limit is not None and viewport_limit > 0:
            available = min(available, viewport_limit)
        if self._width_policy() == "column":
            self._apply_row_widths(available)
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
        self._apply_row_widths(max(150, min(maximum, desired)))

    def _apply_row_widths(self, width: int) -> None:
        """Cap the bubble and actions row at ``width`` without flooring.

        ``setFixedWidth`` pins minimum and maximum together, so a width
        computed while the widget was still parentless at Qt's default
        640px becomes a hard layout minimum: the conversation container
        can never shrink into a narrower window and the row's trailing
        edge clips out of the viewport. A ceiling keeps the exact same
        widths when space allows and lets the row track the real
        viewport on resize.
        """

        width = max(1, width)
        self.bubble.set_preferred_width(width)
        self.bubble.setMaximumWidth(width)
        self.reply_actions.setMaximumWidth(width)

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


def _steps_phrase(count: int) -> str:
    noun = "step" if count == 1 else "steps"
    return f"{count} intermediate {noun}"


class ActivitySummaryRow(QPushButton):
    """One collapsed inter-message gap in the transcript.

    Shows the gap's live tally ("2 commands, 1 tool call") between two
    chat bubbles; clicking reveals the intermediate step cards in order.
    Collapsed by default — the top level of the transcript stays chat
    bubbles only (issue #653).
    """

    expansion_changed = Signal(bool)

    def __init__(
        self,
        records=(),
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.setObjectName("zaraActivitySummary")
        self.gap_key: Optional[str] = None
        self._records: tuple[MessageRecord, ...] = ()
        self._expanded = False
        self.clicked.connect(self._toggle)
        self.set_expanded(False)
        self.set_records(records)

    @property
    def expanded(self) -> bool:
        return self._expanded

    @property
    def records(self) -> tuple[MessageRecord, ...]:
        return self._records

    def set_expanded(self, expanded: bool) -> None:
        self._expanded = bool(expanded)
        self.setIcon(icon("chevron-up" if expanded else "chevron-down"))
        count = len(self._records)
        steps = _steps_phrase(count)
        self.setAccessibleName(f"{self.text()}. {'Hide' if expanded else 'Show'} {steps}")
        self.setToolTip(f"{'Hide' if expanded else 'Show'} the {steps}")
        self.expansion_changed.emit(self._expanded)

    def set_records(self, records) -> None:
        self._records = tuple(records)
        label = activity_summary_label(turn_activity_counts(self._records))
        if label != self.text():
            self.setText(label)
        steps = _steps_phrase(len(self._records))
        self.setAccessibleName(
            f"{label}. {'Hide' if self._expanded else 'Show'} {steps}"
        )
        self.setToolTip(
            f"{'Hide' if self._expanded else 'Show'} the {steps}"
        )

    def _toggle(self) -> None:
        self.set_expanded(not self._expanded)


_CHAT_ROLES = frozenset({MessageRole.USER, MessageRole.ASSISTANT})


class TranscriptRenderer:
    """Project one conversation's messages into a transcript layout.

    Top level shows only user/assistant bubbles; each run of tool and
    system rows collapses into one ActivitySummaryRow whose expansion
    reveals the intermediate cards in order. Rows append and slide
    incrementally so streaming turns reuse widgets instead of rebuilding
    the layout (issue #649).
    """

    def __init__(
        self,
        layout: QVBoxLayout,
        *,
        widget_factory: Optional[Callable[[MessageRecord], MessageWidget]] = None,
        empty_state: Optional[QWidget] = None,
    ) -> None:
        self._layout = layout
        self._widget_factory = widget_factory or (
            lambda message: MessageWidget(message)
        )
        self._empty_state = empty_state
        self._widgets: dict[str, MessageWidget] = {}
        self._gap_rows: dict[str, ActivitySummaryRow] = {}
        self._gap_members: dict[str, list[str]] = {}
        self._record_gap: dict[str, str] = {}
        self._rendered_ids: Optional[tuple[str, ...]] = None
        self._open_gap_key: Optional[str] = None

    @property
    def widgets(self) -> dict[str, MessageWidget]:
        return dict(self._widgets)

    @property
    def rendered_ids(self) -> Optional[tuple[str, ...]]:
        return self._rendered_ids

    def activity_rows(self) -> tuple[ActivitySummaryRow, ...]:
        return tuple(self._gap_rows.values())

    def widget_for(self, message_id: str) -> Optional[MessageWidget]:
        return self._widgets.get(message_id)

    def reset(self) -> None:
        self._rendered_ids = None

    def render(self, messages) -> bool:
        """Reconcile the layout with ``messages``; True when rows changed."""
        ids = tuple(message.id for message in messages)
        changed = False
        previous = self._rendered_ids
        if previous is None:
            self._rebuild(messages)
            changed = True
        elif ids[: len(previous)] == previous:
            if len(ids) > len(previous):
                for message in messages[len(previous):]:
                    self._attach(message)
                changed = True
        elif (
            previous
            and len(ids) == len(previous)
            and ids[:-1] == previous[1:]
        ):
            self._detach_head(previous[0])
            if messages:
                self._attach(messages[-1])
            changed = True
        else:
            self._rebuild(messages)
            changed = True
        self._rendered_ids = ids
        for message in messages:
            self._refresh_message(message)
        self._publish_child_call_counts(messages)
        self._sync_empty_state(messages)
        return changed

    def set_all_activity_expanded(self, expanded: bool) -> None:
        for row in self._gap_rows.values():
            row.set_expanded(expanded)
        for widget in self._widgets.values():
            if widget.message.role is MessageRole.TOOL:
                widget.set_expanded(expanded)

    def refresh_code_theme(self, theme_key: str) -> None:
        for widget in self._widgets.values():
            widget.refresh_code_theme(theme_key)

    def _refresh_message(self, message: MessageRecord) -> None:
        widget = self._widgets.get(message.id)
        if widget is not None:
            widget.set_message(message)
        gap_key = self._record_gap.get(message.id)
        if gap_key is not None:
            self._refresh_gap(gap_key)

    def _refresh_gap(self, gap_key: str) -> None:
        row = self._gap_rows.get(gap_key)
        if row is None:
            return
        row.set_records([
            self._widgets[member_id].message
            for member_id in self._gap_members.get(gap_key, ())
            if member_id in self._widgets
        ])

    def _publish_child_call_counts(self, messages) -> None:
        """Keep each subagent card's child-call tally live (#647)."""
        counts = subagent_child_call_counts(messages)
        for message in messages:
            if not is_subagent_record(message):
                continue
            widget = self._widgets.get(message.id)
            if widget is not None:
                widget.set_child_call_count(counts.get(message.id, 0))

    def _make_widget(self, message: MessageRecord) -> MessageWidget:
        widget = self._widget_factory(message)
        self._widgets[message.id] = widget
        return widget

    def _attach(self, message: MessageRecord) -> None:
        widget = self._make_widget(message)
        if message.role in _CHAT_ROLES or message.role is MessageRole.SYSTEM:
            # Error notices are chat content, not activity: they stay at
            # top level even when tool/thought runs collapse (#653).
            self._open_gap_key = None
            self._layout.addWidget(widget)
            return
        gap_key = self._open_gap_key
        if gap_key not in self._gap_rows:
            gap_key = None
        if gap_key is None:
            gap_key = message.id
            row = ActivitySummaryRow()
            row.gap_key = gap_key
            row.expansion_changed.connect(
                lambda expanded, row=row: self._set_gap_visible(row.gap_key, expanded)
            )
            self._gap_rows[gap_key] = row
            self._gap_members[gap_key] = []
            self._layout.addWidget(row)
            self._open_gap_key = gap_key
        self._gap_members[gap_key].append(message.id)
        self._record_gap[message.id] = gap_key
        # A card arriving mid-turn joins the gap's current expansion state;
        # hiding it unconditionally desyncs an already-expanded row (#653).
        widget.setVisible(self._gap_rows[gap_key].expanded)
        self._layout.addWidget(widget)
        self._refresh_gap(gap_key)

    def _set_gap_visible(self, gap_key: str, expanded: bool) -> None:
        for member_id in self._gap_members.get(gap_key, ()):
            widget = self._widgets.get(member_id)
            if widget is not None:
                widget.setVisible(expanded)

    def _discard_widget(self, widget: QWidget) -> None:
        self._layout.removeWidget(widget)
        widget.setParent(None)
        widget.deleteLater()

    def _detach_head(self, head_id: str) -> None:
        widget = self._widgets.pop(head_id, None)
        gap_key = self._record_gap.pop(head_id, None)
        if gap_key is None:
            if widget is not None:
                self._discard_widget(widget)
            return
        members = self._gap_members.get(gap_key, [])
        if head_id in members:
            members.remove(head_id)
        if widget is not None:
            self._discard_widget(widget)
        if not members:
            row = self._gap_rows.pop(gap_key, None)
            if row is not None:
                self._discard_widget(row)
            self._gap_members.pop(gap_key, None)
            return
        new_key = members[0]
        row = self._gap_rows.pop(gap_key)
        row.gap_key = new_key
        self._gap_rows[new_key] = row
        self._gap_members.pop(gap_key, None)
        self._gap_members[new_key] = members
        for member_id in members:
            self._record_gap[member_id] = new_key
        if self._open_gap_key == gap_key:
            self._open_gap_key = new_key

    def _rebuild(self, messages) -> None:
        for widget in self._widgets.values():
            self._discard_widget(widget)
        self._widgets.clear()
        for row in self._gap_rows.values():
            self._discard_widget(row)
        self._gap_rows.clear()
        self._gap_members.clear()
        self._record_gap.clear()
        self._open_gap_key = None
        for message in messages:
            self._attach(message)

    def _sync_empty_state(self, messages) -> None:
        if self._empty_state is None:
            return
        if messages:
            self._empty_state.hide()
            return
        self._empty_state.show()
        if self._layout.indexOf(self._empty_state) < 0:
            self._layout.addWidget(
                self._empty_state, 1, Qt.AlignmentFlag.AlignCenter
            )


__all__ = [
    "ActivitySummaryRow",
    "AttachmentBar",
    "BottomPinScroller",
    "ChatComposer",
    "ChipFlowLayout",
    "ComposerActionButton",
    "ContextMeter",
    "MessageWidget",
    "ProviderMenuButton",
    "SteeringQueueBar",
    "TranscriptRenderer",
    "TurnActivityCounts",
    "activity_summary_label",
    "is_subagent_record",
    "is_thought_record",
    "subagent_child_call_counts",
    "subagent_status_text",
    "turn_activity_counts",
]
