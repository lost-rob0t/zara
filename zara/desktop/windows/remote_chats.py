"""Desktop browsing surface for a connected peer's chats (issue #569).

The dialog stays transport-agnostic: providers hand it canonical receipts
(the controller binds the embedded-host seam or the ZARA/1 chats protocol),
so the same widget browses remote chats on any connection.
"""

from __future__ import annotations

from typing import Callable, Optional

from PySide6.QtWidgets import (
    QDialog,
    QHBoxLayout,
    QLabel,
    QListWidget,
    QPushButton,
    QSplitter,
    QTextEdit,
    QVBoxLayout,
    QWidget,
)
from PySide6.QtCore import Qt

from zara.runtime.commands import ChatListReceipt, ChatRecordReceipt


class RemoteChatsDialog(QDialog):
    """Browse the chats a connected peer (device/daemon) holds."""

    def __init__(
        self,
        chat_list_provider: Callable[[], ChatListReceipt],
        chat_read_provider: Callable[[str], ChatRecordReceipt],
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.setWindowTitle("Remote chats")
        self.resize(720, 480)
        self._chat_list_provider = chat_list_provider
        self._chat_read_provider = chat_read_provider

        layout = QVBoxLayout(self)
        header = QHBoxLayout()
        self.status_label = QLabel("Not loaded")
        refresh_button = QPushButton("Refresh")
        refresh_button.clicked.connect(self.refresh)
        header.addWidget(self.status_label, stretch=1)
        header.addWidget(refresh_button)
        layout.addLayout(header)

        splitter = QSplitter(Qt.Orientation.Horizontal)
        self.chat_list = QListWidget()
        self.messages_view = QTextEdit()
        self.messages_view.setReadOnly(True)
        splitter.addWidget(self.chat_list)
        splitter.addWidget(self.messages_view)
        splitter.setStretchFactor(0, 2)
        splitter.setStretchFactor(1, 3)
        layout.addWidget(splitter, stretch=1)

        self.chat_list.currentRowChanged.connect(self._on_chat_selected)
        self._records: dict[int, str] = {}

    def show_raised(self) -> None:
        self.show()
        self.raise_()
        self.activateWindow()

    def refresh(self) -> None:
        self.chat_list.clear()
        self._records.clear()
        self.messages_view.clear()
        try:
            receipt = self._chat_list_provider()
        except Exception as error:
            self.status_label.setText(f"Remote chats unavailable: {error}")
            return
        if not receipt.chats:
            self.status_label.setText(
                "The connected peer holds no chats (or none matched)."
            )
            return
        truncated_note = " (list truncated)" if receipt.truncated else ""
        self.status_label.setText(
            f"{len(receipt.chats)} chats on the connected peer{truncated_note}"
        )
        for index, summary in enumerate(receipt.chats):
            label = (
                f"{summary.title} — {summary.device_id} "
                f"({summary.message_count} messages, updated {summary.updated_at[:16]})"
            )
            self.chat_list.addItem(label)
            self._records[index] = summary.conversation_id

    def _on_chat_selected(self, row: int) -> None:
        conversation_id = self._records.get(row)
        if conversation_id is None:
            return
        try:
            receipt = self._chat_read_provider(conversation_id)
        except Exception as error:
            self.messages_view.setPlainText(f"Chat unavailable: {error}")
            return
        record = receipt.record
        lines = [
            record.title,
            f"principal {record.principal_id} · device {record.device_id}",
            "",
        ]
        lines.extend(
            f"{message.role}: {message.text}" for message in record.messages
        )
        self.messages_view.setPlainText("\n".join(lines))
