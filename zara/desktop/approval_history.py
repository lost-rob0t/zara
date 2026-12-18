"""Bounded recent-decision history for the desktop approval card.

Every allow/always/deny decision the operator makes on the approval card
appends one record here. The history is a small in-memory log (oldest
entries drop once the cap is reached) surfaced as a compact collapsible
strip next to the approval bar; it intentionally does not persist across
restarts.
"""

from __future__ import annotations

import time
from dataclasses import dataclass
from datetime import datetime
from typing import Optional

from PySide6.QtCore import Qt
from PySide6.QtWidgets import (
    QFrame,
    QHBoxLayout,
    QLabel,
    QPushButton,
    QVBoxLayout,
    QWidget,
)

from zara.desktop.icons import make_icon_button

DEFAULT_CAP = 50

DECISION_LABELS = {
    "allow": "allowed",
    "always": "allowed always",
    "deny": "denied",
}


@dataclass(frozen=True)
class ApprovalDecisionRecord:
    timestamp: float
    tool_name: str
    decision: str
    tool_run_id: str


class ApprovalHistory:
    """Bounded, in-memory log of operator approval decisions."""

    def __init__(self, cap: int = DEFAULT_CAP) -> None:
        self._cap = cap
        self._records: list[ApprovalDecisionRecord] = []

    def record(self, tool_name: str, decision: str, tool_run_id: str) -> ApprovalDecisionRecord:
        entry = ApprovalDecisionRecord(
            timestamp=time.time(),
            tool_name=tool_name,
            decision=decision,
            tool_run_id=tool_run_id,
        )
        self._records.append(entry)
        self._records = self._records[-self._cap:]
        return entry

    def decisions(self) -> tuple[ApprovalDecisionRecord, ...]:
        return tuple(self._records)

    def __len__(self) -> int:
        return len(self._records)


class ApprovalHistoryBar(QFrame):
    """Compact collapsible strip of recent operator approval decisions.

    The strip hides itself until the first decision is recorded, then
    stays as a one-line "Recent decisions (N)" header; the chevron
    expands the bounded log beneath it. It sits beside the approval bar
    so the operator can check what was just allowed or denied without
    opening any menu.
    """

    def __init__(self, parent: Optional[QWidget] = None) -> None:
        super().__init__(parent)
        self.setObjectName("zaraApprovalHistoryBar")
        self._history = ApprovalHistory()
        self._expanded = False

        header = QWidget(self)
        header_layout = QHBoxLayout(header)
        header_layout.setContentsMargins(0, 0, 0, 0)
        header_layout.setSpacing(4)
        self._toggle_button = QPushButton()
        self._toggle_button.setObjectName("zaraApprovalHistoryToggle")
        self._toggle_button.setAccessibleName("Toggle recent approval decisions")
        self._toggle_button.setToolTip("Show or hide recent approval decisions")
        make_icon_button(self._toggle_button, "chevron-down")
        self._toggle_button.clicked.connect(lambda _checked=False: self._toggle_expanded())
        header_layout.addWidget(self._toggle_button, 0, Qt.AlignmentFlag.AlignVCenter)
        self._header_label = QLabel()
        self._header_label.setObjectName("zaraApprovalHistoryHeader")
        header_layout.addWidget(self._header_label, 0, Qt.AlignmentFlag.AlignVCenter)
        header_layout.addStretch(1)

        self._body_label = QLabel()
        self._body_label.setObjectName("zaraApprovalHistoryBody")
        self._body_label.setWordWrap(True)
        self._body_label.hide()

        layout = QVBoxLayout(self)
        layout.setContentsMargins(10, 6, 10, 6)
        layout.setSpacing(3)
        layout.addWidget(header)
        layout.addWidget(self._body_label)
        self._sync_visibility()

    def toggle_button(self) -> QPushButton:
        return self._toggle_button

    def header_label(self) -> QLabel:
        return self._header_label

    def body_label(self) -> QLabel:
        return self._body_label

    def body_visible(self) -> bool:
        return self._body_label.isVisible()

    def entries(self) -> tuple[ApprovalDecisionRecord, ...]:
        return self._history.decisions()

    def record_decision(self, tool_name: str, decision: str, tool_run_id: str) -> None:
        self._history.record(tool_name, decision, tool_run_id)
        self._refresh_text()
        self._sync_visibility()

    def _toggle_expanded(self) -> None:
        self._expanded = not self._expanded
        self._body_label.setVisible(self._expanded)

    def _refresh_text(self) -> None:
        entries = self._history.decisions()
        self._header_label.setText(f"Recent decisions ({len(entries)})")
        self._body_label.setText("\n".join(self._format_entry(entry) for entry in entries))

    @staticmethod
    def _format_entry(entry: ApprovalDecisionRecord) -> str:
        stamp = datetime.fromtimestamp(entry.timestamp).strftime("%H:%M:%S")
        decision = DECISION_LABELS.get(entry.decision, entry.decision)
        return f"{stamp} · {entry.tool_name} — {decision}"

    def _sync_visibility(self) -> None:
        if self._history:
            self.setVisible(True)
        else:
            self._header_label.clear()
            self._body_label.clear()
            self._expanded = False
            self._body_label.hide()
            self.setVisible(False)


__all__ = [
    "ApprovalDecisionRecord",
    "ApprovalHistory",
    "ApprovalHistoryBar",
    "DEFAULT_CAP",
]
