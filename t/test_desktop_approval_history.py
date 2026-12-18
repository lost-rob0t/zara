"""Bounded recent-decision history for the desktop approval card (#512)."""

from __future__ import annotations

import os
import time

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtWidgets import QApplication

from zara.desktop.approval_history import (
    ApprovalDecisionRecord,
    ApprovalHistory,
    ApprovalHistoryBar,
)


def qt_app():
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


# ApprovalHistory model ---------------------------------------------------------


def test_record_appends_timestamped_decisions_in_order():
    history = ApprovalHistory()
    before = time.time()
    history.record(tool_name="bash", decision="deny", tool_run_id="call-1")
    history.record(tool_name="web.search", decision="allow", tool_run_id="call-2")

    entries = history.decisions()
    assert len(entries) == 2
    assert entries[0] == ApprovalDecisionRecord(
        timestamp=entries[0].timestamp,
        tool_name="bash",
        decision="deny",
        tool_run_id="call-1",
    )
    assert entries[0].tool_name == "bash"
    assert entries[0].decision == "deny"
    assert entries[0].tool_run_id == "call-1"
    assert entries[1].decision == "allow"
    assert before <= entries[0].timestamp <= entries[1].timestamp <= time.time()


def test_history_is_bounded_dropping_the_oldest():
    history = ApprovalHistory(cap=3)
    for index in range(5):
        history.record(
            tool_name=f"tool-{index}", decision="allow", tool_run_id=f"call-{index}"
        )

    entries = history.decisions()
    assert [entry.tool_run_id for entry in entries] == [
        "call-2",
        "call-3",
        "call-4",
    ]


def test_default_cap_is_fifty():
    history = ApprovalHistory()
    for index in range(60):
        history.record(tool_name="bash", decision="allow", tool_run_id=f"call-{index}")

    entries = history.decisions()
    assert len(entries) == 50
    assert entries[0].tool_run_id == "call-10"
    assert entries[-1].tool_run_id == "call-59"


# ApprovalHistoryBar widget -----------------------------------------------------


def test_history_bar_hides_until_the_first_decision():
    application = qt_app()
    bar = ApprovalHistoryBar()
    assert bar.isHidden()

    bar.record_decision("bash", "deny", "call-1")
    application.processEvents()
    assert not bar.isHidden()


def test_history_bar_collapses_decisions_behind_a_toggle():
    application = qt_app()
    bar = ApprovalHistoryBar()
    bar.record_decision("bash", "deny", "call-1")
    bar.record_decision("bash", "allow", "call-2")
    application.processEvents()

    assert "Recent decisions" in bar.header_label().text()
    assert "2" in bar.header_label().text()
    assert not bar.body_visible()

    bar.toggle_button().click()
    assert bar.body_visible()
    text = bar.body_label().text()
    assert "bash" in text
    assert "denied" in text
    assert "allowed" in text

    bar.toggle_button().click()
    assert not bar.body_visible()


def test_history_bar_toggle_reexpands_after_collapse():
    application = qt_app()
    bar = ApprovalHistoryBar()
    bar.record_decision("bash", "deny", "call-1")
    application.processEvents()

    bar.toggle_button().click()
    assert bar.body_visible()
    bar.toggle_button().click()
    assert not bar.body_visible()
    # Collapsing must not drop the records themselves.
    assert len(bar.entries()) == 1
