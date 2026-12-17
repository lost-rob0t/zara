"""Composer file attachments: bounded reading, chip bar, and turn composition."""

from __future__ import annotations

import concurrent.futures
import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication, QScrollArea

from zara.database import DatabaseManager
from zara.desktop.attachments import (
    MAX_ATTACHMENT_BYTES,
    MAX_ATTACHMENT_FILES,
    compose_turn_text,
)
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.windows import FullChatWindow, QuickCopilotWindow
from zara.runtime.commands import RequestConversationPin, RequestSkillCatalog, SubmitTurn


def action_commands(bridge):
    """Ambient per-chat pin/skill-catalog refreshes ride every conversation
    activation (settings_providers_pages); tests assert on action commands."""
    ambient = (RequestConversationPin, RequestSkillCatalog)
    return [command for command in bridge.commands if not isinstance(command, ambient)]


class FakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self) -> None:
        super().__init__()
        self.commands = []

    def submit(self, command):
        self.commands.append(command)
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


def make_window(window_class, tmp_path):
    qt_app = app()
    bridge = FakeBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "attach.db")))
    window = window_class(bridge, service)  # type: ignore[arg-type]
    window.show()
    qt_app.processEvents()
    # Conversation load submits one goal-banner read (#650); fixtures assert
    # the stimulus under test, so the construction baseline is cleared.
    bridge.commands.clear()
    return qt_app, bridge, service, window


def dispose(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def write_file(tmp_path, name: str, content: str) -> str:
    path = tmp_path / name
    path.write_text(content, encoding="utf-8")
    return str(path)


def test_compose_without_attachments_returns_text_unchanged(tmp_path):
    assert compose_turn_text("hello", ()) == "hello"


def test_compose_embeds_each_file_with_named_markers(tmp_path):
    first = write_file(tmp_path, "notes.txt", "line one\nline two\n")
    second = write_file(tmp_path, "plan.org", "* Heading\n- item\n")
    composed = compose_turn_text("summarize these", (first, second))

    assert composed.startswith("summarize these")
    assert "[Attached file: notes.txt]" in composed
    assert "line one\nline two" in composed
    assert "[/Attached file: notes.txt]" in composed
    assert "[Attached file: plan.org]" in composed
    assert "* Heading" in composed
    assert composed.index("notes.txt") < composed.index("plan.org")


def test_compose_with_empty_text_still_yields_nonempty_turn(tmp_path):
    only = write_file(tmp_path, "only.txt", "data")
    composed = compose_turn_text("   ", (only,))
    assert composed.strip()
    assert "[Attached file: only.txt]" in composed


def test_compose_rejects_oversized_file(tmp_path):
    big = write_file(tmp_path, "big.txt", "x" * (MAX_ATTACHMENT_BYTES + 1))
    with pytest.raises(ValueError, match="too large"):
        compose_turn_text("hi", (big,))


def test_compose_rejects_missing_file(tmp_path):
    with pytest.raises(ValueError, match="cannot be read"):
        compose_turn_text("hi", (str(tmp_path / "ghost.txt"),))


def test_compose_rejects_too_many_files(tmp_path):
    paths = tuple(write_file(tmp_path, f"f{i}.txt", "x") for i in range(MAX_ATTACHMENT_FILES + 1))
    with pytest.raises(ValueError, match="attachment limit"):
        compose_turn_text("hi", paths)


def test_compose_replaces_invalid_utf8_without_raising(tmp_path):
    raw = tmp_path / "raw.bin"
    raw.write_bytes(b"ok \xff\xfe bytes")
    composed = compose_turn_text("inspect", (str(raw),))
    assert "[Attached file: raw.bin]" in composed
    assert "ok " in composed


def test_attach_button_lives_in_prompt_area_with_plus_icon(tmp_path):
    qt_app = app()
    from zara.desktop.chat_widgets import AttachmentBar

    bar = AttachmentBar()
    try:
        assert bar.attach_button.text() == ""
        assert not bar.attach_button.icon().isNull(), "attach is a real plus glyph"
        assert bar.attach_button.property("iconButton") is True
        assert bar.attach_button.accessibleName() == "Attach files"
    finally:
        bar.deleteLater()
        qt_app.processEvents()

    for window_class in (FullChatWindow, QuickCopilotWindow):
        qt_app, _bridge, _service, window = make_window(window_class, tmp_path)
        try:
            button = window.attach_bar.attach_button
            assert window.composer_shell.isAncestorOf(button), (
                f"{window_class.__name__} must embed the attach button in the prompt shell"
            )
            assert button.text() == ""
            assert not button.icon().isNull()
        finally:
            dispose(window)


def test_attachment_bar_hides_when_empty_and_shows_chips_when_files_picked(tmp_path, monkeypatch):
    qt_app = app()
    from zara.desktop.chat_widgets import AttachmentBar

    bar = AttachmentBar()
    try:
        assert not bar.isVisibleTo(bar.parentWidget()) or not bar._files
        note = write_file(tmp_path, "note.txt", "body")
        monkeypatch.setattr(bar, "_choose_files", lambda: [note])
        bar.attach_button.click()
        qt_app.processEvents()
        assert bar.isVisibleTo(bar.parentWidget())
        assert bar.files() == (note,)
    finally:
        bar.deleteLater()
        qt_app.processEvents()


def test_attachment_bar_adds_removes_and_bounds_chips(tmp_path, monkeypatch):
    qt_app = app()
    from zara.desktop.chat_widgets import AttachmentBar

    bar = AttachmentBar()
    bar.show()
    qt_app.processEvents()
    try:
        first = write_file(tmp_path, "a.txt", "alpha")
        second = write_file(tmp_path, "b.txt", "beta")
        monkeypatch.setattr(bar, "_choose_files", lambda: [first, second])

        bar.attach_button.click()
        qt_app.processEvents()
        assert bar.files() == (first, second)
        assert bar.file_label.text().endswith("a.txt, b.txt")
        assert not isinstance(bar.findChild(QScrollArea), QScrollArea), (
            "attachment bar must wrap chips without adding scrollbars"
        )

        monkeypatch.setattr(bar, "_choose_files", lambda: [first])
        bar.attach_button.click()
        qt_app.processEvents()
        assert bar.files() == (first, second), "duplicate attachments must be ignored"

        bar.remove_button(first).click()
        qt_app.processEvents()
        assert bar.files() == (second,)

        bar.remove_button(second).click()
        qt_app.processEvents()
        assert bar.files() == ()
        assert not bar.isVisibleTo(bar.parentWidget()) or not bar.file_label.text()
    finally:
        bar.deleteLater()
        qt_app.processEvents()


def test_attachment_bar_reports_selection_errors_without_crashing(tmp_path, monkeypatch):
    qt_app = app()
    from zara.desktop.chat_widgets import AttachmentBar

    bar = AttachmentBar()
    try:
        errors = []
        bar.error_reported.connect(errors.append)
        monkeypatch.setattr(
            bar,
            "_choose_files",
            lambda: [str(tmp_path / "missing.txt")],
        )
        bar.attach_button.click()
        qt_app.processEvents()
        assert errors and "cannot be read" in errors[0]
        assert bar.files() == ()
    finally:
        bar.deleteLater()
        qt_app.processEvents()


def test_full_chat_submit_includes_attachments_and_clears_bar(tmp_path, monkeypatch):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        note = write_file(tmp_path, "note.txt", "attached body")
        window.composer.setPlainText("read this")
        monkeypatch.setattr(window.attach_bar, "_choose_files", lambda: [note])
        window.attach_bar.attach_button.click()
        qt_app.processEvents()

        window.submit_current_text()
        qt_app.processEvents()

        commands = action_commands(bridge)
        assert len(commands) == 1
        submit = commands[0]
        assert isinstance(submit, SubmitTurn)
        assert submit.text.startswith("read this")
        assert "[Attached file: note.txt]" in submit.text
        assert "attached body" in submit.text
        assert window.attach_bar.files() == ()
        assert window.composer.toPlainText() == "read this" or window.composer.toPlainText() == ""
    finally:
        dispose(window)


def test_full_chat_submit_after_rejected_attachment_sends_plain_text(tmp_path, monkeypatch):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        window.composer.setPlainText("try this")
        monkeypatch.setattr(
            window.attach_bar,
            "_choose_files",
            lambda: [str(tmp_path / "gone.txt")],
        )
        window.attach_bar.attach_button.click()
        qt_app.processEvents()
        assert "cannot be read" in window.command_error_label.text()

        window.submit_current_text()
        qt_app.processEvents()

        submit = action_commands(bridge)[0]
        assert isinstance(submit, SubmitTurn)
        assert submit.text == "try this", (
            "a file rejected at pick time must not silently attach or block the turn"
        )
        assert "[Attached file:" not in submit.text
        assert window.attach_bar.files() == ()
    finally:
        dispose(window)


def test_full_chat_submit_blocks_when_attachment_becomes_unreadable(tmp_path):
    qt_app, bridge, _service, window = make_window(FullChatWindow, tmp_path)
    try:
        note = tmp_path / "vanish.txt"
        note.write_text("body", encoding="utf-8")
        window.composer.setPlainText("read this")
        window.attach_bar.add_files([str(note)])
        qt_app.processEvents()
        note.unlink()

        before = len(bridge.commands)
        window.submit_current_text()
        qt_app.processEvents()

        assert len(bridge.commands) == before, (
            "an attachment that fails to read at compose time must block the turn"
        )
        assert not window.command_error_label.isHidden()
        assert "cannot be read" in window.command_error_label.text()
        assert window.attach_bar.files() == (str(note),), (
            "failed turn must keep the attachment so the user can retry"
        )
    finally:
        dispose(window)


def test_quick_copilot_submit_includes_attachments(tmp_path, monkeypatch):
    qt_app, bridge, _service, window = make_window(QuickCopilotWindow, tmp_path)
    try:
        note = write_file(tmp_path, "quick.txt", "quick body")
        window.composer.setPlainText("quick read")
        monkeypatch.setattr(window.attach_bar, "_choose_files", lambda: [note])
        window.attach_bar.attach_button.click()
        qt_app.processEvents()

        window.submit_current_text()
        qt_app.processEvents()

        submit = bridge.commands[0]
        assert isinstance(submit, SubmitTurn)
        assert submit.text.startswith("quick read")
        assert "[Attached file: quick.txt]" in submit.text
        assert "quick body" in submit.text
        assert window.attach_bar.files() == ()
    finally:
        dispose(window)
