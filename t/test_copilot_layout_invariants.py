"""Structural layout hard-gates for the one canonical Copilot (#359).

Every invariant is checked through a detector that must also flag a
deliberately broken layout ("teeth"), proving the gate is non-vacuous.
"""
from __future__ import annotations

import os
from typing import Optional

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QPoint, QRect, QSettings, Qt
from PySide6.QtGui import QFontMetrics
from PySide6.QtWidgets import QApplication, QLabel, QPushButton, QWidget

from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.windows import CopilotPresentation, CopilotWindow

_MINIMUM_SIZE = (480, 320)
_DEFAULT_SIZE = (680, 460)
_EXPANDED_SIZE = (960, 680)


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


class FakeBridge:
    def __init__(self) -> None:
        import concurrent.futures

        self._futures = concurrent.futures

    def submit(self, command):
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future


def make_window(tmp_path, *, size: Optional[tuple[int, int]] = None):
    qt_app = app()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "layout-invariants.db"))
    )
    settings = QSettings(str(tmp_path / "layout-invariants.ini"), QSettings.Format.IniFormat)
    window = CopilotWindow(FakeBridge(), service, settings=settings)  # type: ignore[arg-type]
    window.resize(*(size or _DEFAULT_SIZE))
    window.show()
    qt_app.processEvents()
    return qt_app, service, window


def dispose(window: CopilotWindow) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def window_rect(window: QWidget, widget: QWidget) -> QRect:
    origin = widget.mapTo(window, QPoint(0, 0))
    return QRect(origin, widget.size())


def clipped_controls(window: CopilotWindow) -> list[str]:
    """Visible header/message controls whose rendered size cannot show their text."""
    clipped: list[str] = []
    controls = [
        ("title", window.title_label),
        ("new_chat", window.new_chat_button),
        ("history", window.expand_button),
        ("thoughts", window.thoughts_button),
        ("settings", window.settings_button),
        ("inspector", window.inspector_button),
        ("history_toggle", window.history_toggle_button),
    ]
    for name, widget in controls:
        if not widget.isVisibleTo(window):
            continue
        metrics = QFontMetrics(widget.font())
        text = widget.text()
        required = metrics.horizontalAdvance(text.splitlines()[0] if text else "")
        if isinstance(widget, QPushButton):
            required += 12
        if widget.width() < required:
            clipped.append(name)
    return clipped


_ALLOWED_FLOAT_PAIRS = frozenset({"history_panel~copilot_body", "copilot_body~history_panel"})


def _surface_name(window: CopilotWindow, widget: QWidget) -> str:
    for name in ("header_frame", "copilot_body", "history_panel", "composer_shell"):
        if getattr(window, name, None) is widget:
            return name
    return widget.objectName() or widget.__class__.__name__


def overlapping_key_controls(window: CopilotWindow) -> list[str]:
    """Direct window surfaces that overlap while both are visible.

    The inspector drawer and the history palette are deliberate floating
    overlays; the docked/palette history panel may float over the stream
    surface but never over the header or the composer.
    """
    overlaps: list[str] = []
    overlay_ids = {id(getattr(window, "inspector", None))}
    surfaces: list[tuple[str, QRect]] = []
    for child in window.children():
        if not isinstance(child, QWidget) or not child.isVisibleTo(window):
            continue
        if id(child) in overlay_ids:
            continue
        rect = window_rect(window, child)
        if rect.width() < 8 or rect.height() < 8:
            continue
        surfaces.append((_surface_name(window, child), rect))
    for index, (left_name, left_rect) in enumerate(surfaces):
        for right_name, right_rect in surfaces[index + 1:]:
            if f"{left_name}~{right_name}" in _ALLOWED_FLOAT_PAIRS:
                continue
            intersection = left_rect.intersected(right_rect)
            if intersection.width() > 2 and intersection.height() > 2:
                overlaps.append(f"{left_name}~{right_name}")
    return overlaps


def pathologies(window: CopilotWindow) -> list[str]:
    """Every #359 structural violation present in the current layout."""
    found: list[str] = []
    if not window.composer_shell.isVisibleTo(window):
        found.append("composer-hidden")
    elif not window.rect().contains(window_rect(window, window.composer_shell)):
        found.append("composer-outside-window")
    if window.message_scroll.viewport().height() < 96:
        found.append("viewport-too-small")
    found.extend(f"clipped:{name}" for name in clipped_controls(window))
    found.extend(f"overlap:{pair}" for pair in overlapping_key_controls(window))
    viewport_width = window.message_scroll.viewport().width()
    for message_id, widget in window.message_widgets.items():
        if widget.isVisibleTo(window) and widget.bubble.width() > viewport_width:
            found.append(f"unbounded-bubble:{message_id}")
    return found


def test_composer_visible_and_inside_window_at_minimum_size(tmp_path):
    qt_app, service, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        service.add_user_message(
            window.current_conversation_id,
            "Composer stays visible at the minimum supported size.",
            request_id="layout-min-1",
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        assert window.composer_shell.isVisibleTo(window)
        assert window.rect().contains(window_rect(window, window.composer_shell))
    finally:
        dispose(window)


def test_key_header_controls_do_not_clip_text_at_default_and_minimum_size(tmp_path):
    for size in (_DEFAULT_SIZE, _MINIMUM_SIZE):
        qt_app, _, window = make_window(tmp_path, size=size)
        try:
            qt_app.processEvents()
            assert clipped_controls(window) == []
        finally:
            dispose(window)


def test_key_controls_do_not_overlap_in_representative_states(tmp_path):
    service_holder: dict[str, ConversationService] = {}

    qt_app, service, window = make_window(tmp_path, size=_DEFAULT_SIZE)
    service_holder["service"] = service
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "Run the last request again.", request_id="state-err")
        window.sync_from_shared_state()
        window.command_error_label.setText("The runtime rejected this turn. Nothing was executed.")
        window.command_error_label.show()
        qt_app.processEvents()
        assert overlapping_key_controls(window) == []
    finally:
        dispose(window)

    qt_app, service, window = make_window(tmp_path, size=_EXPANDED_SIZE)
    service = window.conversations
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.resize(_EXPANDED_SIZE[0], _EXPANDED_SIZE[1])
        qt_app.processEvents()
        # The persisted docked panel is visible by default in expanded mode.
        assert window.history_panel.isVisibleTo(window)
        assert overlapping_key_controls(window) == []
    finally:
        dispose(window)


def test_docked_history_panel_is_positioned_inside_the_expanded_window(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_EXPANDED_SIZE)
    try:
        window.set_presentation(CopilotPresentation.EXPANDED)
        window.resize(_EXPANDED_SIZE[0], _EXPANDED_SIZE[1])
        qt_app.processEvents()

        assert window.history_panel.isVisibleTo(window)
        panel = window_rect(window, window.history_panel)
        assert window.rect().contains(panel)
        assert panel.height() >= 120
        assert not panel.intersects(window_rect(window, window.composer_shell))

        window.resize(820, 560)
        qt_app.processEvents()
        repositioned = window_rect(window, window.history_panel)
        assert window.rect().contains(repositioned)
        assert not repositioned.intersects(window_rect(window, window.composer_shell))
    finally:
        dispose(window)


def test_message_viewport_remains_usable_at_minimum_size(tmp_path):
    qt_app, service, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "hello", request_id="viewport-1")
        window.sync_from_shared_state()
        window.runtime_detail_label.setText("Daemon unavailable; reconnecting.")
        window.runtime_detail_label.setVisible(True)
        qt_app.processEvents()
        assert window.message_scroll.viewport().height() >= 96
    finally:
        dispose(window)


def test_long_text_wraps_within_the_viewport_without_widening_the_window(tmp_path):
    qt_app, service, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        window_width = window.width()
        service.add_user_message(
            window.current_conversation_id,
            "Explain how the daemon keeps one conversation continuous across reconnects while "
            "rejecting stale events and preserving exact request, turn, session, and conversation "
            "correlation across every surface that renders this single durable history.",
            request_id="layout-long-1",
        )
        window.sync_from_shared_state()
        qt_app.processEvents()

        viewport_width = window.message_scroll.viewport().width()
        assert window.width() == window_width
        for widget in window.message_widgets.values():
            assert widget.bubble.width() <= viewport_width
        assert pathologies(window) == []
    finally:
        dispose(window)


def test_pathological_runtime_detail_cannot_create_pathological_geometry(tmp_path):
    qt_app, service, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        conversation_id = window.current_conversation_id
        service.add_user_message(conversation_id, "hello", request_id="detail-1")
        window.sync_from_shared_state()
        window.runtime_detail_label.setText("A" * 4000 + " unbounded detail")
        window.runtime_detail_label.setVisible(True)
        window.command_error_label.setText("E" * 4000)
        window.command_error_label.show()
        qt_app.processEvents()

        assert (window.width(), window.height()) == _MINIMUM_SIZE
        assert window.composer_shell.isVisibleTo(window)
        assert window.rect().contains(window_rect(window, window.composer_shell))
        assert window.message_scroll.viewport().height() >= 64
    finally:
        dispose(window)


# -- gate teeth: every detector must flag a deliberately broken layout --------


def test_detector_flags_hidden_composer(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        window.composer_shell.hide()
        qt_app.processEvents()
        assert "composer-hidden" in pathologies(window)
    finally:
        dispose(window)


def test_detector_flags_composer_outside_window(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        window.composer_shell.move(window.width() + 50, 10)
        qt_app.processEvents()
        assert "composer-outside-window" in pathologies(window)
    finally:
        dispose(window)


def test_detector_flags_clipped_button(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_DEFAULT_SIZE)
    try:
        window.expand_button.setFixedWidth(10)
        qt_app.processEvents()
        assert "clipped:history" in pathologies(window)
    finally:
        dispose(window)


def test_detector_flags_overlapping_controls(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_DEFAULT_SIZE)
    intruder: QWidget | None = None
    try:
        intruder = QPushButton("intruder", window)
        intruder.setObjectName("zaraOverlappingIntruder")
        intruder.resize(200, 40)
        intruder.move(window.composer_shell.pos())
        intruder.show()
        intruder.raise_()
        qt_app.processEvents()
        assert any(
            pair.startswith("zaraOverlappingIntruder~") or pair.endswith("~zaraOverlappingIntruder")
            for pair in overlapping_key_controls(window)
        )
    finally:
        if intruder is not None:
            intruder.deleteLater()
        dispose(window)


def test_detector_flags_unbounded_bubble(tmp_path):
    qt_app, service, window = make_window(tmp_path, size=_MINIMUM_SIZE)
    try:
        service.add_user_message(window.current_conversation_id, "wrap me", request_id="tooth-1")
        window.sync_from_shared_state()
        qt_app.processEvents()
        widget = next(iter(window.message_widgets.values()))
        # Simulate a regression of the production width guard: with the
        # bubble refit disabled, an oversized bubble must reach the user
        # and the detector must flag it.
        widget._fit_bubble_width = lambda: None
        widget.bubble.setMinimumSize(
            window.message_scroll.viewport().width() + 400,
            widget.bubble.height(),
        )
        qt_app.processEvents()
        qt_app.processEvents()
        assert widget.bubble.width() > window.message_scroll.viewport().width()
        assert any(item.startswith("unbounded-bubble:") for item in pathologies(window))
    finally:
        dispose(window)


def test_detector_flags_collapsed_viewport(tmp_path):
    qt_app, _, window = make_window(tmp_path, size=_DEFAULT_SIZE)
    try:
        window.message_scroll.setFixedHeight(10)
        qt_app.processEvents()
        assert "viewport-too-small" in pathologies(window)
    finally:
        dispose(window)
