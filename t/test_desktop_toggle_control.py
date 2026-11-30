from __future__ import annotations

import pytest
from PySide6.QtWidgets import QApplication

from test_quick_copilot import dispose_controller, make_controller


def test_tray_primary_activation_toggles_one_quick_copilot(tmp_path):
    qt_app, controller, _, tray, _, _ = make_controller(tmp_path)
    quick = controller.quick_window
    assert quick is not None
    try:
        original = quick

        tray.quick_requested.emit()
        qt_app.processEvents()
        assert controller.quick_window is original
        assert quick.isVisible()
        assert quick.composer.hasFocus()

        tray.quick_requested.emit()
        qt_app.processEvents()
        assert controller.quick_window is original
        assert quick.isVisible() is False

        tray.quick_requested.emit()
        qt_app.processEvents()
        assert controller.quick_window is original
        assert quick.isVisible()
        assert quick.composer.hasFocus()
    finally:
        dispose_controller(controller)


def test_tray_expand_action_uses_the_unified_copilot_label(qt_app_singleton):
    from zara.desktop.tray import ZaraTray

    tray = ZaraTray()
    try:
        text = tray.full_chat_action.text()
        assert "Full Chat" not in text

        received = []
        tray.full_chat_requested.connect(lambda: received.append(True))
        tray.full_chat_action.trigger()
        assert received == [True]
    finally:
        tray.hide()
        tray.deleteLater()
        qt_app_singleton.processEvents()


def test_tray_expand_action_expands_the_one_canonical_renderer(tmp_path):
    from zara.desktop.windows import CopilotPresentation

    qt_app, controller, _, tray, _, _ = make_controller(tmp_path)
    window = controller.window
    try:
        window.hide()
        qt_app.processEvents()
        assert not window.isVisible()

        tray.full_chat_requested.emit()
        qt_app.processEvents()

        assert controller.window is window
        assert window.isVisible()
        assert window.presentation is CopilotPresentation.EXPANDED
    finally:
        dispose_controller(controller)


@pytest.fixture(scope="module")
def qt_app_singleton():
    instance = QApplication.instance() or QApplication([])
    instance.setQuitOnLastWindowClosed(False)
    yield instance
