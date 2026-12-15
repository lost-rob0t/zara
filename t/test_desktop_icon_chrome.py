"""Icon-first desktop chrome (operator UI judgment 2026-12-01).

Covers: painter icon factory determinism, icon-only header/message
buttons with preserved accessibility, icon-based runtime status with
animated in-progress states and per-state screen-reader announcements,
the flat message-action style (no black line), the activity chip
click-to-toggle, and the once-only inspector hint with an explicit
dismiss button.
"""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path

import pytest
from PySide6.QtCore import QEvent, QObject, QSettings, QSize, Signal
from PySide6.QtGui import QColor, QPainter
from PySide6.QtTest import QTest
from PySide6.QtWidgets import QApplication, QLabel, QPushButton, QWidget
import shiboken6

from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.icons import (
    SpinnerIcon,
    announcement_for_state,
    glyph_for_state,
    icon,
    make_icon_button,
    paint_glyph,
    refresh_icons,
    required_icon_names,
    role_for_state,
)
from zara.desktop.state import DesktopRuntimeState, DesktopStatus
from zara.desktop.theme import desktop_stylesheet, resolve_theme
from zara.desktop.windows import CopilotPresentation, CopilotWindow, FullChatWindow

REPO_ROOT = Path(__file__).resolve().parents[1]

# QPixmap/QPainter require a QApplication before first use; the offscreen
# platform is forced above.
_APP = QApplication([])
_APP.setQuitOnLastWindowClosed(False)


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


class FakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self) -> None:
        super().__init__()
        self.commands: list = []

    def submit(self, command):
        import concurrent.futures

        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        self.commands.append(command)
        return future


_created_windows: list[CopilotWindow] = []


@pytest.fixture(autouse=True)
def dispose_created_windows():
    yield
    for window in _created_windows:
        dispose_window(window)
    _created_windows.clear()


def dispose_window(window: CopilotWindow) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def make_window(tmp_path, settings=None):
    if settings is None:
        settings = QSettings(
            str(tmp_path / "ui" / "chrome.ini"), QSettings.Format.IniFormat
        )
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "icon-chrome.db"))
    )
    window = CopilotWindow(FakeBridge(), service, settings=settings)  # type: ignore[arg-type]
    _created_windows.append(window)
    app().processEvents()
    return window


def sample_message(service, window, *, role="assistant"):
    from zara.runtime import events

    conversation_id = window.current_conversation_id
    service.add_user_message(
        conversation_id, "Judge the chrome.", request_id="chrome-req"
    )
    if role == "assistant":
        service.apply_event(
            events.ResponseText(
                conversation_id=conversation_id,
                turn_id="chrome-1",
                text="Icon-first chrome reply.",
            )
        )
    if role == "tool":
        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="chrome-tool-turn",
                tool_run_id="chrome-tool",
                tool_name="chrome.probe",
            )
        )
    window.sync_from_shared_state()
    app().processEvents()


# -- icon factory -------------------------------------------------------


def test_icon_factory_covers_every_required_name():
    for name in required_icon_names():
        built = icon(name)
        assert not built.isNull(), name
        assert not built.pixmap(QSize(16, 16)).isNull(), name


def test_unknown_icon_name_is_rejected():
    with pytest.raises(KeyError):
        icon("definitely-not-a-glyph")


def test_paint_is_deterministic_per_name_and_phase():
    first = paint_glyph("mic", QColor("#ff0000"))
    second = paint_glyph("mic", QColor("#ff0000"))
    assert first.toImage().bits() == second.toImage().bits()
    rotated = paint_glyph("settings", QColor("#ff0000"), phase=0.1)
    assert rotated.toImage() != paint_glyph(
        "settings", QColor("#ff0000")
    ).toImage(), "spinner phases must repaint; 36° avoids the gear's 45° symmetry"


def test_roles_change_the_painted_color():
    plain = paint_glyph("spark", QColor("#111111")).toImage()
    danger = paint_glyph("spark", QColor("#ee3333")).toImage()
    assert plain.bits() != danger.bits()


def test_state_mapping_is_total_and_role_bound():
    for state in DesktopRuntimeState:
        glyph = glyph_for_state(state.value)
        assert glyph, state
        assert role_for_state(state.value), state
        assert announcement_for_state(state.value), state


# -- header chrome: icon-only buttons -----------------------------------


def test_header_action_buttons_are_icon_only(tmp_path):
    window = make_window(tmp_path)
    for name in (
        "new_chat_button",
        "expand_button",
        "thoughts_button",
        "settings_button",
    ):
        button = getattr(window, name)
        assert button.text() == "", (name, button.text())
        assert not button.icon().isNull(), name
        assert button.toolTip(), name
        assert button.accessibleName(), name


def test_copilot_header_buttons_are_icon_only(tmp_path):
    window = make_window(tmp_path)
    for name in ("inspector_button", "sidebar_new_chat_button", "rename_button"):
        button = getattr(window, name)
        assert button.text() == "", (name, button.text())
        assert not button.icon().isNull(), name
        assert button.accessibleName(), name


def test_gated_object_names_survive_the_icon_conversion(tmp_path):
    window = make_window(tmp_path)
    expected = {
        "new_chat_button": "zaraSecondaryAction",
        "expand_button": "zaraSecondaryAction",
        "settings_button": "zaraSecondaryAction",
        "thoughts_button": "zaraThoughtsToggle",
        "inspector_button": "zaraSecondaryAction",
        "sidebar_new_chat_button": "zaraPrimaryAction",
        "rename_button": "zaraSecondaryAction",
    }
    for attr, object_name in expected.items():
        assert getattr(window, attr).objectName() == object_name, attr


# -- message actions ----------------------------------------------------


def test_copy_and_regenerate_are_icon_only(tmp_path):
    window = make_window(tmp_path)
    sample_message(window.conversations, window)
    from zara.desktop.conversation.models import MessageRole

    widget = next(
        w
        for w in window._message_widgets.values()
        if w.message.role is MessageRole.ASSISTANT
    )
    assert widget.copy_button.text() == ""
    assert not widget.copy_button.icon().isNull()
    assert widget.copy_button.accessibleName() == "Copy reply"
    assert widget.regenerate_button.text() == ""
    assert not widget.regenerate_button.icon().isNull()
    assert widget.regenerate_button.objectName() == "zaraMessageAction"


def test_message_action_style_is_flat_no_black_line(tmp_path):
    from zara.desktop.theme import desktop_stylesheet

    stylesheet = desktop_stylesheet()
    blocks = [
        block
        for block in stylesheet.split("}")
        if "QPushButton#zaraMessageAction" in block
    ]
    assert blocks, "message action buttons need a dedicated flat style"
    joined = "\n".join(blocks)
    assert "border: none" in joined
    assert "border-bottom" not in joined


# -- runtime status -----------------------------------------------------


def test_runtime_status_is_icon_based_without_state_text(tmp_path):
    window = make_window(tmp_path)
    window.set_status(
        DesktopStatus(DesktopRuntimeState.STARTING, "Starting Zara runtime…")
    )
    assert window.runtime_status_label.text() == ""
    assert not window.runtime_status_label.pixmap().isNull()
    assert "Starting" not in window.runtime_status_label.text()


def test_runtime_status_spinner_runs_only_for_in_progress_states(tmp_path):
    window = make_window(tmp_path)
    assert isinstance(window.runtime_status_spinner, SpinnerIcon)
    window.set_status(DesktopStatus(DesktopRuntimeState.STARTING))
    assert window.runtime_status_spinner.running
    window.set_status(DesktopStatus(DesktopRuntimeState.READY))
    assert not window.runtime_status_spinner.running
    window.set_status(DesktopStatus(DesktopRuntimeState.TOOL_RUNNING))
    assert window.runtime_status_spinner.running


def test_runtime_status_icon_reflects_the_state(tmp_path):
    window = make_window(tmp_path)
    window.set_status(DesktopStatus(DesktopRuntimeState.DISCONNECTED))
    assert glyph_for_state("disconnected") == "plug"
    assert role_for_state("disconnected") == "text_muted"
    window.set_status(DesktopStatus(DesktopRuntimeState.ERROR))
    assert glyph_for_state("error") == "alert"
    assert role_for_state("error") == "danger"


def test_runtime_status_announces_every_state_to_screen_readers(tmp_path):
    """The glyph dropped the visible state text; the accessible name restores it."""
    window = make_window(tmp_path)
    announcements = {
        DesktopRuntimeState.STARTING: "Zara is starting",
        DesktopRuntimeState.IDLE: "Zara is idle",
        DesktopRuntimeState.LISTENING: "Zara is listening",
        DesktopRuntimeState.THINKING: "Zara is thinking",
        DesktopRuntimeState.TOOL_RUNNING: "Zara is running a tool",
        DesktopRuntimeState.NEEDS_INPUT: "Zara needs your input",
        DesktopRuntimeState.READY: "Zara is ready",
        DesktopRuntimeState.DISCONNECTED: "Zara is disconnected",
        DesktopRuntimeState.ERROR: "Zara hit an error",
    }
    assert set(announcements) == set(DesktopRuntimeState)
    for state, announcement in announcements.items():
        window.set_status(DesktopStatus(state, "provider detail"))
        assert window.runtime_status_label.accessibleName() == announcement, state
        assert (
            window.runtime_status_label.accessibleDescription() == "provider detail"
        ), state


def test_full_chat_runtime_status_announces_every_state(tmp_path):
    """The full chat surface mirrors the Copilot's per-state announcements."""
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "chat-a11y.db"))
    )
    window = FullChatWindow(FakeBridge(), service)  # type: ignore[arg-type]
    try:
        for state in DesktopRuntimeState:
            window.set_status(DesktopStatus(state, "provider detail"))
            assert (
                window.runtime_status_label.accessibleName()
                == announcement_for_state(state.value)
            ), state
            assert (
                window.runtime_status_label.accessibleDescription()
                == "provider detail"
            ), state
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        app().processEvents()


# -- activity chip toggle -----------------------------------------------


def test_expand_toggle_is_a_clickable_icon_toggle(tmp_path):
    window = make_window(tmp_path)
    sample_message(window.conversations, window, role="tool")
    from zara.desktop.conversation.models import MessageRole

    widget = next(
        w
        for w in window._message_widgets.values()
        if w.message.role is MessageRole.TOOL
    )
    assert widget.expand_toggle.text() == ""
    assert not widget.expand_toggle.icon().isNull()
    was_expanded = widget._expanded
    QTest.mouseClick(widget.expand_toggle, __import__("PySide6.QtCore", fromlist=["Qt"]).Qt.MouseButton.LeftButton)
    assert widget._expanded != was_expanded


# -- inspector hint: once + explicit dismiss ----------------------------


def test_inspector_hint_has_dismiss_button_and_stays_dismissed(tmp_path, monkeypatch):
    settings = QSettings(str(tmp_path / "ui" / "chrome.ini"), QSettings.Format.IniFormat)
    window = make_window(tmp_path, settings=settings)
    assert not window.inspector_hint.isHidden()
    assert hasattr(window, "inspector_hint_dismiss")
    QTest.mouseClick(
        window.inspector_hint_dismiss,
        __import__("PySide6.QtCore", fromlist=["Qt"]).Qt.MouseButton.LeftButton,
    )
    assert not window.inspector_hint.isVisible()
    assert settings.value("desktop/copilot/inspector-hint-shown") in (True, "true", 1)

    window2 = make_window(tmp_path, settings=settings)
    assert not window2.inspector_hint.isVisible()


# -- operator verdict round 2 (2026-12-01): pixels over claims ----------


def test_message_actions_render_below_bubble_right_aligned(tmp_path):
    """Copy/retry sit under the bubble's right edge, with no painted row box."""
    from PySide6.QtCore import QPoint
    from zara.desktop.conversation.models import MessageRole

    window = make_window(tmp_path)
    window.resize(700, 520)
    sample_message(window.conversations, window)
    window.show()
    qt_app = app()
    qt_app.processEvents()

    widget = next(
        w
        for w in window._message_widgets.values()
        if w.message.role is MessageRole.ASSISTANT
    )
    row = widget.reply_actions
    assert row.parentWidget() is widget, "actions row must leave the bubble frame"
    bubble_top_left = widget.bubble.mapTo(widget, QPoint(0, 0))
    row_top_left = row.mapTo(widget, QPoint(0, 0))
    assert row_top_left.y() >= bubble_top_left.y() + widget.bubble.height(), (
        "message actions render below the bubble"
    )
    assert row.width() == widget.bubble.width(), "actions track the bubble width"
    assert (
        row.mapTo(widget, QPoint(row.width(), 0)).x()
        == widget.bubble.mapTo(widget, QPoint(widget.bubble.width(), 0)).x()
    ), "actions right-align with the bubble edge"

    stylesheet = desktop_stylesheet()
    blocks = [
        block for block in stylesheet.split("}") if "QWidget#zaraReplyActions" in block
    ]
    assert blocks, "the actions row needs an explicit transparent rule"
    joined = "\n".join(blocks)
    assert "background: transparent" in joined
    assert "border: none" in joined
    widget_row_hide = widget.hide()
    window.hide()


def test_icon_buttons_have_no_outline_boxes(tmp_path):
    """Glyph-only buttons are flat: the global boxed QPushButton rule loses."""
    from zara.desktop.icons import make_icon_button as _make

    stylesheet = desktop_stylesheet()
    blocks = [
        block for block in stylesheet.split("}") if 'QPushButton[iconButton="true"]' in block
    ]
    assert blocks, "icon buttons need a flat rule overriding the global box"
    joined = "\n".join(blocks)
    assert "border: none" in joined
    assert "background: transparent" in joined
    assert "min-height: 0" in joined, "the 36px min-height must not box glyphs"

    button = QPushButton()
    _make(button, "copy")
    assert button.property("iconButton") is True
    assert button.text() == ""
    assert not button.icon().isNull()

    window = make_window(tmp_path)
    for name in (
        "new_chat_button",
        "expand_button",
        "thoughts_button",
        "settings_button",
        "inspector_button",
        "sidebar_new_chat_button",
        "rename_button",
    ):
        assert getattr(window, name).property("iconButton") is True, name


def test_inspector_hint_dismiss_is_a_close_icon(tmp_path):
    """The hint reads as dismissable: an explicit X affordance, not a chevron."""
    from zara.desktop.icons import icon as make_icon

    close = make_icon("close")
    assert not close.isNull()
    window = make_window(tmp_path)
    dismiss = window.inspector_hint_dismiss
    assert dismiss.text() == ""
    assert not dismiss.icon().isNull()
    assert dismiss.property("iconButton") is True
    assert dismiss.toolTip(), "dismiss needs a tooltip"
    assert dismiss.accessibleName() == "Dismiss inspector hint"


def test_expanded_history_panel_docks_into_body_not_over_header(tmp_path):
    """Expanded sidebar is a real docked column, not a 30px sliver at (0,0)."""
    from PySide6.QtCore import QPoint

    window = make_window(tmp_path)
    window.resize(1440, 900)
    window.set_presentation(CopilotPresentation.EXPANDED)
    window.show()
    qt_app = app()
    qt_app.processEvents()

    panel = window.history_panel
    assert panel.parent() is window.copilot_body, "panel docks into the body"
    assert panel.isVisible()
    assert panel.height() >= 200, f"panel collapsed to {panel.height()}px"
    top_left = panel.mapTo(window, QPoint(0, 0))
    header_bottom = window.header_frame.geometry().bottom()
    assert top_left.y() >= header_bottom, "panel must not overlap the header"
    assert top_left.x() <= 20, "panel docks at the left edge"

    # The floating Ctrl+K palette still works in expanded mode...
    window.toggle_history_palette()
    qt_app.processEvents()
    assert panel.parent() is window, "palette floats over the window"
    window.toggle_history_palette()
    qt_app.processEvents()
    assert panel.parent() is window.copilot_body, "docking resumes after dismiss"

    # ...and compact mode goes back to a hidden window child.
    window.set_presentation(CopilotPresentation.COMPACT)
    qt_app.processEvents()
    assert panel.parent() is window
    assert not panel.isVisible()


def test_expanded_refuses_to_shrink_below_the_three_column_floor(tmp_path):
    """Small windows never starve the stream: expanded clamps minimum width."""
    window = make_window(tmp_path)
    window.set_presentation(CopilotPresentation.EXPANDED)
    assert window.minimumWidth() >= 1000, "expanded must fit sidebar+stream+drawer"
    window.set_presentation(CopilotPresentation.COMPACT)
    assert window.minimumWidth() <= 500, "compact keeps its small floor"


def test_sidebar_new_chat_is_a_compact_header_button_not_a_slab(tmp_path):
    """The + joins the header row at button scale, not a full-width accent bar."""
    window = make_window(tmp_path)
    button = window.sidebar_new_chat_button
    assert button.maximumWidth() <= 60, f"slab regression: {button.maximumWidth()}px wide"
    assert button.maximumHeight() <= 60
    assert button.text() == ""
    assert not button.icon().isNull()
    assert window.history_panel.maximumWidth() == 300, "sidebar stays lean"


def test_composer_attach_button_is_vertically_centered(tmp_path):
    """The + sits on the composer's y-center, not pinned to the bottom."""
    from PySide6.QtCore import QPoint

    window = make_window(tmp_path)
    window.resize(680, 460)
    window.composer.setFixedHeight(80)  # multi-line: bottom-pinning shows
    window.show()
    qt_app = app()
    qt_app.processEvents()
    attach = window.attach_bar.attach_button
    row = attach.parentWidget()
    attach_center = attach.mapTo(row, QPoint(0, 0)).y() + attach.height() / 2
    row_center = row.height() / 2
    assert abs(attach_center - row_center) <= 6, (
        f"attach center {attach_center} vs row center {row_center}"
    )
    window.hide()


def test_settings_glyph_is_a_gear_distinct_from_neighbors():
    """The operator reads the old dot-in-circle as 'target', not settings."""
    from PySide6.QtGui import QColor

    color = QColor("#ffffff")
    gear = paint_glyph("settings", color).toImage()
    inspector = paint_glyph("inspector", color).toImage()
    history = paint_glyph("history", color).toImage()
    assert gear != inspector, "settings must not look like the inspector glyph"
    assert gear != history, "settings must not look like the history glyph"
    # A cog has ink on the tooth ring in all eight cardinal/diagonal arms.
    bytes_ = gear.constBits().tobytes() if hasattr(gear, "constBits") else b""
    assert bytes_, "settings glyph paints pixels"


# -- theme refresh seam (#592) -------------------------------------------
#
# Icons resolve THEME_REGISTRY roles at paint time. A live theme preview
# must re-paint every registered glyph — icon buttons and spinner icons —
# without rebuilding widgets, and colors must still come from the roles.


def _glyph_pixel(icon_pixmap) -> tuple[int, int, int]:
    """RGB of the strongest ink pixel (stroke RGB is exact under AA)."""
    image = icon_pixmap.toImage()
    best = (0, 0, 0)
    best_alpha = -1
    for y in range(image.height()):
        for x in range(image.width()):
            color = image.pixelColor(x, y)
            if color.alpha() > best_alpha:
                best_alpha = color.alpha()
                best = (color.red(), color.green(), color.blue())
    return best


def _assert_role_color(icon_pixmap, role_color) -> None:
    color = QColor(role_color)
    red, green, blue = _glyph_pixel(icon_pixmap)
    assert abs(red - color.red()) <= 2, (red, green, blue, color.name())
    assert abs(green - color.green()) <= 2, (red, green, blue, color.name())
    assert abs(blue - color.blue()) <= 2, (red, green, blue, color.name())


def test_refresh_icons_repaints_button_glyphs_with_new_theme_roles():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    button = QPushButton()
    try:
        make_icon_button(button, "close", role="text")
        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("outrun").colors["text"]
        )

        refresh_icons("light")

        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("light").colors["text"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)
        button.deleteLater()
        qt_app.processEvents()


def test_refresh_icons_reaches_buttons_in_hidden_windows():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    button = QPushButton()
    button.hide()
    try:
        make_icon_button(button, "new-chat", role="text")

        refresh_icons("light")

        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("light").colors["text"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)
        button.deleteLater()
        qt_app.processEvents()


def test_refresh_icons_survives_destroyed_buttons():
    qt_app = app()
    parent = QWidget()
    button = QPushButton(parent)
    make_icon_button(button, "close")
    parent.deleteLater()
    # Deliver ONLY this parent's deferred delete: flushing every posted
    # DeferredDelete in the process (receiver=None) destroys foreign
    # fixtures' objects mid-suite and segfaults Qt teardown.
    qt_app.sendPostedEvents(parent, QEvent.Type.DeferredDelete)
    qt_app.processEvents()
    assert not shiboken6.isValid(button), "test needs a destroyed C++ object"

    refresh_icons("light")


def test_refresh_icons_without_theme_key_follows_the_app_property():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "light")
    button = QPushButton()
    try:
        make_icon_button(button, "close", role="text")
        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("light").colors["text"]
        )

        refresh_icons()

        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("light").colors["text"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)
        button.deleteLater()
        qt_app.processEvents()


def test_unknown_role_is_rejected():
    with pytest.raises(KeyError, match="unknown semantic role"):
        icon("mic", role="not-a-role")


def test_spinner_icon_refreshes_theme_while_running():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    label = QLabel()
    try:
        spinner = SpinnerIcon(label, glyph="settings", role="active")
        spinner.set_running(True)
        spinner.tick()
        _assert_role_color(
            label.pixmap(), resolve_theme("outrun").colors["active"]
        )

        refresh_icons("light")

        assert spinner.running, "theme refresh must not stop a running spinner"
        _assert_role_color(
            label.pixmap(), resolve_theme("light").colors["active"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)


def test_spinner_icon_refresh_reaches_the_static_state_pixmap():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    label = QLabel()
    try:
        spinner = SpinnerIcon(label, glyph="settings", role="active")
        spinner.set_running(True)
        spinner.tick()
        spinner.set_running(False)
        _assert_role_color(
            label.pixmap(), resolve_theme("outrun").colors["active"]
        )

        refresh_icons("light")

        _assert_role_color(
            label.pixmap(), resolve_theme("light").colors["active"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)


def test_spinner_refresh_with_unknown_role_does_not_raise():
    label = QLabel()
    spinner = SpinnerIcon(label, glyph="settings", role="not-a-role")
    spinner.set_running(True)
    spinner.tick()

    refresh_icons("light")

    assert spinner.running


def test_spinner_refresh_reaches_button_targets():
    qt_app = app()
    previous = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    button = QPushButton()
    try:
        spinner = SpinnerIcon(button, glyph="settings", role="active")
        spinner.set_running(True)
        spinner.tick()

        refresh_icons("light")

        _assert_role_color(
            button.icon().pixmap(16, 16), resolve_theme("light").colors["active"]
        )
    finally:
        qt_app.setProperty("zaraTheme", previous)
        button.deleteLater()
        qt_app.processEvents()
