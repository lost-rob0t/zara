from __future__ import annotations

import concurrent.futures
import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import QObject, Signal
from PySide6.QtGui import QColor, QPalette
from PySide6.QtWidgets import QApplication, QTextBrowser

import zara.desktop.app as desktop_app
from zara.database import DatabaseManager
from zara.desktop.chat_widgets import ChatComposer, MessageWidget
from zara.desktop.controller import DesktopController
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRecord,
    MessageRole,
    MessageStatus,
)
from zara.desktop.theme import MIN_TEXT_CONTRAST, apply_readable_palette, contrast_ratio, repair_palette
from zara.desktop.theme import (
    SIGNAL_CABIN_COLORS,
    THEME_REGISTRY,
    apply_desktop_theme,
    build_theme_palette,
    build_signal_cabin_palette,
    desktop_stylesheet,
    resolve_theme,
)
from zara.runtime import events
from zara.runtime.commands import CommandReceipt

_GROUPS = (
    QPalette.ColorGroup.Active,
    QPalette.ColorGroup.Inactive,
    QPalette.ColorGroup.Disabled,
)

_PAIRS = (
    (QPalette.ColorRole.WindowText, QPalette.ColorRole.Window),
    (QPalette.ColorRole.Text, QPalette.ColorRole.Base),
    (QPalette.ColorRole.ButtonText, QPalette.ColorRole.Button),
    (QPalette.ColorRole.PlaceholderText, QPalette.ColorRole.Base),
    (QPalette.ColorRole.HighlightedText, QPalette.ColorRole.Highlight),
    (QPalette.ColorRole.ToolTipText, QPalette.ColorRole.ToolTipBase),
)


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def set_pair(
    palette: QPalette,
    foreground_role: QPalette.ColorRole,
    background_role: QPalette.ColorRole,
    foreground: str,
    background: str,
) -> None:
    for group in _GROUPS:
        palette.setColor(group, foreground_role, QColor(foreground))
        palette.setColor(group, background_role, QColor(background))


def assert_readable(palette: QPalette) -> None:
    for group in _GROUPS:
        for foreground_role, background_role in _PAIRS:
            ratio = contrast_ratio(
                palette.color(group, foreground_role),
                palette.color(group, background_role),
            )
            assert ratio >= MIN_TEXT_CONTRAST


def test_readable_palette_is_preserved():
    source = QPalette()
    for foreground_role, background_role in _PAIRS:
        set_pair(source, foreground_role, background_role, "black", "white")

    repaired = repair_palette(source)

    for group in _GROUPS:
        for foreground_role, background_role in _PAIRS:
            assert repaired.color(group, foreground_role) == source.color(group, foreground_role)
            assert repaired.color(group, background_role) == source.color(group, background_role)


def test_white_on_white_foregrounds_are_repaired():
    source = QPalette()
    for foreground_role, background_role in _PAIRS:
        set_pair(source, foreground_role, background_role, "white", "white")

    repaired = repair_palette(source)

    assert_readable(repaired)
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.WindowText) == QColor("black")
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.Text) == QColor("black")
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.ButtonText) == QColor("black")


def test_black_on_black_foregrounds_are_repaired():
    source = QPalette()
    for foreground_role, background_role in _PAIRS:
        set_pair(source, foreground_role, background_role, "black", "black")

    repaired = repair_palette(source)

    assert_readable(repaired)
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.WindowText) == QColor("white")
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.Text) == QColor("white")
    assert repaired.color(QPalette.ColorGroup.Active, QPalette.ColorRole.ButtonText) == QColor("white")


def test_palette_repair_is_idempotent():
    source = QPalette()
    for foreground_role, background_role in _PAIRS:
        set_pair(source, foreground_role, background_role, "white", "white")

    once = repair_palette(source)
    twice = repair_palette(once)

    for group in _GROUPS:
        for foreground_role, background_role in _PAIRS:
            assert twice.color(group, foreground_role) == once.color(group, foreground_role)
            assert twice.color(group, background_role) == once.color(group, background_role)


def test_signal_cabin_palette_uses_semantic_colors_with_readable_text():
    palette = build_signal_cabin_palette()

    assert palette.color(QPalette.ColorRole.Window) == QColor(SIGNAL_CABIN_COLORS["ground"])
    assert palette.color(QPalette.ColorRole.Base) == QColor(SIGNAL_CABIN_COLORS["panel_deep"])
    assert palette.color(QPalette.ColorRole.Highlight) == QColor(SIGNAL_CABIN_COLORS["ready"])
    assert_readable(palette)


def test_theme_registry_contains_requested_complete_themes():
    assert list(THEME_REGISTRY) == [
        "outrun",
        "starintel",
        "midnight",
        "terminal",
        "light",
        "signal-cabin",
        "dotfiles-outrun",
        "nord",
        "dracula",
        "chatgpt-neutral",
    ]
    assert THEME_REGISTRY["dotfiles-outrun"].colors["ground"] == "#170C32"
    assert THEME_REGISTRY["dotfiles-outrun"].colors["primary"] == "#2DE2E6"
    assert THEME_REGISTRY["nord"].colors["ground"] == "#2E3440"
    assert THEME_REGISTRY["dracula"].colors["ground"] == "#282A36"
    assert THEME_REGISTRY["chatgpt-neutral"].colors["ground"] == "#FFFFFF"


def test_every_theme_builds_a_readable_palette_and_scoped_stylesheet():
    for key, theme in THEME_REGISTRY.items():
        palette = build_theme_palette(key)
        assert palette.color(QPalette.ColorRole.Window) == QColor(theme.colors["ground"])
        assert_readable(palette)
        stylesheet = desktop_stylesheet(key)
        assert theme.colors["ground"] in stylesheet
        assert "QWidget#zaraSettings" in stylesheet
        assert 'QPushButton#zaraComposerAction[actionMode="stop"]' in stylesheet


def test_unknown_theme_falls_back_to_outrun():
    assert build_theme_palette("missing") == build_theme_palette("outrun")
    assert desktop_stylesheet("missing") == desktop_stylesheet("outrun")


def test_signal_cabin_stylesheet_covers_the_complete_copilot_surface():
    stylesheet = desktop_stylesheet()

    for selector in (
        "QWidget#zaraQuickCopilot",
        "QWidget#zaraFullChat",
        "QFrame#zaraMessage",
        "QFrame#zaraComposerShell",
        "QListWidget#zaraConversationHistory",
        "QPushButton#zaraPrimaryAction",
        "QPushButton#zaraPrimaryAction:disabled",
        "QPushButton#zaraDangerAction",
        "QScrollBar:vertical",
        # Prolog inspector drawer (calm-console): styled from existing roles.
        "QWidget#zaraPrologInspector",
        "QLabel#zaraInspectorHint",
        "QLabel#zaraInspectorQueryStatus",
    ):
        assert selector in stylesheet

    for theme_key in THEME_REGISTRY:
        themed = desktop_stylesheet(theme_key)
        assert "QWidget#zaraPrologInspector {" in themed
        assert "QLabel#zaraInspectorQueryStatus" in themed
    assert "#7C3AED" not in stylesheet.upper()
    assert "QWidget#zaraMessageContainer" in stylesheet
    assert "QTextBrowser#zaraMessageBody" in stylesheet
    assert "QFrame#zaraMessageBubble" in stylesheet
    assert 'QFrame#zaraMessageBubble[messageRole="user"]' in stylesheet
    assert 'QFrame#zaraMessageBubble[messageKind="activity"]' in stylesheet
    message_rule = stylesheet.split("QFrame#zaraMessage {", 1)[1].split("}", 1)[0]
    container_rule = stylesheet.split("QWidget#zaraMessageContainer {", 1)[1].split("}", 1)[0]
    assert "border-top" not in message_rule
    assert "border-left" not in container_rule


def test_plugin_tool_messages_use_generic_activity_bubbles():
    qt_app = app()
    message = MessageWidget(
        MessageRecord(
            id="plugin-tool-message",
            conversation_id="conversation-1",
            sequence=1,
            role=MessageRole.TOOL,
            content="calendar.sync: running",
            status=MessageStatus.STREAMING,
            created_at="2026-09-15T00:00:00Z",
            updated_at="2026-09-15T00:00:00Z",
            tool_run_id="plugin-run-1",
        )
    )
    try:
        assert message.bubble.property("messageKind") == "activity"
        assert message.role_label.text() == "calendar.sync"
        assert message.status_label.text() == "Running"
        assert "running" in message.body_text
    finally:
        message.deleteLater()
        qt_app.processEvents()


def test_message_labels_remain_readable_against_bubbles_in_every_theme():
    qt_app = app()
    original_palette = QPalette(qt_app.palette())
    original_stylesheet = qt_app.styleSheet()
    try:
        for theme_key in THEME_REGISTRY:
            apply_desktop_theme(qt_app, theme_key)
            message = MessageWidget(
                MessageRecord(
                    id=f"message-{theme_key}",
                    conversation_id="conversation-1",
                    sequence=1,
                    role=MessageRole.ASSISTANT,
                    content="Readable assistant message",
                    status=MessageStatus.STREAMING,
                    created_at="2026-09-15T00:00:00Z",
                    updated_at="2026-09-15T00:00:00Z",
                )
            )
            message.show()
            qt_app.processEvents()
            assert message.bubble.property("bubblePolicy") == "column"
            # The assistant column has no bubble panel: its labels render
            # directly on the chat surface, so readability is measured
            # against the app palette ground instead of a bubble.
            assert (
                contrast_ratio(
                    message.role_label.palette().color(QPalette.ColorRole.WindowText),
                    qt_app.palette().color(QPalette.ColorRole.Window),
                )
                >= MIN_TEXT_CONTRAST
            )
            message.deleteLater()
            qt_app.processEvents()
            bubble_message = MessageWidget(
                MessageRecord(
                    id=f"bubble-{theme_key}",
                    conversation_id="conversation-1",
                    sequence=2,
                    role=MessageRole.TOOL,
                    content="calendar.sync: running",
                    status=MessageStatus.STREAMING,
                    created_at="2026-09-15T00:00:00Z",
                    updated_at="2026-09-15T00:00:00Z",
                )
            )
            bubble_message.show()
            qt_app.processEvents()
            assert (
                contrast_ratio(
                    bubble_message.role_label.palette().color(QPalette.ColorRole.WindowText),
                    bubble_message.bubble.palette().color(QPalette.ColorRole.Window),
                )
                >= MIN_TEXT_CONTRAST
            )
            bubble_message.deleteLater()
            qt_app.processEvents()
    finally:
        qt_app.setPalette(original_palette)
        qt_app.setStyleSheet(original_stylesheet)


def test_apply_desktop_theme_installs_selected_palette_and_stylesheet():
    qt_app = app()
    original_palette = QPalette(qt_app.palette())
    original_stylesheet = qt_app.styleSheet()

    try:
        palette = apply_desktop_theme(qt_app, "dracula")

        assert palette.color(QPalette.ColorRole.Window) == QColor("#282A36")
        assert qt_app.styleSheet() == desktop_stylesheet("dracula")
        assert qt_app.property("zaraTheme") == "dracula"
        assert_readable(qt_app.palette())
    finally:
        qt_app.setPalette(original_palette)
        qt_app.setStyleSheet(original_stylesheet)


def test_chat_widgets_inherit_repaired_text_and_base_colors():
    qt_app = app()
    original = QPalette(qt_app.palette())
    broken = QPalette(original)
    set_pair(broken, QPalette.ColorRole.WindowText, QPalette.ColorRole.Window, "white", "white")
    set_pair(broken, QPalette.ColorRole.Text, QPalette.ColorRole.Base, "white", "white")
    qt_app.setPalette(broken)
    apply_readable_palette(qt_app)

    composer = ChatComposer()
    # The palette-inheritance assertion needs a widget that owns a painted
    # surface: tool activity bubbles resolve their panel background and
    # label colors coherently (theme QSS when a stylesheet is active,
    # repaired palette otherwise). Assistant columns have no bubble surface
    # (#444), so their labels float on the app ground and are covered by
    # the every-theme readability test.
    message = MessageWidget(
        MessageRecord(
            id="message-1",
            conversation_id="conversation-1",
            sequence=1,
            role=MessageRole.TOOL,
            content="calendar.sync: synced 3 events",
            status=MessageStatus.COMPLETE,
            created_at="2026-08-13T00:00:00Z",
            updated_at="2026-08-13T00:00:00Z",
        )
    )
    browser = message.findChild(QTextBrowser)

    try:
        composer_palette = composer.palette()
        assert (
            contrast_ratio(
                composer_palette.color(QPalette.ColorRole.Text),
                composer_palette.color(QPalette.ColorRole.Base),
            )
            >= MIN_TEXT_CONTRAST
        )
        assert browser is not None
        browser_palette = browser.palette()
        assert (
            contrast_ratio(
                browser_palette.color(QPalette.ColorRole.Text),
                browser_palette.color(QPalette.ColorRole.Base),
            )
            >= MIN_TEXT_CONTRAST
        )
        message_palette = message.role_label.palette()
        bubble_palette = message.bubble.palette()
        assert (
            contrast_ratio(
                message_palette.color(QPalette.ColorRole.WindowText),
                bubble_palette.color(QPalette.ColorRole.Window),
            )
            >= MIN_TEXT_CONTRAST
        )
    finally:
        composer.deleteLater()
        message.deleteLater()
        qt_app.setPalette(original)
        qt_app.processEvents()


def test_streaming_message_refresh_replaces_its_body_immediately():
    qt_app = app()
    message = MessageWidget(
        MessageRecord(
            id="message-stream",
            conversation_id="conversation-1",
            sequence=1,
            role=MessageRole.ASSISTANT,
            content="first partial",
            status=MessageStatus.STREAMING,
            created_at="2026-08-13T00:00:00Z",
            updated_at="2026-08-13T00:00:00Z",
        )
    )
    try:
        message.set_message(
            MessageRecord(
                id="message-stream",
                conversation_id="conversation-1",
                sequence=1,
                role=MessageRole.ASSISTANT,
                content="replacement partial",
                status=MessageStatus.STREAMING,
                created_at="2026-08-13T00:00:00Z",
                updated_at="2026-08-13T00:00:01Z",
            )
        )
        qt_app.processEvents()

        bodies = message.findChildren(QTextBrowser)
        assert len(bodies) == 1
        assert "replacement partial" in bodies[0].toPlainText()
    finally:
        message.deleteLater()


def test_create_application_repairs_palette_before_controller_construction(monkeypatch):
    qt_app = app()
    controller_attr = "_zara_desktop_controller"
    if hasattr(qt_app, controller_attr):
        delattr(qt_app, controller_attr)

    original = QPalette(qt_app.palette())
    original_app_name = qt_app.applicationName()
    original_org_name = qt_app.organizationName()
    broken = QPalette(original)
    set_pair(broken, QPalette.ColorRole.WindowText, QPalette.ColorRole.Window, "white", "white")
    set_pair(broken, QPalette.ColorRole.Text, QPalette.ColorRole.Base, "white", "white")
    set_pair(broken, QPalette.ColorRole.ButtonText, QPalette.ColorRole.Button, "white", "white")
    qt_app.setPalette(broken)
    seen: dict[str, float] = {}

    class FakeBridge:
        def __init__(self, host, parent=None) -> None:
            self.host = host
            self.parent = parent

    class FakeController:
        def __init__(self, qt_application, host, bridge, **kwargs) -> None:
            palette = qt_application.palette()
            seen["window"] = contrast_ratio(
                palette.color(QPalette.ColorRole.WindowText),
                palette.color(QPalette.ColorRole.Window),
            )
            seen["text"] = contrast_ratio(
                palette.color(QPalette.ColorRole.Text),
                palette.color(QPalette.ColorRole.Base),
            )
            seen["button"] = contrast_ratio(
                palette.color(QPalette.ColorRole.ButtonText),
                palette.color(QPalette.ColorRole.Button),
            )
            self.host = host
            self.bridge = bridge

    monkeypatch.setattr(desktop_app, "QtRuntimeBridge", FakeBridge)
    monkeypatch.setattr(desktop_app, "DesktopController", FakeController)

    try:
        result_app, _controller = desktop_app.create_application([], host=object())
        assert result_app is qt_app
        assert seen["window"] >= MIN_TEXT_CONTRAST
        assert seen["text"] >= MIN_TEXT_CONTRAST
        assert seen["button"] >= MIN_TEXT_CONTRAST
    finally:
        if hasattr(qt_app, controller_attr):
            delattr(qt_app, controller_attr)
        qt_app.setApplicationName(original_app_name)
        qt_app.setOrganizationName(original_org_name)
        qt_app.setPalette(original)


class _FakeBridge(QObject):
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

    def close(self) -> None:
        pass


class _FakeHost:
    def start(self):
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future

    def shutdown(self, reason=""):
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(None)
        return future


class _FakeTray(QObject):
    toggle_requested = Signal()
    restart_requested = Signal()
    diagnostics_requested = Signal()
    quit_requested = Signal()

    def __init__(self) -> None:
        super().__init__()
        self.hide_calls = 0

    def show_if_available(self) -> bool:
        return False

    def set_status(self, status) -> None:
        pass

    def hide(self) -> None:
        self.hide_calls += 1


def _make_theme_controller(tmp_path):
    qt_app = app()
    bridge = _FakeBridge()
    tray = _FakeTray()
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "theme-preview.db"))
    )
    controller = DesktopController(
        qt_app,
        _FakeHost(),  # type: ignore[arg-type]
        bridge,  # type: ignore[arg-type]
        tray_factory=lambda: tray,  # type: ignore[arg-type]
        conversation_service=service,
    )
    qt_app.processEvents()
    return qt_app, controller, bridge, service


def _dispose_theme_controller(controller: DesktopController) -> None:
    controller.bridge.close()
    controller.tray.hide()
    controller.window.prepare_for_quit()
    controller.window.close()
    controller.window.deleteLater()
    controller.setParent(None)
    controller.deleteLater()


def test_controller_theme_preview_re_renders_live_chat_code_blocks(tmp_path):
    qt_app, controller, bridge, service = _make_theme_controller(tmp_path)
    original_palette = QPalette(qt_app.palette())
    original_stylesheet = qt_app.styleSheet()
    previous_theme = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    try:
        conversation_id = controller.window.current_conversation_id
        controller.window.composer.setPlainText("show code")
        controller.window.submit_current_text()
        submit = bridge.commands[-1]
        bridge.command_completed.emit(
            CommandReceipt(request_id=submit.request_id, turn_id="turn-theme")
        )
        qt_app.processEvents()

        bridge.runtime_event.emit(
            SimpleNamespace(
                event=events.AssistantStarted(
                    conversation_id=conversation_id,
                    turn_id="turn-theme",
                )
            )
        )
        bridge.runtime_event.emit(
            SimpleNamespace(
                event=events.AssistantDelta(
                    conversation_id=conversation_id,
                    turn_id="turn-theme",
                    text='Look:\n\n```python\nx = "hi"\n```\n',
                )
            )
        )
        qt_app.processEvents()

        state = service.get_state(conversation_id)
        assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-theme")
        widget = controller.window.message_widgets[assistant.id]
        assert len(widget.code_bodies) == 1
        dark_html = widget.code_bodies[0].toHtml().lower()
        assert "#ffd166" in dark_html  # outrun active renders the string

        controller.apply_theme("light")
        qt_app.processEvents()

        assert len(widget.code_bodies) == 1
        light_html = widget.code_bodies[0].toHtml().lower()
        assert "#8a5a00" in light_html
        assert "#ffd166" not in light_html
        assert controller.window.message_widgets[assistant.id] is widget
        assert qt_app.property("zaraTheme") == "light"
    finally:
        _dispose_theme_controller(controller)
        qt_app.setPalette(original_palette)
        qt_app.setStyleSheet(original_stylesheet)
        qt_app.setProperty("zaraTheme", previous_theme)
        qt_app.processEvents()


def _icon_glyph_pixel(button) -> tuple[int, int, int]:
    """RGB of the strongest ink pixel; stroke RGB is exact under AA."""
    image = button.icon().pixmap(16, 16).toImage()
    best = (0, 0, 0)
    best_alpha = -1
    for y in range(image.height()):
        for x in range(image.width()):
            color = image.pixelColor(x, y)
            if color.alpha() > best_alpha:
                best_alpha = color.alpha()
                best = (color.red(), color.green(), color.blue())
    return best


def _assert_icon_role_color(button, role_color) -> None:
    color = QColor(role_color)
    red, green, blue = _icon_glyph_pixel(button)
    assert abs(red - color.red()) <= 2, (red, green, blue, color.name())
    assert abs(green - color.green()) <= 2, (red, green, blue, color.name())
    assert abs(blue - color.blue()) <= 2, (red, green, blue, color.name())


def test_controller_theme_preview_repaints_icon_glyphs(tmp_path):
    """#592: painted icon glyphs follow the previewed theme like QSS chrome."""
    qt_app, controller, bridge, service = _make_theme_controller(tmp_path)
    original_palette = QPalette(qt_app.palette())
    original_stylesheet = qt_app.styleSheet()
    previous_theme = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "outrun")
    try:
        button = controller.window.settings_button
        _assert_icon_role_color(
            button, resolve_theme("outrun").colors["text"]
        )

        controller.apply_theme("light")
        qt_app.processEvents()

        _assert_icon_role_color(
            button, resolve_theme("light").colors["text"]
        )
        assert button.text() == ""
        assert button.objectName() == "zaraSecondaryAction"
        assert qt_app.property("zaraTheme") == "light"
    finally:
        _dispose_theme_controller(controller)
        qt_app.setPalette(original_palette)
        qt_app.setStyleSheet(original_stylesheet)
        qt_app.setProperty("zaraTheme", previous_theme)
        qt_app.processEvents()
