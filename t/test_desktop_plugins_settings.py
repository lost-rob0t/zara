"""Desktop settings Plugins page contract (issue #655).

The page is a read-only projection of the canonical plugin catalog. It
must expose health, capabilities, and config entry points without ever
rendering configuration values.
"""

from __future__ import annotations

import concurrent.futures
import logging
import os
from types import SimpleNamespace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop import controller as desktop_controller
from zara.desktop.controller import DesktopController
from zara.desktop.windows import SettingsWindow
from zara.plugins import PluginDiagnostic, PluginState
from zara.plugins.catalog import PluginCatalogHealth, build_plugin_catalog
from zara.runtime.commands import PluginCatalogReceipt, RequestPluginCatalog


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_window(tmp_path, *, catalog_provider=None):
    app()
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir()
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    window = SettingsWindow(
        ZaraConfig(str(config_path)),
        catalog_provider=catalog_provider,
    )
    return window


def dispose(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    app().processEvents()


def sample_catalog():
    return build_plugin_catalog(
        (
            PluginDiagnostic(
                name="weather",
                version="1.0",
                plugin_type="service",
                state=PluginState.RUNNING,
                tools=("weather_lookup",),
            ),
            PluginDiagnostic(
                name="discord",
                version="2.0",
                plugin_type="service",
                state=PluginState.DISABLED,
            ),
            PluginDiagnostic(
                name="smartthings",
                version="3.0",
                plugin_type="service",
                state=PluginState.UNAVAILABLE,
                error="provider.missing",
            ),
        ),
        configuration_provider=lambda name: {
            "enabled": name == "weather",
            "compose_capabilities": (),
            "token": "sk-secret-desktop-token",
        },
    )


def categories(window) -> list[str]:
    return [
        window.category_list.item(index).text()
        for index in range(window.category_list.count())
    ]


def test_plugins_category_exists(tmp_path):
    window = make_window(tmp_path, catalog_provider=sample_catalog)
    try:
        assert "Plugins" in categories(window)
    finally:
        dispose(window)


def test_plugins_page_renders_catalog_without_secrets(tmp_path):
    window = make_window(tmp_path, catalog_provider=sample_catalog)
    try:
        index = categories(window).index("Plugins")
        window.category_list.setCurrentRow(index)
        app().processEvents()
        page = window.stack.currentWidget()
        rendered = pagegrab(page)
        assert "weather" in rendered
        assert "discord" in rendered
        assert "smartthings" in rendered
        assert "plugins.weather" in rendered
        assert "sk-secret-desktop-token" not in rendered
        assert "ready" in rendered
        assert "disabled" in rendered
        assert "unavailable" in rendered
        assert "provider.missing" in rendered
    finally:
        dispose(window)


def test_plugins_page_reports_runtime_unavailable_without_provider(tmp_path):
    window = make_window(tmp_path, catalog_provider=None)
    try:
        index = categories(window).index("Plugins")
        window.category_list.setCurrentRow(index)
        app().processEvents()
        rendered = pagegrab(window.stack.currentWidget())
        assert "unavailable" in rendered.lower()
        assert "runtime" in rendered.lower()
    finally:
        dispose(window)


def test_plugins_page_survives_provider_failure_and_refreshes(tmp_path):
    calls = []
    calls.append(0)

    def flaky_provider():
        calls[0] += 1
        if calls[0] == 1:
            raise RuntimeError("host not ready")
        return sample_catalog()

    window = make_window(tmp_path, catalog_provider=flaky_provider)
    try:
        index = categories(window).index("Plugins")
        window.category_list.setCurrentRow(index)
        app().processEvents()
        rendered = pagegrab(window.stack.currentWidget())
        assert "unavailable" in rendered.lower()

        window.refresh_plugins_page()
        app().processEvents()
        rendered = pagegrab(window.stack.currentWidget())
        assert "weather" in rendered
        assert calls[0] == 2
    finally:
        dispose(window)


def pagegrab(widget) -> str:
    from PySide6.QtWidgets import QLabel, QTableWidget, QTextBrowser

    parts: list[str] = []
    for label in widget.findChildren(QLabel):
        parts.append(label.text())
    for table in widget.findChildren(QTableWidget):
        for row in range(table.rowCount()):
            for column in range(table.columnCount()):
                item = table.item(row, column)
                if item is not None:
                    parts.append(item.text())
    for browser in widget.findChildren(QTextBrowser):
        parts.append(browser.toPlainText())
    return "\n".join(parts)


class ProviderFakeTray(QObject):
    toggle_requested = Signal()
    quick_requested = Signal()
    settings_requested = Signal()
    restart_requested = Signal()
    diagnostics_requested = Signal()
    quit_requested = Signal()

    def __init__(self) -> None:
        super().__init__()
        self.quit_action = SimpleNamespace(setEnabled=lambda enabled: None)

    def show_if_available(self) -> bool:
        return False

    def set_status(self, status) -> None:
        pass

    def hide(self) -> None:
        pass


class ProviderFakeWindow(QObject):
    restart_requested = Signal()
    diagnostics_requested = Signal()

    def __init__(self) -> None:
        super().__init__()
        self.toggle_count = 0

    def set_status(self, status) -> None:
        pass

    def show_raised(self) -> None:
        pass

    def toggle_visibility(self) -> None:
        self.toggle_count += 1


class ProviderFakeBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self, service) -> None:
        super().__init__()
        self.host = service
        self.commands = []


def completed(value=None):
    future: concurrent.futures.Future = concurrent.futures.Future()
    future.set_result(value)
    return future


def make_provider_controller(service, *, client=None):
    qt_app = app()
    bridge = ProviderFakeBridge(service)
    controller = DesktopController(
        qt_app,
        client if client is not None else service,
        bridge,
        tray_factory=ProviderFakeTray,
        window_factory=lambda: ProviderFakeWindow(),
    )
    return qt_app, controller, bridge


def dispose_controller(controller) -> None:
    controller.setParent(None)
    controller.deleteLater()
    app().processEvents()


def open_plugins_page(window):
    index = categories(window).index("Plugins")
    window.category_list.setCurrentRow(index)
    app().processEvents()
    return window.stack.currentWidget()


def weather_entry():
    return next(entry for entry in sample_catalog().entries if entry.name == "weather")


def test_plugins_page_shows_real_error_message_and_logs_traceback(tmp_path, caplog):
    def broken_provider():
        raise AttributeError(
            "'ZaraDaemonClient' object has no attribute 'plugin_catalog'"
        )

    window = make_window(tmp_path, catalog_provider=broken_provider)
    try:
        page = open_plugins_page(window)
        window.refresh_plugins_page()
        app().processEvents()
        rendered = pagegrab(page)
        assert "AttributeError" in rendered
        assert "no attribute 'plugin_catalog'" in rendered
        tracebacks = [
            record
            for record in caplog.records
            if record.name == "zara.desktop.windows.settings" and record.exc_info
        ]
        assert tracebacks, "settings module must log the provider traceback"
    finally:
        dispose(window)


def test_plugins_page_renders_entries_missing_optional_fields(tmp_path):
    good = weather_entry()
    bare = SimpleNamespace(
        name="bare",
        version="0.1",
        plugin_type="service",
        source="user",
        enabled=True,
        capabilities=("cap.one",),
        config_key="plugins.bare",
    )

    class BareCatalog:
        entries = (good, bare)
        truncated = False

    window = make_window(tmp_path, catalog_provider=BareCatalog)
    try:
        page = open_plugins_page(window)
        window.refresh_plugins_page()
        app().processEvents()
        rendered = pagegrab(page)
        assert "weather" in rendered
        assert "bare" in rendered
        assert "unknown" in rendered
        assert "composable capabilities: none" in rendered
    finally:
        dispose(window)


def test_plugins_page_survives_unrenderable_entry_with_diagnostic(tmp_path, caplog):
    good = weather_entry()

    class HalfCatalog:
        entries = (good, object())
        truncated = False

    window = make_window(tmp_path, catalog_provider=HalfCatalog)
    try:
        page = open_plugins_page(window)
        window.refresh_plugins_page()
        app().processEvents()
        rendered = pagegrab(page)
        assert "weather" in rendered
        assert "plugin entry 1" in rendered
        assert "malformed" in rendered
        skips = [
            record
            for record in caplog.records
            if record.levelno >= logging.WARNING
            and "plugin catalog entry" in record.getMessage()
        ]
        assert skips, "settings module must log the skipped entry index"
    finally:
        dispose(window)


def test_controller_provider_requests_catalog_through_client():
    receipt = PluginCatalogReceipt(
        request_id="catalog-1",
        entries=(weather_entry(),),
        truncated=True,
    )
    submitted = []
    service = SimpleNamespace(
        submit=lambda command: submitted.append(command) or completed(receipt)
    )

    qt_app, controller, _bridge = make_provider_controller(service)
    try:
        catalog = controller._plugin_catalog_provider()
        assert isinstance(submitted[0], RequestPluginCatalog)
        assert catalog.entries == receipt.entries
        assert catalog.truncated is True
    finally:
        dispose_controller(controller)


def test_controller_provider_prefers_embedded_host_catalog():
    catalog = sample_catalog()
    calls = []

    service = SimpleNamespace(
        plugin_catalog=lambda: calls.append(1) or catalog,
        submit=lambda command: (_ for _ in ()).throw(
            AssertionError("embedded host must not submit through the client")
        ),
    )

    qt_app, controller, _bridge = make_provider_controller(service)
    try:
        assert controller._plugin_catalog_provider() is catalog
        assert calls == [1]
    finally:
        dispose_controller(controller)


def test_controller_provider_times_out_with_typed_error(monkeypatch):
    service = SimpleNamespace(
        submit=lambda command: concurrent.futures.Future()
    )

    qt_app, controller, _bridge = make_provider_controller(service)
    try:
        monkeypatch.setattr(
            desktop_controller, "_PLUGIN_CATALOG_TIMEOUT_SECONDS", 0.01
        )
        with pytest.raises(TimeoutError, match="timed out"):
            controller._plugin_catalog_provider()
    finally:
        dispose_controller(controller)
