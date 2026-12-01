"""Desktop settings Plugins page contract (issue #655).

The page is a read-only projection of the canonical plugin catalog. It
must expose health, capabilities, and config entry points without ever
rendering configuration values.
"""

from __future__ import annotations

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest

from PySide6.QtWidgets import QApplication

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.windows import SettingsWindow
from zara.plugins import PluginDiagnostic, PluginState
from zara.plugins.catalog import PluginCatalogHealth, build_plugin_catalog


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
    texts = []
    for label in widget.findChildren(type(widget)):
        pass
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
