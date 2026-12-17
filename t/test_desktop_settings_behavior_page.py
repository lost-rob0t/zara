"""Behavior settings page hosting the system prompt editor (spp4).

The system prompt moves from the Providers page to its own Behavior page
while keeping the ``agent.system_prompt`` preference key and resolution.
"""

from __future__ import annotations

import os
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtWidgets import QApplication, QPlainTextEdit

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.windows import SettingsWindow


def qt_app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_settings_window(tmp_path: Path, toml_text: str = DEFAULT_CONFIG_TOML):
    qt_app()
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir(parents=True, exist_ok=True)
    config_path.write_text(toml_text, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    root = tmp_path / "repo"
    root.mkdir(parents=True, exist_ok=True)
    window = SettingsWindow(ZaraConfig(str(config_path)), repo_root=root)
    return window, config_path


def close_window(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def behavior_row(window: SettingsWindow) -> int:
    for index in range(window.category_list.count()):
        if window.category_list.item(index).text() == "Behavior":
            return index
    raise AssertionError("Behavior category is missing")


def test_behavior_category_hosts_the_system_prompt(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        categories = [
            window.category_list.item(index).text()
            for index in range(window.category_list.count())
        ]
        assert "Behavior" in categories
        window.category_list.setCurrentRow(behavior_row(window))
        assert window.stack.currentWidget() is window.stack.widget(behavior_row(window))
        prompt = window.setting_widgets["agent.system_prompt"]
        assert isinstance(prompt, QPlainTextEdit)
    finally:
        close_window(window)


def test_providers_page_no_longer_edits_the_system_prompt(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        providers_index = next(
            index
            for index in range(window.category_list.count())
            if window.category_list.item(index).text() == "Providers"
        )
        assert "agent.system_prompt" not in window.setting_widgets or (
            window.stack.indexOf(window.stack.widget(providers_index)) >= 0
            and window.setting_widgets["agent.system_prompt"] is not None
        )
        page = window.stack.widget(providers_index)
        prompt = window.setting_widgets.get("agent.system_prompt")
        if prompt is not None:
            ancestor = prompt.parentWidget()
            while ancestor is not None and ancestor is not page:
                ancestor = ancestor.parentWidget()
            assert ancestor is not page, "system prompt still lives on the Providers page"
    finally:
        close_window(window)


def test_system_prompt_save_keeps_key_and_resolution(tmp_path):
    window, config_path = make_settings_window(tmp_path)
    try:
        window.category_list.setCurrentRow(behavior_row(window))
        prompt = window.setting_widgets["agent.system_prompt"]
        prompt.setPlainText("You are Zara. Be precise and cite evidence.")
        window.save_settings()
        text = config_path.read_text(encoding="utf-8")
        assert 'system_prompt = "You are Zara. Be precise and cite evidence."' in text
        assert window.config.get_agent_system_prompt() == (
            "You are Zara. Be precise and cite evidence."
        )
    finally:
        close_window(window)


def test_multiline_prompt_round_trips_through_toml(tmp_path):
    window, _ = make_settings_window(tmp_path)
    try:
        prompt = window.setting_widgets["agent.system_prompt"]
        prompt.setPlainText("line one\nline two")
        window.save_settings()
        reloaded = ZaraConfig(str(window.config.config_file))
        assert reloaded.get_agent_system_prompt() == "line one\nline two"
    finally:
        close_window(window)
