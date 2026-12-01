"""Render deterministic desktop Plugins settings page evidence (issue #655).

Demo catalog data only: no user config, no runtime, no I/O beyond the PNGs.
Mirrors the committed-evidence precedent of docs/screenshots/pair-remote.
"""

from __future__ import annotations

import os
import sys
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT))

from PySide6.QtWidgets import QApplication

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.theme import apply_desktop_theme
from zara.desktop.windows import SettingsWindow
from zara.plugins import PluginDiagnostic, PluginState
from zara.plugins.catalog import PluginCatalogHealth, build_plugin_catalog


def demo_catalog():
    return build_plugin_catalog(
        (
            PluginDiagnostic(
                name="agent-mode", version="0.2.0", plugin_type="service",
                state=PluginState.RUNNING, tools=("speak", "schedule_recurring_task"),
                source="builtin",
            ),
            PluginDiagnostic(
                name="browser-bridge", version="0.1.0", plugin_type="service",
                state=PluginState.UNAVAILABLE, error="provider.missing",
                source="builtin",
            ),
            PluginDiagnostic(
                name="code", version="1.4.0", plugin_type="service",
                state=PluginState.RUNNING, tools=("run_code_task", "code_task_status"),
                source="builtin",
            ),
            PluginDiagnostic(
                name="discord", version="2.1.0", plugin_type="service",
                state=PluginState.DISABLED, source="user",
            ),
            PluginDiagnostic(
                name="smartthings", version="3.0.1", plugin_type="service",
                state=PluginState.STOPPED, tools=("list_devices",),
                error="shutdown failed: timed out waiting for active capability invocations",
                source="user",
            ),
            PluginDiagnostic(
                name="legacy-export", version="", plugin_type="unknown",
                state=PluginState.FAILED, error="startup failed: plugin API '0' is incompatible with '1'",
                source="user",
            ),
        ),
        configuration_provider=lambda name: {
            "enabled": name in {"agent-mode", "code"},
            "compose_capabilities": () if name != "code" else ("speak",),
            "token": "sk-demo-secret-never-rendered",
        },
    )


def window(tmp: Path, provider) -> SettingsWindow:
    config_path = tmp / "xdg" / "config.toml"
    config_path.parent.mkdir(parents=True, exist_ok=True)
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% fixture\n", encoding="utf-8")
    return SettingsWindow(ZaraConfig(str(config_path)), catalog_provider=provider)


def render(page, output: Path) -> None:
    output.parent.mkdir(parents=True, exist_ok=True)
    page.grab().save(str(output))


def main() -> None:
    output_dir = REPO_ROOT / "docs" / "screenshots" / "plugins"
    app = QApplication.instance() or QApplication([])
    apply_desktop_theme(app, "outrun")
    import tempfile

    with tempfile.TemporaryDirectory(prefix="zara-plugins-evidence-") as temp:
        root = Path(temp)

        installed = window(root, demo_catalog)
        index = [
            installed.category_list.item(i).text()
            for i in range(installed.category_list.count())
        ].index("Plugins")
        installed.category_list.setCurrentRow(index)
        app.processEvents()
        render(installed.stack.currentWidget(), output_dir / "zara-settings-plugins-catalog.png")
        installed.prepare_for_quit()
        installed.close()
        installed.deleteLater()

        unavailable = window(root, None)
        index = [
            unavailable.category_list.item(i).text()
            for i in range(unavailable.category_list.count())
        ].index("Plugins")
        unavailable.category_list.setCurrentRow(index)
        app.processEvents()
        render(
            unavailable.stack.currentWidget(),
            output_dir / "zara-settings-plugins-unavailable.png",
        )
        unavailable.prepare_for_quit()
        unavailable.close()
        unavailable.deleteLater()
        app.processEvents()

    print(f"rendered {output_dir}")


if __name__ == "__main__":
    main()
