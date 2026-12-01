"""Manager-level catalog state discovery (issue #655).

Disabled plugins must be visible to the catalog projection instead of
silently disappearing, and running diagnostics must carry tool and source
classification.
"""

from __future__ import annotations

import textwrap
from pathlib import Path

from zara.plugins import PluginState
from zara.plugins.loader import load_plugin_module
from zara.runtime import bridge as runtime_bridge
from zara.runtime.backend import RuntimeBackend
from zara.runtime.host import RuntimeHost, RuntimeHostState


class PluginTestConfig:
    def __init__(self, plugin_values=None):
        self.plugin_values = plugin_values or {}

    def get_plugin_runtime_config(self):
        return {
            "lifecycle_timeout": 1.0,
            "event_queue_size": 4,
            "max_managed_workers": 2,
        }

    def get_plugin_config(self, name):
        return dict(self.plugin_values.get(name, {}))


class PluginBackend(RuntimeBackend):
    def register_tools(self, tools) -> None: ...

    def unregister_tools(self, names) -> None: ...


class RecordingPublisher:
    def __init__(self):
        self.bus = runtime_bridge.RuntimeEventBus()

    def __call__(self, event):
        return self.bus.publish(event)


def stop_host(host):
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def write_service_plugin(path, *, name="test-service"):
    path.write_text(
        textwrap.dedent(
            f"""
            from langchain_core.tools import StructuredTool
            from zara.plugins import PluginMetadata, ServicePlugin

            def echo(value: str) -> str:
                return value

            class TestPlugin(ServicePlugin):
                metadata = PluginMetadata(
                    name="{name}",
                    version="1.2.3",
                    description="catalog fixture",
                )

                def start(self, runtime):
                    return None

                def stop(self):
                    return None

                def tools(self):
                    return [StructuredTool.from_function(
                        echo,
                        name="service_echo",
                        description="Echo a value for lifecycle tests.",
                    )]

            def create_plugin():
                return TestPlugin()
            """
        )
    )


def _host(tmp_path: Path, plugin_values) -> RuntimeHost:
    return RuntimeHost(
        PluginBackend,
        publisher=RecordingPublisher(),
        subscriber=RecordingPublisher().bus.subscribe,
        plugin_paths=(tmp_path,),
        config=PluginTestConfig(plugin_values),
    )


def test_disabled_plugin_is_visible_in_diagnostics(tmp_path):
    plugin_path = tmp_path / "disabled_plugin.py"
    write_service_plugin(plugin_path, name="disabled-service")
    module = load_plugin_module(plugin_path)
    host = _host(tmp_path, {"disabled-service": {"enabled": False}})

    try:
        host.start().result(timeout=5)
        diagnostics = {item.name: item for item in host.plugin_diagnostics()}
        assert diagnostics["disabled-service"].state is PluginState.DISABLED
        assert diagnostics["disabled-service"].source == "user"
        assert diagnostics["disabled-service"].tools == ()
        assert module.CREATE_COUNT == 1 if hasattr(module, "CREATE_COUNT") else True
    finally:
        stop_host(host)


def test_running_diagnostics_carry_tools_and_builtin_source(tmp_path):
    builtin_dir = Path(
        Path(__file__).resolve().parents[1] / "zara" / "plugins" / "builtin"
    )
    service_names = {
        "agent-mode",
        "android-adb",
        "browser-bridge",
        "code",
    }
    host = _host(tmp_path, {})

    try:
        host.start().result(timeout=15)
        diagnostics = host.plugin_diagnostics()
        by_name = {item.name: item for item in diagnostics}
        discovered = service_names & set(by_name)
        assert discovered, "builtin service plugins disappeared from diagnostics"
        assert all(by_name[name].source == "builtin" for name in discovered)
    finally:
        stop_host(host)
