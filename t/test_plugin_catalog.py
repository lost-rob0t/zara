"""RED-first contract for the typed plugin catalog projection (issue #655).

The catalog is a read-only UI projection of canonical ``PluginManager``
diagnostics plus plugin configuration. It must never become a second
loader, capability system, or authority model.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from zara.plugins import PluginDiagnostic, PluginState
from zara.plugins.catalog import (
    MAX_CATALOG_ENTRIES,
    PluginCatalogHealth,
    build_plugin_catalog,
)


def diagnostic(
    name: str,
    *,
    state: PluginState = PluginState.RUNNING,
    version: str = "1.0",
    plugin_type: str = "service",
    error: str = "",
    tools: tuple[str, ...] = (),
    source: str = "user",
) -> PluginDiagnostic:
    return PluginDiagnostic(
        name=name,
        version=version,
        plugin_type=plugin_type,
        state=state,
        error=error,
        tools=tools,
        source=source,
    )


class Config:
    """Configuration provider that carries an obvious secret value."""

    SECRET = "sk-super-secret-token-value"

    def __init__(self, sections: dict[str, dict] | None = None):
        self.sections = sections or {}

    def get_plugin_config(self, name):
        return dict(
            self.sections.get(
                name,
                {"enabled": True, "compose_capabilities": (), "token": self.SECRET},
            )
        )


def test_running_plugin_projects_ready_entry_with_capability_summary():
    catalog = build_plugin_catalog(
        (diagnostic("weather", tools=("weather_lookup", "weather_alert"))),
        configuration_provider=Config().get_plugin_config,
    )
    entry = catalog.entries[0]
    assert entry.name == "weather"
    assert entry.health is PluginCatalogHealth.READY
    assert entry.enabled is True
    assert entry.capabilities == ("weather_lookup", "weather_alert")
    assert entry.config_key == "plugins.weather"


def test_capability_summary_does_not_imply_authority():
    catalog = build_plugin_catalog(
        (diagnostic("weather", tools=("weather_lookup",))),
        configuration_provider=Config().get_plugin_config,
    )
    entry = catalog.entries[0]
    assert not hasattr(entry, "authorized")
    assert not hasattr(entry, "approved")
    assert entry.permission_summary == ("compose_capabilities",)


def test_plugin_compose_permissions_render_as_names_only():
    catalog = build_plugin_catalog(
        (diagnostic("caller", tools=("a",))),
        configuration_provider=Config(
            {"caller": {"enabled": True, "compose_capabilities": ("weather_lookup",)}}
        ).get_plugin_config,
    )
    entry = catalog.entries[0]
    assert entry.composable_capabilities == ("weather_lookup",)


def test_disabled_plugin_projects_disabled_entry():
    catalog = build_plugin_catalog(
        (diagnostic("discord", state=PluginState.DISABLED)),
        configuration_provider=Config(
            {"discord": {"enabled": False, "token": Config.SECRET}}
        ).get_plugin_config,
    )
    entry = catalog.entries[0]
    assert entry.health is PluginCatalogHealth.DISABLED
    assert entry.enabled is False
    assert entry.capabilities == ()


def test_unavailable_plugin_projects_unavailable_entry_with_reason_code():
    catalog = build_plugin_catalog(
        (
            diagnostic(
                "smartthings",
                state=PluginState.UNAVAILABLE,
                error="provider.missing",
                tools=("list_devices",),
            )
        ),
        configuration_provider=Config().get_plugin_config,
    )
    entry = catalog.entries[0]
    assert entry.health is PluginCatalogHealth.UNAVAILABLE
    assert entry.diagnostic == "provider.missing"


def test_failed_and_incompatible_plugins_project_error_entries():
    catalog = build_plugin_catalog(
        (
            diagnostic("broken", state=PluginState.FAILED, error="startup failed: boom"),
            diagnostic("old", state=PluginState.INCOMPATIBLE, error="plugin API '0'"),
        ),
        configuration_provider=Config().get_plugin_config,
    )
    assert [entry.health for entry in catalog.entries] == [
        PluginCatalogHealth.ERROR,
        PluginCatalogHealth.ERROR,
    ]


def test_stopped_plugin_projects_degraded_entry():
    catalog = build_plugin_catalog(
        (diagnostic("voice", state=PluginState.STOPPED, tools=("speak",))),
        configuration_provider=Config().get_plugin_config,
    )
    assert catalog.entries[0].health is PluginCatalogHealth.DEGRADED


def test_source_classification_is_explicit():
    catalog = build_plugin_catalog(
        (
            diagnostic("builtin_one", source="builtin"),
            diagnostic("user_one", source="user"),
        ),
        configuration_provider=Config().get_plugin_config,
    )
    sources = {entry.name: entry.source for entry in catalog.entries}
    assert sources == {"builtin_one": "builtin", "user_one": "user"}


def test_config_secrets_never_render_in_entries():
    catalog = build_plugin_catalog(
        (diagnostic("discord"),),
        configuration_provider=Config(
            {"discord": {"enabled": True, "token": Config.SECRET, "password": "hunter2"}}
        ).get_plugin_config,
    )
    rendered = repr(catalog)
    assert Config.SECRET not in rendered
    assert "hunter2" not in rendered
    entry = catalog.entries[0]
    assert "token" not in entry.config_summary
    assert "password" not in entry.config_summary
    assert entry.config_summary["enabled"] is True


def test_diagnostics_are_bounded():
    catalog = build_plugin_catalog(
        (diagnostic("broken", state=PluginState.FAILED, error="x" * 10_000),),
        configuration_provider=Config().get_plugin_config,
    )
    assert len(catalog.entries[0].diagnostic) <= 512


def test_large_catalogs_are_bounded_and_searchable():
    diagnostics = tuple(
        diagnostic(f"plugin_{index:03d}") for index in range(MAX_CATALOG_ENTRIES + 25)
    )
    catalog = build_plugin_catalog(diagnostics, configuration_provider=Config().get_plugin_config)
    assert len(catalog.entries) == MAX_CATALOG_ENTRIES
    assert catalog.truncated is True

    searched = catalog.query("plugin_042")
    assert [entry.name for entry in searched] == ["plugin_042"]

    ready = catalog.query(health=PluginCatalogHealth.READY)
    assert all(entry.health is PluginCatalogHealth.READY for entry in ready)


def test_entries_are_deterministically_sorted():
    catalog = build_plugin_catalog(
        (diagnostic("zeta"), diagnostic("alpha"), diagnostic("mid")),
        configuration_provider=Config().get_plugin_config,
    )
    assert [entry.name for entry in catalog.entries] == ["alpha", "mid", "zeta"]


def test_projection_is_read_only_over_live_diagnostics():
    diagnostics = [diagnostic("weather")]
    catalog = build_plugin_catalog(diagnostics, configuration_provider=Config().get_plugin_config)
    diagnostics.clear()
    rebuild = build_plugin_catalog(tuple(diagnostics), configuration_provider=Config().get_plugin_config)
    assert rebuild.entries == ()
    assert catalog.entries[0].name == "weather"


def test_malformed_configuration_fails_structurally():
    class BrokenConfig:
        def get_plugin_config(self, name):
            raise RuntimeError("config backend exploded")

    with pytest.raises(RuntimeError):
        build_plugin_catalog(
            (diagnostic("weather"),),
            configuration_provider=BrokenConfig().get_plugin_config,
        )


def test_disabled_state_exists_on_manager_state_enum():
    assert PluginState.DISABLED.value == "disabled"


def test_diagnostics_carry_tools_and_source(tmp_path: Path):
    recorded = PluginDiagnostic(
        name="weather",
        version="2.0",
        plugin_type="service",
        state=PluginState.RUNNING,
        error="",
        tools=("weather_lookup",),
        source="builtin",
    )
    assert recorded.tools == ("weather_lookup",)
    assert recorded.source == "builtin"
