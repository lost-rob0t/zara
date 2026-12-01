"""Typed UI projection of canonical plugin/runtime state (issue #655).

This module is a read-only catalog projection for desktop and Android
surfaces. It never loads plugins, grants capabilities, or makes authority
decisions; those remain owned by ``PluginManager`` and the canonical
approval policy.
"""

from __future__ import annotations

import enum
from dataclasses import dataclass, field
from typing import Callable, Iterable, Optional, Sequence

from .manager import MAX_ERROR_LENGTH, PluginDiagnostic, PluginState

MAX_CATALOG_ENTRIES = 256
MAX_COMPOSABLE_CAPABILITIES = 32
MAX_CONFIG_SUMMARY_KEYS = 16

_SUMMARY_CONFIG_KEYS = frozenset({"enabled", "compose_capabilities"})


class PluginCatalogHealth(str, enum.Enum):
    READY = "ready"
    DISABLED = "disabled"
    UNAVAILABLE = "unavailable"
    DEGRADED = "degraded"
    ERROR = "error"


_HEALTH_BY_STATE = {
    PluginState.INSTALLED: PluginCatalogHealth.READY,
    PluginState.LOADED: PluginCatalogHealth.READY,
    PluginState.RUNNING: PluginCatalogHealth.READY,
    PluginState.DISABLED: PluginCatalogHealth.DISABLED,
    PluginState.UNAVAILABLE: PluginCatalogHealth.UNAVAILABLE,
    PluginState.STOPPED: PluginCatalogHealth.DEGRADED,
    PluginState.FAILED: PluginCatalogHealth.ERROR,
    PluginState.INCOMPATIBLE: PluginCatalogHealth.ERROR,
}

HEALTH_BY_STATE = dict(_HEALTH_BY_STATE)


@dataclass(frozen=True)
class PluginCatalogEntry:
    """One plugin as the UI may render it. No config values, no authority."""

    name: str
    version: str
    plugin_type: str
    source: str
    health: PluginCatalogHealth
    enabled: bool
    capabilities: tuple[str, ...]
    composable_capabilities: tuple[str, ...]
    config_key: str
    config_summary: dict[str, object] = field(default_factory=dict)
    diagnostic: str = ""

    @property
    def permission_summary(self) -> tuple[str, ...]:
        """Names of the permission knobs this plugin exposes, never values."""
        return tuple(key for key in sorted(self.config_summary) if key != "enabled")


@dataclass(frozen=True)
class PluginCatalog:
    entries: tuple[PluginCatalogEntry, ...]
    truncated: bool = False

    def query(
        self,
        text: Optional[str] = None,
        health: Optional[PluginCatalogHealth] = None,
    ) -> tuple[PluginCatalogEntry, ...]:
        needle = (text or "").strip().lower()
        return tuple(
            entry
            for entry in self.entries
            if (health is None or entry.health is health)
            and (not needle or needle in entry.name.lower())
        )


def _capability_names(value: object) -> tuple[str, ...]:
    if not isinstance(value, (list, tuple)):
        return ()
    names = tuple(
        item for item in value if isinstance(item, str) and item
    )[:MAX_COMPOSABLE_CAPABILITIES]
    return names


def _config_summary(configuration: dict) -> dict[str, object]:
    summary: dict[str, object] = {}
    for key in sorted(_SUMMARY_CONFIG_KEYS):
        if key not in configuration:
            continue
        value = configuration[key]
        if key == "enabled":
            summary[key] = value is True
        else:
            summary[key] = _capability_names(value)
    return summary


def build_plugin_catalog(
    diagnostics: Iterable[PluginDiagnostic] | PluginDiagnostic,
    *,
    configuration_provider: Callable[[str], dict],
) -> PluginCatalog:
    """Project manager diagnostics into the bounded, redacted UI catalog."""

    if isinstance(diagnostics, PluginDiagnostic):
        diagnostics = (diagnostics,)
    entries: list[PluginCatalogEntry] = []
    truncated = False
    for diagnostic in sorted(diagnostics, key=lambda item: item.name):
        if len(entries) >= MAX_CATALOG_ENTRIES:
            truncated = True
            break
        configuration = configuration_provider(diagnostic.name)
        if not isinstance(configuration, dict):
            raise TypeError(
                f"plugin configuration for {diagnostic.name!r} must be a mapping"
            )
        enabled = bool(configuration.get("enabled", diagnostic.state is not PluginState.DISABLED))
        entries.append(
            PluginCatalogEntry(
                name=diagnostic.name,
                version=diagnostic.version,
                plugin_type=diagnostic.plugin_type,
                source=diagnostic.source,
                health=_HEALTH_BY_STATE[diagnostic.state],
                enabled=enabled,
                capabilities=tuple(diagnostic.tools),
                composable_capabilities=_capability_names(
                    configuration.get("compose_capabilities", ())
                ),
                config_key=f"plugins.{diagnostic.name}",
                config_summary=_config_summary(configuration),
                diagnostic=diagnostic.error[:MAX_ERROR_LENGTH],
            )
        )
    return PluginCatalog(entries=tuple(entries), truncated=truncated)


__all__ = [
    "MAX_CATALOG_ENTRIES",
    "PluginCatalog",
    "PluginCatalogEntry",
    "PluginCatalogHealth",
    "build_plugin_catalog",
]
