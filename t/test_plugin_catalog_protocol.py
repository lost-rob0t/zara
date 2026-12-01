"""RED-first contract for the plugin.catalog wire surface (issue #655).

``plugin.catalog`` projects the canonical plugin catalog to remote UIs
(Android). The codec stays allowlisted and bounded: no config values, no
capability handles, no authority decisions cross the wire.
"""

from __future__ import annotations

import pytest

from zara.plugins import PluginDiagnostic, PluginState
from zara.plugins.catalog import PluginCatalogHealth, build_plugin_catalog
from zara.protocol import ProtocolMessage
from zara.protocol_runtime import RuntimeCodecError, command_from_message
from zara.runtime.commands import RequestPluginCatalog


def protocol_message(message_type, body=None):
    return ProtocolMessage(
        type=message_type,
        id="req-123",
        timestamp_ns=1_000,
        payload_count=0,
        body=body,
    )


class Config:
    def get_plugin_config(self, name):
        return {"enabled": True, "compose_capabilities": (), "token": "secret-value"}


def test_plugin_catalog_maps_to_bounded_runtime_command():
    command = command_from_message(protocol_message("plugin.catalog", body={}))
    assert command == RequestPluginCatalog(request_id="req-123")


def test_plugin_catalog_rejects_unknown_body_fields():
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("plugin.catalog", body={"token": "secret-value"})
        )


def test_plugin_catalog_health_filter_validates():
    command = command_from_message(
        protocol_message("plugin.catalog", body={"health": "unavailable"})
    )
    assert command.health is PluginCatalogHealth.UNAVAILABLE
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("plugin.catalog", body={"health": "EXPLOIT <script>"})
        )


def test_receipt_round_trip_is_redacted_and_bounded():
    from zara.runtime.commands import PluginCatalogReceipt
    from zara.protocol_runtime import plugin_catalog_body

    diagnostics = (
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
    )
    catalog = build_plugin_catalog(diagnostics, configuration_provider=Config().get_plugin_config)
    receipt = PluginCatalogReceipt(
        request_id="req-123", entries=catalog.entries, truncated=catalog.truncated
    )
    body = plugin_catalog_body(receipt)

    assert body["truncated"] is False
    by_name = {entry["name"]: entry for entry in body["entries"]}
    assert by_name["weather"]["health"] == "ready"
    assert by_name["weather"]["capabilities"] == ["weather_lookup"]
    assert by_name["weather"]["config_key"] == "plugins.weather"
    assert by_name["discord"]["health"] == "disabled"
    assert "secret-value" not in str(body)
    assert "token" not in str(body)


def test_wire_body_rejects_oversized_entries():
    from zara.runtime.commands import PluginCatalogReceipt
    from zara.protocol_runtime import RuntimeCodecError, plugin_catalog_body

    diagnostics = tuple(
        PluginDiagnostic(
            name=f"plugin-{index:04d}",
            version="1.0",
            plugin_type="service",
            state=PluginState.RUNNING,
        )
        for index in range(600)
    )
    catalog = build_plugin_catalog(diagnostics, configuration_provider=Config().get_plugin_config)
    receipt = PluginCatalogReceipt(
        request_id="req-123", entries=catalog.entries, truncated=catalog.truncated
    )
    body = plugin_catalog_body(receipt)
    assert body["truncated"] is True
    assert len(body["entries"]) <= 256
