"""Integration: the zara-chat-import plugin against the real memory surface.

Discovers the plugin through the ZARA_PLUGINS_REPO environment variable or
conventional registry locations (never a hardcoded username) and exercises
the full tool surface — deterministic tool schemas, the consent gate, the
dry-run report shape, and a real parse → apply → search → fetch → forget
round trip through a real MemoryManager and the real ChatGPT provider.
Skips cleanly when the plugin source is not available locally.
"""

from __future__ import annotations

import json
import os
import sys
from pathlib import Path

import pytest

from zara.memory import MemoryManager


def _plugin_repo_candidates() -> list:
    env = os.environ.get("ZARA_PLUGINS_REPO")
    home = Path.home()
    return [
        *([Path(env).expanduser()] if env else []),
        home / "Documents" / "Projects" / "Zarathushtra" / "zara-plugins",
        home / "Documents" / "Projects" / "zara-plugins",
    ]


PLUGIN_ROOT = None
for _candidate in _plugin_repo_candidates():
    if (_candidate / "plugins" / "zara-chat-import" / "lib").is_dir():
        PLUGIN_ROOT = _candidate / "plugins" / "zara-chat-import"
        break

if PLUGIN_ROOT is not None:
    for _path in (str(PLUGIN_ROOT), str(PLUGIN_ROOT / "lib")):
        if _path not in sys.path:
            sys.path.insert(0, _path)

pytestmark = pytest.mark.skipif(
    PLUGIN_ROOT is None,
    reason="zara-chat-import plugin source not available locally",
)


@pytest.fixture(scope="module")
def plugin_module():
    import zara_chat_import_service.plugin as module

    yield module


def _conversation(conversation_id: str, title: str, epoch: float) -> dict:
    return {
        "title": title,
        "create_time": epoch,
        "update_time": epoch + 60.0,
        "conversation_id": conversation_id,
        "is_read_only": False,
        "mapping": {
            "root": {
                "id": "root",
                "message": None,
                "parent": None,
                "children": ["u1"],
            },
            "u1": {
                "id": "u1",
                "message": {
                    "id": "u1",
                    "author": {"role": "user", "name": None},
                    "create_time": epoch,
                    "content": {
                        "content_type": "text",
                        "parts": [f"Synthetic question for {title}."],
                    },
                    "metadata": {},
                },
                "parent": "root",
                "children": ["a1"],
            },
            "a1": {
                "id": "a1",
                "message": {
                    "id": "a1",
                    "author": {"role": "assistant", "name": None},
                    "create_time": epoch + 1,
                    "content": {
                        "content_type": "text",
                        "parts": [f"Synthetic answer about {title}."],
                    },
                    "metadata": {"model_slug": "synthetic-model"},
                },
                "parent": "u1",
                "children": [],
            },
        },
    }


@pytest.fixture()
def service(tmp_path, monkeypatch):
    import zipfile

    import zara.memory as memory_module
    from zara_chat_import_service.bridge import MemoryBridge
    from zara_chat_import_service.plugin import ZaraChatImportPlugin
    from zara_chat_import_service.service import ChatImportService

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    archive = tmp_path / "export.zip"

    conversations = [
        _conversation(
            "00000000-0000-4000-8000-000000000001", "Wake word tuning", 1735689600.0
        ),
        _conversation(
            "00000000-0000-4000-8000-000000000002",
            "Embedding cache layout",
            1767225600.0,
        ),
    ]
    with zipfile.ZipFile(archive, "w") as zipped:
        zipped.writestr("conversations.json", json.dumps(conversations))
        zipped.writestr(
            "user.json", json.dumps({"email": "person@example.com"})
        )
    core = ChatImportService(
        state_dir=tmp_path / "state",
        bridge=MemoryBridge(manager),
        settings={},
    )
    return ZaraChatImportPlugin(service=core), archive


class ToolSchemaContract:
    def test_five_tools_with_unique_registry_names(self, plugin_module):
        plugin = plugin_module.ZaraChatImportPlugin()
        tools = plugin.tools()
        names = sorted(tool.name for tool in tools)
        assert names == sorted(plugin_module.TOOL_NAMES)
        assert len(set(names)) == 5
        assert all(name.startswith("chat_import.") for name in names)

    def test_import_schema_pins_the_consent_gate(self, plugin_module):
        plugin = plugin_module.ZaraChatImportPlugin()
        schema = {tool.name: tool.args for tool in plugin.tools()}
        import_schema = schema["chat_import.import"]
        assert sorted(import_schema) == [
            "consent",
            "dry_run",
            "exclude_conversation_ids",
            "path_or_uri",
            "provider",
        ]
        assert import_schema["path_or_uri"]["type"] == "string"
        assert import_schema["provider"]["type"] == "string"
        assert import_schema["provider"]["default"] == "auto"
        assert import_schema["dry_run"]["type"] == "boolean"
        assert import_schema["dry_run"]["default"] is True
        assert import_schema["consent"]["type"] == "boolean"
        assert import_schema["consent"]["default"] is False
        declared = {import_schema["exclude_conversation_ids"].get("type")}
        declared.update(
            branch.get("type")
            for branch in import_schema["exclude_conversation_ids"].get("anyOf", [])
        )
        assert "array" in declared

    def test_search_fetch_status_forget_schemas(self, plugin_module):
        plugin = plugin_module.ZaraChatImportPlugin()
        schema = {tool.name: tool.args for tool in plugin.tools()}
        search_schema = schema["chat_import.search"]
        assert sorted(search_schema) == [
            "k",
            "query",
            "sort_by_time",
            "source",
            "time_end",
            "time_start",
        ]
        assert search_schema["k"]["type"] == "integer"
        assert search_schema["k"]["default"] == 5
        assert search_schema["query"]["type"] == "string"
        assert search_schema["sort_by_time"]["default"] is False
        assert search_schema["time_start"]["default"] == ""
        fetch_schema = schema["chat_import.fetch"]
        assert sorted(fetch_schema) == ["conversation_id", "source"]
        assert schema["chat_import.status"]["args"] == {} or sorted(
            schema["chat_import.status"]
        ) == []
        forget_schema = schema["chat_import.forget"]
        assert sorted(forget_schema) == ["channel_id", "consent", "source"]
        assert forget_schema["channel_id"]["default"] == ""
        assert forget_schema["consent"]["default"] is False


def test_dry_run_is_the_default_and_reports_without_storing(service):
    plugin, archive = service
    result = json.loads(plugin.import_chat_export(str(archive)))
    assert result["status"] == "preview"
    assert result["provider"] == "chatgpt"
    assert result["conversation_count"] == 2
    assert result["account_email_masked"] == "p***@e***"
    assert result["scopes"] == {"personal": 2, "social": 0}
    assert result["date_window"]["earliest"] == "2025-01-01T00:00:00+00:00"
    assert result["date_window"]["latest"] == "2026-01-01T00:00:00+00:00"
    assert "nothing was stored" in result["consent_hint"]


def test_real_run_without_consent_refuses_to_store(service):
    plugin, archive = service
    result = json.loads(
        plugin.import_chat_export(str(archive), dry_run=False, consent=False)
    )
    assert result["status"] == "preview"
    status = json.loads(plugin.import_status())
    assert status["sources"] == []
    assert status["imports"] == []


def test_full_round_trip_import_search_fetch_status_forget(service):
    plugin, archive = service
    imported = json.loads(
        plugin.import_chat_export(str(archive), dry_run=False, consent=True)
    )
    assert imported["status"] == "imported"
    assert imported["source"] == "chatgpt"
    assert imported["personal"]["stored"] == 2

    found = json.loads(plugin.search_chat_history("wake word tuning"))
    assert found["status"] == "ok"
    assert found["personal"], "imported gist must be retrievable"
    hit = found["personal"][0]
    assert hit["citation"]["source"] == "chatgpt"
    assert hit["citation"]["conversation_id"] == (
        "00000000-0000-4000-8000-000000000001"
    )
    assert hit["citation"]["export_sha"] == imported["export_sha"]

    fetched = json.loads(
        plugin.fetch_chat_conversation(
            "chatgpt", "00000000-0000-4000-8000-000000000001"
        )
    )
    assert fetched["status"] == "ok"
    assert fetched["title"] == "Wake word tuning"
    assert fetched["archive_path"] == str(archive)
    assert fetched["export_sha"] == imported["export_sha"]

    status = json.loads(plugin.import_status())
    assert status["sources"][0]["source"] == "chatgpt"
    assert status["sources"][0]["records"] == 2
    assert status["archives"]["chatgpt"]["path"] == str(archive)

    purged = json.loads(plugin.forget_chat_import("chatgpt", consent=True))
    assert purged["status"] == "purged"
    assert purged["deleted"] >= 2
    assert purged["by_kind"]["imported-chat-gist"] >= 2
    after = json.loads(plugin.search_chat_history("wake word tuning"))
    assert after["personal"] == []
    final_status = json.loads(plugin.import_status())
    assert final_status["sources"] == []
    assert final_status["imports"] == []


def test_forget_previews_until_consented(service):
    plugin, archive = service
    json.loads(
        plugin.import_chat_export(str(archive), dry_run=False, consent=True)
    )
    preview = json.loads(plugin.forget_chat_import("chatgpt"))
    assert preview["status"] == "preview"
    assert preview["would_purge"]["source"] == "chatgpt"
    assert json.loads(plugin.import_status())["archives"]["chatgpt"]["path"] == str(
        archive
    )


def test_bare_string_exclusion_is_refused(service):
    plugin, archive = service
    result = json.loads(
        plugin.import_chat_export(
            str(archive),
            dry_run=False,
            consent=True,
            exclude_conversation_ids="oops",
        )
    )
    assert result["status"] == "error"
    assert "iterable" in result["error"]


def test_bridge_from_config_builds_a_real_manager(service):
    from zara_chat_import_service.bridge import MemoryBridge

    bridge = MemoryBridge.from_config({"enabled": False})
    assert bridge.source_summaries() == []
    assert bridge.search("anything") == []
    assert bridge.search_social("anything") == []


def test_bridge_from_config_without_a_section_reads_the_global_config(
    monkeypatch,
):
    from types import SimpleNamespace

    import zara.config as config_module
    from zara_chat_import_service.bridge import MemoryBridge

    monkeypatch.setattr(
        config_module,
        "get_config",
        lambda: SimpleNamespace(get_section=lambda name: {"enabled": False}),
    )
    bridge = MemoryBridge.from_config()
    assert bridge.source_summaries() == []


def test_bridge_social_surface_round_trip(monkeypatch, tmp_path):
    import zara.memory as memory_module
    from zara.chat_import.record import ChatRecord
    from zara_chat_import_service.bridge import MemoryBridge

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        social_own_author_ids={"111"},
    )
    bridge = MemoryBridge(manager)
    record = ChatRecord(
        conversation_id="chan-9",
        source="testsource",
        title="Channel",
        created=None,
        updated=None,
        effective_time=None,
        gist="You: hello there",
        model_era=None,
        msg_counts={"You": 1},
        memory_scope="social",
        provenance={"export_sha": "sha-s"},
    )
    result = bridge.apply_social(
        [record],
        source="testsource",
        author_ids_by_conversation={"chan-9": ["111"]},
    )
    assert result["stored"] == 1

    hits = bridge.search_social("hello")
    assert hits, "stored social gist must be retrievable"
    hit = hits[0]
    assert "You: hello there" in hit["text"]
    assert "(speakers:" in hit["text"]
    assert hit["citation"]["source"] == "testsource"
    assert hit["citation"]["conversation_id"] == "chan-9"

    filtered = bridge.search_social("hello", source="other")
    assert filtered == []

    purged = bridge.delete_source("testsource")
    assert purged["source"] == "testsource"
    assert purged["deleted"] == 1
    assert bridge.search_social("hello") == []


def test_bridge_personal_surface_records_real_provenance(monkeypatch, tmp_path):
    from datetime import datetime, timezone

    import zara.memory as memory_module
    from zara.chat_import.record import ChatRecord
    from zara_chat_import_service.bridge import MemoryBridge

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts]
    )
    bridge = MemoryBridge(manager)
    record = ChatRecord(
        conversation_id="conv-1",
        source="testsource",
        title="Titled conversation",
        created=datetime(2025, 1, 1, tzinfo=timezone.utc),
        updated=datetime(2025, 1, 1, tzinfo=timezone.utc),
        effective_time=datetime(2025, 1, 1, tzinfo=timezone.utc),
        gist="user: the embedding cache keeps stale vectors",
        model_era="gpt-5",
        msg_counts={"user": 1},
        provenance={"export_sha": "sha-p"},
    )
    result = bridge.apply_personal([record], source="testsource")
    assert result["stored"] == 1

    hits = bridge.search("embedding cache", source="testsource")
    assert hits, "imported gist must be retrievable with a source filter"
    hit = hits[0]
    assert "(2025-01-01)" in hit["text"]
    assert hit["citation"]["conversation_id"] == "conv-1"
    assert hit["citation"]["export_sha"] == "sha-p"
    assert hit["citation"]["kind"] == "imported-chat-gist"

    summaries = bridge.source_summaries()
    assert summaries[0]["source"] == "testsource"
    assert summaries[0]["records"] == 1


def test_fetch_with_unregistered_provider_id_is_a_structured_error(service):
    plugin, archive = service
    core = plugin._ensure_service()
    core.manifest().register_archive(
        "ghostsource", str(archive), "sha", "nosuchprovider"
    )
    result = json.loads(plugin.fetch_chat_conversation("ghostsource", "c1"))
    assert result["status"] == "error"
    assert "nosuchprovider" in result["error"]


def test_explicit_provider_that_does_not_recognize_the_path_is_refused(service):
    plugin, archive = service
    text_archive = archive.parent / "not-an-export.txt"
    text_archive.write_text("not a chatgpt export\n", encoding="utf-8")
    result = json.loads(
        plugin.import_chat_export(str(text_archive), provider="chatgpt")
    )
    assert result["status"] == "error"
    assert "does not recognize" in result["error"]


def test_no_chromadb_and_no_network_modules_in_the_plugin():
    import ast

    banned = {
        "socket",
        "ssl",
        "urllib",
        "http",
        "requests",
        "httpx",
        "aiohttp",
        "asyncio",
        "chromadb",
    }
    for path in Path(PLUGIN_ROOT).rglob("*.py"):
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        for node in ast.walk(tree):
            names = []
            if isinstance(node, ast.Import):
                names = [alias.name for alias in node.names]
            elif isinstance(node, ast.ImportFrom) and node.module:
                names = [node.module]
            for name in names:
                assert name.split(".")[0] not in banned, f"{path}: import {name}"
