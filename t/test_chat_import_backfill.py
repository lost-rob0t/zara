"""Chat-import backfill writer: imported chats land as file-backed records.

Issue #541 builds on the #486 export store (no parallel bespoke chat
store): applying imported conversations writes the same per-conversation
org/json files with preserved timestamps, provider/source tag, and a
provenance header (export_sha + conversation_id), so history interleaves
chronologically and memory gists deep-link into the stored record.
"""

from __future__ import annotations

import json
from datetime import datetime, timezone
from pathlib import Path

import pytest

import zara.memory as memory_module
from zara.agent import AgentManager
from zara.chat_export import (
    ChatExportConfig,
    ChatExportStore,
    ChatImportBackfill,
    build_chat_backfill,
)
from zara.chat_import.record import ChatRecord
from zara.config import DEFAULT_CONFIG_TOML
from zara.memory import MemoryManager


def make_manager() -> MemoryManager:
    memory_module._CHROMADB_AVAILABLE = False
    return MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])


def make_record(
    conversation_id="gpt-conv-1",
    *,
    created=datetime(2024, 1, 15, 8, 30, tzinfo=timezone.utc),
    updated=datetime(2024, 1, 15, 9, 0, tzinfo=timezone.utc),
    title="Wake word tuning",
    gist="Operator tuned the wake word threshold.",
    source="chatgpt",
) -> ChatRecord:
    return ChatRecord(
        conversation_id=conversation_id,
        source=source,
        title=title,
        created=created,
        updated=updated,
        effective_time=None,
        gist=gist,
        model_era="gpt-4o",
        msg_counts={"user": 3, "assistant": 3},
        provenance={"export_sha": "b2af1d", "record_kind": "conversation"},
    )


def bind_backfill(
    manager: MemoryManager, tmp_path: Path, *, mode: str = "org+json"
) -> Path:
    root = tmp_path / "chats"
    manager.bind_chat_backfill(
        ChatImportBackfill(
            ChatExportStore((root,), write_org=mode != "json", write_json=mode != "org"),
            principal_id=manager.principal_id,
        )
    )
    return root


@pytest.fixture(autouse=True)
def restore_chromadb_flag(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)


class TestBackfillWriter:
    def test_no_writer_bound_means_zero_files(self, tmp_path):
        manager = make_manager()

        result = manager.apply_imported_records(
            [make_record()], source="chatgpt"
        )

        assert result.stored == 1
        assert not (tmp_path / "chats").exists()

    def test_applied_record_becomes_org_and_json_record(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)

        result = manager.apply_imported_records(
            [make_record()], source="chatgpt"
        )

        assert result.stored == 1
        org = (root / "gpt-conv-1.org").read_text(encoding="utf-8")
        assert org.startswith("* Wake word tuning\n")
        assert ":SOURCE: import:chatgpt\n" in org
        assert ":EXPORT_SHA: b2af1d\n" in org
        assert ":STARTED: 2024-01-15T08:30:00+00:00\n" in org
        assert ":UPDATED: 2024-01-15T09:00:00+00:00\n" in org
        assert "** Gist" in org
        assert "Operator tuned the wake word threshold." in org
        payload = json.loads(
            (root / "gpt-conv-1.json").read_text(encoding="utf-8")
        )
        assert payload["schema"] == "zara-chat-export/1"
        assert payload["provenance"] == {
            "origin": "import",
            "source": "chatgpt",
            "export_sha": "b2af1d",
            "conversation_id": "gpt-conv-1",
            "record_kind": "conversation",
            "memory_scope": "personal",
            "confidence": "1.0",
            "is_do_not_remember": "False",
            "model_era": "gpt-4o",
        }
        assert payload["gist"] == "Operator tuned the wake word threshold."
        assert payload["msg_counts"] == {"user": 3, "assistant": 3}
        assert payload["conversation"]["created_at"] == "2024-01-15T08:30:00+00:00"
        assert payload["messages"] == []

    def test_mode_org_writes_no_json(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path, mode="org")

        manager.apply_imported_records([make_record()], source="chatgpt")

        assert (root / "gpt-conv-1.org").is_file()
        assert not (root / "gpt-conv-1.json").exists()

    def test_mode_json_writes_no_org(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path, mode="json")

        manager.apply_imported_records([make_record()], source="chatgpt")

        assert not (root / "gpt-conv-1.org").exists()
        assert (root / "gpt-conv-1.json").is_file()

    def test_excluded_and_do_not_remember_records_are_never_written(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)
        excluded = make_record("gpt-excluded")
        flagged = make_record("gpt-flagged")
        flagged = ChatRecord(
            **{
                **{
                    field: getattr(flagged, field)
                    for field in (
                        "conversation_id",
                        "source",
                        "title",
                        "created",
                        "updated",
                        "effective_time",
                        "gist",
                        "model_era",
                        "msg_counts",
                        "memory_scope",
                        "provenance",
                    )
                },
                "is_do_not_remember": True,
            }
        )
        stored = make_record("gpt-stored")

        result = manager.apply_imported_records(
            [excluded, flagged, stored],
            source="chatgpt",
            exclude_conversation_ids=["gpt-excluded"],
        )

        assert result.stored == 1
        assert result.skipped_excluded == ("gpt-excluded",)
        assert result.skipped_do_not_remember == ("gpt-flagged",)
        assert (root / "gpt-stored.org").is_file()
        assert not (root / "gpt-excluded.org").exists()
        assert not (root / "gpt-flagged.org").exists()

    def test_undated_records_never_receive_fabricated_dates(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)
        record = make_record(
            "gpt-undated",
            created=None,
            updated=None,
            title="Lost timestamps",
        )

        manager.apply_imported_records([record], source="chatgpt")

        org = (root / "gpt-undated.org").read_text(encoding="utf-8")
        assert ":STARTED:" not in org
        assert ":UPDATED:" not in org
        payload = json.loads(
            (root / "gpt-undated.json").read_text(encoding="utf-8")
        )
        assert payload["conversation"]["created_at"] is None
        assert payload["conversation"]["updated_at"] is None
        assert payload["provenance"]["confidence"] == "0.5"

    def test_gist_metadata_deeplinks_into_the_file_record(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)

        manager.apply_imported_records([make_record()], source="chatgpt")

        history = manager._history_memories
        assert history, "the gist must be stored"
        metadata = history[0]["metadata"]
        assert metadata["conversation_id"] == "gpt-conv-1"
        assert metadata["export_sha"] == "b2af1d"
        assert (root / f"{metadata['conversation_id']}.json").is_file()

    def test_imported_and_live_chats_interleave_by_real_dates(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)

        manager.apply_imported_records([make_record()], source="chatgpt")

        live_store_root = tmp_path / "live"
        live_root = live_store_root / ".zara" / "chats"
        live_export = ChatExportStore(
            (live_root,), write_org=True, write_json=False
        )
        live_export.export(
            __import__("zara.chat_export", fromlist=["ChatExportConversation"]).ChatExportConversation(
                conversation={
                    "id": "live-1",
                    "title": "Live chat",
                    "created_at": "2026-12-14T10:00:00.000000",
                    "updated_at": "2026-12-14T10:00:00.000000",
                    "provider": "",
                    "model": "",
                    "principal_id": "local",
                },
            )
        )

        def started(path: Path) -> str:
            for line in path.read_text(encoding="utf-8").splitlines():
                if line.strip().startswith(":STARTED:"):
                    return line.split(":", 2)[2].strip()
            return ""

        values = sorted(
            [
                started(root / "gpt-conv-1.org"),
                started(live_root / "live-1.org"),
            ]
        )
        assert values[0] == "2024-01-15T08:30:00+00:00"
        assert values[1] == "2026-12-14T10:00:00.000000"

    def test_writer_failure_never_breaks_import_and_leaks_no_content(
        self, tmp_path, caplog
    ):
        import logging

        manager = make_manager()

        class ExplodingBackfill:
            def record_imported(self, record):
                raise RuntimeError("simulated backfill outage")

        manager.bind_chat_backfill(ExplodingBackfill())
        with caplog.at_level(logging.WARNING):
            result = manager.apply_imported_records(
                [make_record(gist="secret archive words")], source="chatgpt"
            )

        assert result.stored == 1
        assert manager._history_memories, "the gist must still be stored"
        assert all(
            "secret archive words" not in record.getMessage()
            for record in caplog.records
        )

    def test_batch_validation_failure_stores_and_writes_nothing(self, tmp_path):
        manager = make_manager()
        root = bind_backfill(manager, tmp_path)
        valid = make_record("gpt-valid")
        wrong_source = make_record("gpt-wrong-source", source="claude")

        with pytest.raises(ValueError):
            manager.apply_imported_records(
                [valid, wrong_source], source="chatgpt"
            )

        assert manager._history_memories == []
        assert not (root / "gpt-valid.org").exists()
        assert not any(root.glob("*"))


class TestBuildChatBackfill:
    def test_disabled_config_builds_nothing(self, tmp_path):
        writer = build_chat_backfill(
            {"enabled": False},
            principal_id="local",
            global_root=tmp_path / "chats",
        )

        assert writer is None
        assert not (tmp_path / "chats").exists()

    def test_enabled_config_builds_a_writer_for_the_resolved_roots(self, tmp_path):
        writer = build_chat_backfill(
            {"enabled": True, "mode": "org+json", "scope": "global"},
            principal_id="local",
            global_root=tmp_path / "chats",
        )

        assert isinstance(writer, ChatImportBackfill)
        assert (tmp_path / "chats").is_dir()

    def test_invalid_values_build_nothing(self, tmp_path):
        writer = build_chat_backfill(
            {"enabled": True, "mode": "yaml"},
            principal_id="local",
            global_root=tmp_path / "chats",
        )

        assert writer is None


CHATS_TEMPLATE_BLOCK = """enabled = false
# mode = "org+json"   # org+json | org | json   (only when enabled)
# scope = "project"   # project | global | both  (only when enabled)"""


class TestAgentWiring:
    def _manager(self, tmp_path: Path, chats_body: str, monkeypatch=None):
        """Build an AgentManager with [chats] overridden in the template.

        Hermetic by construction: HOME is pinned inside tmp_path so
        global-scope [chats] resolves its export root under pytest's tree
        instead of the operator's real ~/.zarathushtra/chats.
        """

        config_file = tmp_path / "config.toml"
        config_file.write_text(
            DEFAULT_CONFIG_TOML.replace(
                CHATS_TEMPLATE_BLOCK,
                chats_body,
                1,
            ),
            encoding="utf-8",
        )
        if monkeypatch is not None:
            monkeypatch.setenv("HOME", str(tmp_path / "home"))
            (tmp_path / "home").mkdir()
        from zara.config import ZaraConfig

        return AgentManager(ZaraConfig(str(config_file)))

    def test_agent_binds_the_backfill_writer_when_enabled(self, tmp_path, monkeypatch):
        manager = self._manager(
            tmp_path,
            'enabled = true\nmode = "org+json"\nscope = "global"\n',
            monkeypatch,
        )

        assert manager.memory_manager._chat_backfill is not None

    def test_agent_binds_nothing_when_disabled(self, tmp_path, monkeypatch):
        manager = self._manager(tmp_path, "enabled = false\n", monkeypatch)

        assert manager.memory_manager._chat_backfill is None

    def test_agent_tolerates_configs_without_the_chats_surface(self):
        """Config doubles (MinimalRuntimeConfig et al.) construct cleanly."""

        from types import SimpleNamespace

        manager = SimpleNamespace(
            config=SimpleNamespace(get_section=lambda _name: {}),
            principal=None,
            memory_manager=SimpleNamespace(principal_id="uid:1", bind_chat_backfill=None),
            _memory_provider_plugin=None,
        )

        AgentManager._bind_chat_backfill(manager)

        assert manager.memory_manager.bind_chat_backfill is None

    def test_agent_backfill_writes_records_on_apply(self, tmp_path, monkeypatch):
        manager = self._manager(
            tmp_path,
            'enabled = true\nmode = "org+json"\nscope = "global"\n',
            monkeypatch,
        )
        global_root = Path(
            manager.memory_manager._chat_backfill._export._roots[0]
        )

        manager.memory_manager.apply_imported_records(
            [make_record()], source="chatgpt"
        )

        assert (global_root / "gpt-conv-1.org").is_file()
        assert global_root.is_relative_to(tmp_path)

    def test_global_scope_wiring_never_touches_the_process_home(
        self, tmp_path, tmp_path_factory, monkeypatch
    ):
        """Hermeticity guard: global-scope wiring must resolve inside tmp_path.

        The wiring tests have no injected root, so a non-hermetic run writes
        the synthetic fixture into the operator's real ~/.zarathushtra/chats.
        The spy home lives outside tmp_path on purpose: any resolved root
        under it proves the suite leaked past pytest's tmp tree.
        """

        spy_home = tmp_path_factory.mktemp("process-home-spy")
        monkeypatch.setenv("HOME", str(spy_home))

        manager = self._manager(
            tmp_path,
            'enabled = true\nmode = "org+json"\nscope = "global"\n',
            monkeypatch,
        )
        manager.memory_manager.apply_imported_records(
            [make_record()], source="chatgpt"
        )

        leaked = sorted(
            str(path) for path in spy_home.rglob("*") if path.is_file()
        )
        assert leaked == [], leaked
        assert not (spy_home / ".zarathushtra" / "chats").exists()
