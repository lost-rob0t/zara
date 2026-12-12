"""Forget/purge: delete_by_source, import application with exclusions, manifest."""

from datetime import datetime, timezone
from types import SimpleNamespace

import pytest

from zara.chat_import.record import ChatRecord
from zara.memory import ImportApplicationResult, MemoryManager, SourcePurgeResult
from zara.memory import MemoryOperationError


class ScriptedCollection:
    def __init__(self) -> None:
        self.upserts = []
        self.query_results = {
            "documents": [[]],
            "ids": [[]],
            "metadatas": [[]],
            "distances": [[]],
        }
        self.queries = []

    def upsert(self, **kwargs):
        self.upserts.append(kwargs)

    def query(self, **kwargs):
        self.queries.append(kwargs)
        return self.query_results

    def get(self, **_kwargs):
        return {
            "ids": [item["ids"][0] for item in self.upserts],
            "documents": [item["documents"][0] for item in self.upserts],
            "metadatas": [item["metadatas"][0] for item in self.upserts],
        }

    def delete(self, ids):
        selected = set(ids)
        self.deleted_ids = getattr(self, "deleted_ids", [])
        self.deleted_ids.extend(ids)
        self.upserts = [item for item in self.upserts if item["ids"][0] not in selected]

    def script(self, entries):
        self.query_results = {
            "documents": [[entry["text"] for entry in entries]],
            "ids": [[entry["id"] for entry in entries]],
            "metadatas": [[entry.get("metadata", {}) for entry in entries]],
            "distances": [[entry["distance"] for entry in entries]],
        }


class RecordingCollection(ScriptedCollection):
    def __init__(self) -> None:
        super().__init__()
        self.deleted_ids = []

    def query(self, **kwargs):
        self.queries.append(kwargs)
        where = kwargs.get("where") or {}
        entries = [
            {
                "id": item["ids"][0],
                "text": item["documents"][0],
                "metadata": item["metadatas"][0],
                "distance": 0.1,
            }
            for item in self.upserts
            if not where
            or item["metadatas"][0].get("principal_id") == where.get("principal_id")
        ]
        self.script(entries)
        return self.query_results


class FlakyDeleteCollection(RecordingCollection):
    def __init__(self) -> None:
        super().__init__()
        self.delete_failures = 1

    def delete(self, ids):
        if self.delete_failures > 0:
            self.delete_failures -= 1
            raise RuntimeError("chroma delete exploded")
        super().delete(ids)


class FailingGetCollection(RecordingCollection):
    def get(self, **_kwargs):
        raise RuntimeError("history read exploded")


class NamedClient:
    def __init__(self, collections):
        self.collections = collections
        self.requested_names = []

    def get_or_create_collection(self, *, name, **_kwargs):
        self.requested_names.append(name)
        if name not in self.collections:
            raise AssertionError(f"unexpected collection creation: {name}")
        return self.collections[name]


class PersistentNamedClient:
    def __init__(self):
        self.collections = {}
        self.requested_names = []

    def get_or_create_collection(self, *, name, **_kwargs):
        self.requested_names.append(name)
        return self.collections.setdefault(name, RecordingCollection())


def install_chroma(monkeypatch, client):
    import zara.memory as memory_module

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(
            Client=lambda: client,
            PersistentClient=lambda path: client,
        ),
    )


def local_manager(monkeypatch, **kwargs) -> MemoryManager:
    import zara.memory as memory_module

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    return MemoryManager(**kwargs)


def chroma_manager(monkeypatch, live, history, social=None, **kwargs) -> MemoryManager:
    install_chroma(
        monkeypatch,
        NamedClient(
            {
                "zara_memory": live,
                "zara_ai_history": history,
                "zara_social": social if social is not None else RecordingCollection(),
            }
        ),
    )
    return MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts], **kwargs
    )


def store_gist(manager, text, source="chatgpt", **kwargs):
    return manager.store_imported_memory(
        text, source=source, kind="imported-chat-gist", **kwargs
    )


def chat_record(**overrides):
    defaults = dict(
        conversation_id="conv-1",
        source="chatgpt",
        title="Lisbon trip",
        created=datetime(2025, 3, 1, 12, 0, tzinfo=timezone.utc),
        updated=datetime(2025, 3, 1, 13, 0, tzinfo=timezone.utc),
        effective_time=datetime(2025, 3, 1, 12, 0, tzinfo=timezone.utc),
        gist="User planned the Lisbon trip with Ana",
        model_era="gpt-4o",
        msg_counts={"user": 2, "assistant": 2},
        provenance={"export_sha": "a" * 64, "record_kind": "conversation"},
    )
    defaults.update(overrides)
    return ChatRecord(**defaults)


def duck_record(**overrides):
    defaults = dict(
        conversation_id="duck-1",
        source="chatgpt",
        title="duck",
        created=None,
        updated=None,
        effective_time=None,
        gist="duck gist text",
        confidence=1.0,
        is_do_not_remember=False,
        memory_scope="personal",
        provenance={},
    )
    defaults.update(overrides)
    return SimpleNamespace(**defaults)


def test_delete_by_source_purges_every_record_of_one_source_across_kinds(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    gist_a = store_gist(manager, "ChatGPT gist one")
    memory_record = manager.store_imported_memory(
        "ChatGPT extracted memory",
        source="chatgpt",
        kind="imported-memory",
    )
    gist_b = store_gist(manager, "ChatGPT gist two", title="second")
    claude_gist = store_gist(manager, "Claude gist", source="claude")
    live_fact = manager.remember_fact("A live fact")

    result = manager.delete_by_source("chatgpt")

    assert isinstance(result, SourcePurgeResult)
    assert result.source == "chatgpt"
    assert result.deleted == 3
    assert result.by_kind == {"imported-chat-gist": 2, "imported-memory": 1}
    assert sorted(history.deleted_ids) == sorted([gist_a, memory_record, gist_b])
    assert live.deleted_ids == []
    remaining = {item["ids"][0] for item in history.upserts}
    assert remaining == {claude_gist}
    retrieved_texts = {entry["text"] for entry in manager.retrieve("live fact")}
    assert "A live fact" in retrieved_texts
    assert "Claude gist" in retrieved_texts
    assert "ChatGPT gist one" not in retrieved_texts
    assert "ChatGPT gist two" not in retrieved_texts
    assert live_fact


def test_delete_by_source_reports_per_collection_breakdown(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "gist one")
    store_gist(manager, "gist two")

    result = manager.delete_by_source("chatgpt")

    assert result.by_collection == {"zara_ai_history": 2}


def test_delete_by_source_breakdown_names_the_memory_mirror_in_fallback(monkeypatch):
    manager = local_manager(monkeypatch)
    store_gist(manager, "fallback gist")

    result = manager.delete_by_source("chatgpt")

    assert result.by_collection == {"memory": 1}
    assert result.deleted == 1


def test_delete_by_source_is_all_or_nothing_when_the_collection_delete_fails(monkeypatch):
    live = RecordingCollection()
    history = FlakyDeleteCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "gist one", conversation_id="c1")
    store_gist(manager, "gist two", conversation_id="c2")
    store_gist(manager, "claude gist", source="claude", conversation_id="c3")

    with pytest.raises(MemoryOperationError, match="purge"):
        manager.delete_by_source("chatgpt")

    assert history.deleted_ids == []
    stored_ids = {item["ids"][0] for item in history.upserts}
    assert len(stored_ids) == 3
    assert {item["metadatas"][0]["source"] for item in history.upserts} == {
        "chatgpt",
        "claude",
    }
    assert live.deleted_ids == []

    history.delete_failures = 0
    result = manager.delete_by_source("chatgpt")

    assert result.deleted == 2
    assert len(history.upserts) == 1
    assert history.upserts[0]["metadatas"][0]["source"] == "claude"


def test_delete_by_source_is_all_or_nothing_when_the_history_read_fails(monkeypatch):
    live = RecordingCollection()
    history = FailingGetCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "gist one")

    with pytest.raises(MemoryOperationError, match="could not be read"):
        manager.delete_by_source("chatgpt")

    assert len(history.upserts) == 1
    assert live.deleted_ids == []


def test_delete_by_source_never_touches_foreign_records_in_a_shared_collection(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    history.upsert(
        ids=["foreign-1"],
        documents=["foreign chatgpt gist"],
        metadatas=[
            {
                "kind": "imported-chat-gist",
                "tags": "",
                "source": "chatgpt",
                "principal_id": "uid:999",
            }
        ],
    )
    own_id = store_gist(manager, "own chatgpt gist")

    result = manager.delete_by_source("chatgpt")

    assert result.deleted == 1
    assert history.deleted_ids == [own_id]
    remaining_ids = {item["ids"][0] for item in history.upserts}
    assert remaining_ids == {"foreign-1"}


def test_delete_by_source_keeps_live_memories_and_sessions_structurally_untouched(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    manager.remember_fact("A live fact")
    manager.store_session_summary("s1", "A live summary")
    manager.start_session(session_id="s1")
    manager.add_message("s1", "user", "hello")
    store_gist(manager, "imported gist")

    result = manager.delete_by_source("chatgpt")

    assert result.deleted == 1
    assert live.deleted_ids == []
    assert live.upserts
    kinds = {entry["metadata"]["kind"] for entry in manager.list_memories()}
    assert kinds == {"fact", "summary"}
    assert manager.sessions["s1"] == [("user", "hello")]
    assert manager.current_session_id == "s1"


def test_delete_by_source_validation_and_empty_results(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "gist one")

    for bad_source in ("", "   ", " chatgpt"):
        with pytest.raises(ValueError):
            manager.delete_by_source(bad_source)
    assert history.deleted_ids == []

    unknown = manager.delete_by_source("claude")

    assert unknown == SourcePurgeResult(
        source="claude", deleted=0, by_kind={}, by_collection={}
    )
    assert history.deleted_ids == []

    disabled = MemoryManager(enabled=False)
    disabled_result = disabled.delete_by_source("chatgpt")

    assert disabled_result.source == "chatgpt"
    assert disabled_result.deleted == 0
    assert disabled_result.by_kind == {}


def test_rebuild_imported_source_reports_the_same_count_as_delete_by_source(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "gist one")
    store_gist(manager, "gist two")

    purge = manager.delete_by_source("chatgpt")
    assert purge.deleted == 2

    store_gist(manager, "gist one again")
    store_gist(manager, "gist two again")
    rebuilt = manager.rebuild_imported_source("chatgpt")

    assert rebuilt == 2
    assert history.upserts == []


def test_apply_imported_records_stores_real_chat_records_with_provenance(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    conversation = chat_record()
    project = chat_record(
        conversation_id="proj-1",
        title="Star project",
        gist="Project context notes for the star work",
        created=datetime(2025, 5, 1, 9, 0, tzinfo=timezone.utc),
        updated=datetime(2025, 5, 1, 9, 0, tzinfo=timezone.utc),
        effective_time=datetime(2025, 5, 1, 9, 0, tzinfo=timezone.utc),
        provenance={"export_sha": "b" * 64, "record_kind": "project_context"},
    )

    result = manager.apply_imported_records([conversation, project], source="chatgpt")

    assert isinstance(result, ImportApplicationResult)
    assert result.source == "chatgpt"
    assert result.stored == 2
    assert len(result.record_ids) == 2
    assert all(result.record_ids)
    assert result.skipped_excluded == ()
    assert result.skipped_do_not_remember == ()
    assert len(history.upserts) == 2
    conversation_metadata = history.upserts[0]["metadatas"][0]
    assert conversation_metadata["kind"] == "imported-chat-gist"
    assert conversation_metadata["source"] == "chatgpt"
    assert conversation_metadata["conversation_id"] == "conv-1"
    assert conversation_metadata["export_sha"] == "a" * 64
    assert conversation_metadata["title"] == "Lisbon trip"
    assert conversation_metadata["confidence"] == 1.0
    assert conversation_metadata["created_at"] == "2025-03-01T12:00:00+00:00"
    assert conversation_metadata["updated_at"] == "2025-03-01T13:00:00+00:00"
    assert conversation_metadata["effective_time"] == "2025-03-01T12:00:00+00:00"
    project_metadata = history.upserts[1]["metadatas"][0]
    assert project_metadata["kind"] == "imported-memory"
    assert project_metadata["conversation_id"] == "proj-1"
    entries = manager.retrieve("Lisbon trip with Ana")
    assert {entry["origin"] for entry in entries} == {"imported"}
    assert {entry["text"] for entry in entries} == {
        "User planned the Lisbon trip with Ana",
        "Project context notes for the star work",
    }
    lisbon = next(entry for entry in entries if entry["title"] == "Lisbon trip")
    assert lisbon["source"] == "chatgpt"


def test_apply_imported_records_flags_and_user_exclusions_never_reach_the_store(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    records = [
        chat_record(conversation_id="conv-keep"),
        chat_record(conversation_id="conv-flag", is_do_not_remember=True),
        chat_record(conversation_id="conv-excl"),
    ]

    result = manager.apply_imported_records(
        records,
        source="chatgpt",
        exclude_conversation_ids=["conv-excl"],
    )

    assert result.stored == 1
    assert result.skipped_do_not_remember == ("conv-flag",)
    assert result.skipped_excluded == ("conv-excl",)
    assert len(history.upserts) == 1
    assert history.upserts[0]["metadatas"][0]["conversation_id"] == "conv-keep"


def test_apply_imported_records_user_exclusion_takes_precedence_over_flag(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    result = manager.apply_imported_records(
        [chat_record(conversation_id="conv-1", is_do_not_remember=True)],
        source="chatgpt",
        exclude_conversation_ids=["conv-1"],
    )

    assert result.stored == 0
    assert result.skipped_excluded == ("conv-1",)
    assert result.skipped_do_not_remember == ()
    assert history.upserts == []


def test_apply_imported_records_refuses_non_personal_scope_records(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    records = [
        chat_record(conversation_id="conv-keep"),
        chat_record(conversation_id="conv-social", memory_scope="social"),
    ]

    with pytest.raises(ValueError, match="social"):
        manager.apply_imported_records(records, source="chatgpt")

    assert history.upserts == []


def test_apply_imported_records_rejects_invalid_records_without_storing_anything(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    with pytest.raises(ValueError, match="conv-blank"):
        manager.apply_imported_records(
            [chat_record(conversation_id="conv-blank", gist="   ")],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="source"):
        manager.apply_imported_records(
            [chat_record(source="claude")],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="conversation_id"):
        manager.apply_imported_records(
            [duck_record(conversation_id="")],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="title"):
        manager.apply_imported_records(
            [duck_record(title=5)],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="provenance must be a mapping"):
        manager.apply_imported_records(
            [duck_record(provenance="junk")],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="export_sha"):
        manager.apply_imported_records(
            [duck_record(provenance={"export_sha": 5})],
            source="chatgpt",
        )
    assert history.upserts == []

    with pytest.raises(ValueError, match="must be a datetime or None"):
        manager.apply_imported_records(
            [duck_record(created="2025-03-01T12:00:00+00:00")],
            source="chatgpt",
        )
    assert history.upserts == []


def test_apply_imported_records_accepts_duck_records_without_provenance(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    result = manager.apply_imported_records(
        [duck_record(provenance=None)],
        source="chatgpt",
    )

    assert result.stored == 1
    assert len(history.upserts) == 1
    metadata = history.upserts[0]["metadatas"][0]
    assert metadata["export_sha"] == ""
    assert metadata["conversation_id"] == "duck-1"


def test_apply_imported_records_validates_the_exclusion_list_itself(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    with pytest.raises(ValueError, match="exclude_conversation_ids"):
        manager.apply_imported_records(
            [chat_record()],
            source="chatgpt",
            exclude_conversation_ids=["conv-1", ""],
        )
    with pytest.raises(ValueError, match="exclude_conversation_ids"):
        manager.apply_imported_records(
            [chat_record()],
            source="chatgpt",
            exclude_conversation_ids=[" conv-1 "],
        )
    with pytest.raises(ValueError, match="exclude_conversation_ids"):
        manager.apply_imported_records(
            [chat_record()],
            source="chatgpt",
            exclude_conversation_ids="conv-1",
        )
    assert history.upserts == []


def test_apply_imported_records_skips_flagged_records_without_string_ids(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    result = manager.apply_imported_records(
        [
            duck_record(is_do_not_remember=True),
            duck_record(conversation_id=7, is_do_not_remember=True),
            chat_record(conversation_id="conv-keep"),
        ],
        source="chatgpt",
    )

    assert result.stored == 1
    assert result.skipped_do_not_remember == ("duck-1",)
    assert result.skipped_excluded == ()
    assert len(history.upserts) == 1
    assert history.upserts[0]["metadatas"][0]["conversation_id"] == "conv-keep"


def test_apply_imported_records_empty_batch_and_disabled_manager(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    empty = manager.apply_imported_records([], source="chatgpt")

    assert empty.stored == 0
    assert empty.record_ids == ()
    assert history.upserts == []

    disabled = MemoryManager(enabled=False)
    disabled_result = disabled.apply_imported_records(
        [chat_record()],
        source="chatgpt",
    )

    assert disabled_result.stored == 0
    assert disabled_result.record_ids == ()
    assert disabled_result.skipped_excluded == ()
    assert disabled_result.skipped_do_not_remember == ()


def test_apply_imported_records_lands_in_memory_fallback_and_purges(monkeypatch):
    manager = local_manager(monkeypatch)

    result = manager.apply_imported_records(
        [chat_record(conversation_id="c1"), chat_record(conversation_id="c2")],
        source="chatgpt",
        exclude_conversation_ids=["c2"],
    )

    assert result.stored == 1
    assert len(manager._history_memories) == 1
    listed = manager.list_memories(include_kinds=["imported-chat-gist"])
    assert [entry["metadata"]["conversation_id"] for entry in listed] == ["c1"]

    purge = manager.delete_by_source("chatgpt")

    assert purge.deleted == 1
    assert purge.by_collection == {"memory": 1}
    assert manager.list_memories(include_kinds=["imported-chat-gist"]) == []


def test_import_manifest_answers_survive_restart(monkeypatch):
    client = PersistentNamedClient()
    install_chroma(monkeypatch, client)
    first = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    first.apply_imported_records(
        [
            chat_record(conversation_id="c1"),
            chat_record(
                conversation_id="c2",
                gist="Undated second conversation",
                created=None,
                updated=None,
                effective_time=None,
            ),
        ],
        source="chatgpt",
    )
    before = first.import_source_summaries()
    assert len(before) == 1
    assert before[0]["records"] == 2
    assert before[0]["undated"] == 1

    second = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    assert second.import_source_summaries() == before

    purge = second.delete_by_source("chatgpt")

    assert purge.deleted == 2
    assert purge.by_collection == {"zara_ai_history": 2}
    assert second.import_source_summaries() == []
    assert len(client.collections["zara_ai_history"].upserts) == 0


def test_import_source_summaries_reports_counts_kinds_conversations_and_windows(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(
        manager,
        "older gist",
        conversation_id="c1",
        effective_time="2024-11-15T10:00:00+00:00",
        export_sha="sha-2",
    )
    store_gist(
        manager,
        "newer gist",
        conversation_id="c2",
        effective_time="2026-12-09T09:00:00+01:00",
        export_sha="sha-1",
    )
    manager.store_imported_memory(
        "ChatGPT extracted memory",
        source="chatgpt",
        kind="imported-memory",
    )
    store_gist(
        manager,
        "claude context",
        source="claude",
        conversation_id="proj-1",
        effective_time="2025-06-01T08:00:00+00:00",
        export_sha="sha-c",
    )
    manager.store_imported_memory(
        "Claude project memory",
        source="claude",
        kind="imported-memory",
        conversation_id="proj-1",
        effective_time="2025-06-01T08:00:00+00:00",
        export_sha="sha-c",
    )
    manager.remember_fact("A live fact")

    summaries = manager.import_source_summaries()

    assert [summary["source"] for summary in summaries] == ["chatgpt", "claude"]
    chatgpt = summaries[0]
    assert chatgpt["records"] == 3
    assert chatgpt["kinds"] == {"imported-chat-gist": 2, "imported-memory": 1}
    assert chatgpt["conversations"] == 2
    assert chatgpt["earliest"] == "2024-11-15T10:00:00+00:00"
    assert chatgpt["latest"] == "2026-12-09T08:00:00+00:00"
    assert chatgpt["undated"] == 1
    assert chatgpt["export_shas"] == ["sha-1", "sha-2"]
    claude = summaries[1]
    assert claude["records"] == 2
    assert claude["kinds"] == {"imported-chat-gist": 1, "imported-memory": 1}
    assert claude["conversations"] == 1
    assert claude["earliest"] == "2025-06-01T08:00:00+00:00"
    assert claude["undated"] == 0
    assert "agent" not in {summary["source"] for summary in summaries}


def test_import_source_summaries_empty_and_undated_only(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)

    assert manager.import_source_summaries() == []

    store_gist(manager, "undated gist")
    summaries = manager.import_source_summaries()

    assert len(summaries) == 1
    assert summaries[0]["records"] == 1
    assert summaries[0]["undated"] == 1
    assert summaries[0]["earliest"] is None
    assert summaries[0]["latest"] is None

    disabled = MemoryManager(enabled=False)
    assert disabled.import_source_summaries() == []


def test_import_source_summaries_skip_foreign_and_sourceless_records(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(manager, "owned gist", conversation_id="c1")
    history.upsert(
        ids=["foreign-1"],
        documents=["foreign gist"],
        metadatas=[
            {
                "kind": "imported-chat-gist",
                "tags": "",
                "source": "chatgpt",
                "principal_id": "uid:999",
            }
        ],
    )
    history.upsert(
        ids=["sourceless-1"],
        documents=["orphan record"],
        metadatas=[
            {
                "kind": "imported-chat-gist",
                "tags": "",
                "principal_id": manager.principal_id,
            }
        ],
    )

    summaries = manager.import_source_summaries()

    assert len(summaries) == 1
    assert summaries[0]["source"] == "chatgpt"
    assert summaries[0]["records"] == 1
    assert summaries[0]["conversations"] == 1


def test_import_source_summaries_windows_use_conversation_time_not_ingest_time(
    monkeypatch,
):
    live = RecordingCollection()
    history = RecordingCollection()
    manager = chroma_manager(monkeypatch, live, history)
    store_gist(
        manager,
        "old conversation",
        conversation_id="c1",
        effective_time="2020-01-01T00:00:00+02:00",
    )

    summaries = manager.import_source_summaries()

    assert summaries[0]["earliest"] == "2019-12-31T22:00:00+00:00"
    assert summaries[0]["latest"] == "2019-12-31T22:00:00+00:00"
