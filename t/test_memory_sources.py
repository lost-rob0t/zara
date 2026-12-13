"""Multi-source memory: imported-history collections, weighted merge, rebuild."""

from types import SimpleNamespace

import pytest

from zara.agent.tools.memory_tools import build_memory_list_tool
from zara.memory import MemoryManager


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
    """Stores real upserts and answers queries with everything it holds."""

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
    """Keeps collections across manager constructions like a real chroma store."""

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


def scripted_manager(monkeypatch, live, history=None, social=None, **kwargs) -> MemoryManager:
    collections = {
        "zara_memory": live,
        "zara_ai_history": history if history is not None else ScriptedCollection(),
        "zara_social": social if social is not None else ScriptedCollection(),
    }
    install_chroma(monkeypatch, NamedClient(collections))
    manager = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts], **kwargs
    )
    if history is not None:
        manager._ensure_history_collection()
    return manager


def gist(text, memory_id, distance=0.1, source="chatgpt", metadata=None):
    base = {"kind": "imported-chat-gist", "tags": "", "source": source}
    base.update(metadata or {})
    return {"id": memory_id, "text": text, "metadata": base, "distance": distance}


def test_imported_memory_stores_full_provenance_metadata(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    install_chroma(monkeypatch, NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()}))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    memory_id = manager.store_imported_memory(
        "User planned the Lisbon trip with Ana",
        source="chatgpt",
        kind="imported-chat-gist",
        conversation_id="conv-123",
        export_sha="abc123",
        title="Lisbon planning",
        confidence=0.8,
        tags=["travel"],
        created="2024-05-01T10:00:00+00:00",
        updated="2024-05-01T12:00:00+00:00",
        effective_time="2024-05-01T09:30:00+00:00",
    )

    assert memory_id
    assert live.upserts == []
    metadata = history.upserts[0]["metadatas"][0]
    assert metadata["kind"] == "imported-chat-gist"
    assert metadata["source"] == "chatgpt"
    assert metadata["conversation_id"] == "conv-123"
    assert metadata["export_sha"] == "abc123"
    assert metadata["title"] == "Lisbon planning"
    assert metadata["confidence"] == 0.8
    assert metadata["created_at"] == "2024-05-01T10:00:00+00:00"
    assert metadata["updated_at"] == "2024-05-01T12:00:00+00:00"
    assert metadata["effective_time"] == "2024-05-01T09:30:00+00:00"
    assert metadata["session_id"] == ""
    assert metadata["principal_id"]


def test_imported_memory_lands_in_history_collection_not_live(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    client = NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()})
    install_chroma(monkeypatch, client)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    manager.remember_fact("A live fact")
    manager.store_imported_memory(
        "An imported gist", source="chatgpt", kind="imported-chat-gist"
    )

    assert client.requested_names == ["zara_memory", "zara_ai_history", "zara_social"]
    assert len(live.upserts) == 1
    assert len(history.upserts) == 1
    assert history.upserts[0]["metadatas"][0]["source"] == "chatgpt"


def test_imported_memory_without_conversation_time_stays_undated(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.store_imported_memory(
        "An undated imported gist", source="chatgpt", kind="imported-chat-gist"
    )

    metadata = manager._history_memories[0]["metadata"]
    assert "effective_time" not in metadata
    assert metadata["updated_at"] == metadata["created_at"]

    results = manager.retrieve(
        "imported gist",
        time_start="2024-01-01T00:00:00+00:00",
        time_end="2024-12-31T00:00:00+00:00",
    )
    assert [entry["text"] for entry in results] == ["An undated imported gist"]
    assert results[0]["dated"] is False
    assert results[0]["effective_time"] is None


def test_imported_memory_defaults_created_to_ingest_time(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.store_imported_memory(
        "A backfilled memory", source="chatgpt", kind="imported-memory"
    )

    metadata = manager._history_memories[0]["metadata"]
    assert metadata["created_at"]
    assert metadata["updated_at"] == metadata["created_at"]
    assert metadata["kind"] == "imported-memory"
    assert "confidence" not in metadata
    assert metadata["conversation_id"] == ""
    assert metadata["export_sha"] == ""
    assert metadata["title"] == ""


@pytest.mark.parametrize(
    "kwargs",
    [
        {"source": "", "kind": "imported-chat-gist"},
        {"source": "  ", "kind": "imported-chat-gist"},
        {"source": " chatgpt ", "kind": "imported-chat-gist"},
        {"source": "chatgpt", "kind": "fact"},
        {"source": "chatgpt", "kind": ""},
        {"source": "chatgpt", "kind": "imported-chat-gist", "confidence": 1.5},
        {"source": "chatgpt", "kind": "imported-chat-gist", "confidence": -0.1},
        {"source": "chatgpt", "kind": "imported-chat-gist", "confidence": "high"},
        {
            "source": "chatgpt",
            "kind": "imported-chat-gist",
            "effective_time": "not-a-time",
        },
        {
            "source": "chatgpt",
            "kind": "imported-chat-gist",
            "created": "2024-13-40T99:00:00",
        },
    ],
)
def test_imported_memory_validates_provenance(monkeypatch, kwargs):
    manager = local_manager(monkeypatch)

    with pytest.raises(ValueError):
        manager.store_imported_memory("A gist", **kwargs)
    assert manager._history_memories == []


def test_imported_records_are_not_deduplicated(monkeypatch):
    manager = local_manager(monkeypatch)
    first = manager.store_imported_memory(
        "Same gist text", source="chatgpt", kind="imported-chat-gist",
        conversation_id="conv-1",
    )
    second = manager.store_imported_memory(
        "Same gist text", source="chatgpt", kind="imported-chat-gist",
        conversation_id="conv-2",
    )

    assert first != second
    assert len(manager._history_memories) == 2


def test_history_collections_are_per_principal_namespaced(monkeypatch):
    from zara.server import PrincipalContext

    import hashlib

    digest = hashlib.blake2s(b"user:alice", digest_size=10).hexdigest()
    live = RecordingCollection()
    history = RecordingCollection()
    client = NamedClient(
        {
            f"zara_memory_{digest}": live,
            f"zara_ai_history_{digest}": history,
            f"zara_social_{digest}": ScriptedCollection(),
        }
    )
    install_chroma(monkeypatch, client)
    principal = PrincipalContext(kind="authenticated", principal_id="user:alice")
    manager = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal,
    )
    manager.store_imported_memory(
        "Alice's private gist", source="chatgpt", kind="imported-chat-gist"
    )

    assert client.requested_names == [
        f"zara_memory_{digest}",
        f"zara_ai_history_{digest}",
        f"zara_social_{digest}",
    ]
    metadata = history.upserts[0]["metadatas"][0]
    assert metadata["principal_id"] == "user:alice"


def test_default_retrieve_merges_imported_below_live_at_equal_similarity(monkeypatch):
    live = ScriptedCollection()
    live.script(
        [
            {
                "id": "live-1",
                "text": "fence dispute neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.2,
            }
        ]
    )
    history = ScriptedCollection()
    history.script([gist("fence dispute neighbour", "import-1", distance=0.2)])
    manager = scripted_manager(monkeypatch, live, history)

    results = manager.retrieve("fence dispute")

    assert [entry["id"] for entry in results] == ["live-1", "import-1"]
    assert results[0]["origin"] == "live"
    assert results[1]["origin"] == "imported"
    assert results[0]["source"] is None
    assert results[1]["source"] == "chatgpt"


def test_imported_rank_weight_is_configurable(monkeypatch):
    live = ScriptedCollection()
    live.script(
        [
            {
                "id": "live-1",
                "text": "fence dispute neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.2,
            }
        ]
    )
    history = ScriptedCollection()
    history.script([gist("fence dispute neighbour", "import-1", distance=0.2)])
    manager = scripted_manager(
        monkeypatch, live, history, settings={"imported_rank_weight": 1.2}
    )

    results = manager.retrieve("fence dispute")

    assert [entry["id"] for entry in results] == ["import-1", "live-1"]


def test_per_source_rank_weight_overrides_the_imported_default(monkeypatch):
    history = ScriptedCollection()
    history.script(
        [
            gist("fence dispute neighbour", "chatgpt-1", distance=0.2, source="chatgpt"),
            gist("fence dispute neighbour", "claude-1", distance=0.2, source="claude"),
        ]
    )
    live = ScriptedCollection()
    live.script(
        [
            {
                "id": "live-1",
                "text": "fence dispute neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.2,
            }
        ]
    )
    manager = scripted_manager(
        monkeypatch, live, history, settings={"source_rank_weights": {"chatgpt": 1.5}}
    )

    results = manager.retrieve("fence dispute")

    assert [entry["id"] for entry in results] == ["chatgpt-1", "live-1", "claude-1"]


@pytest.mark.parametrize(
    "settings",
    [
        {"live_rank_weight": 0},
        {"imported_rank_weight": -0.5},
        {"source_rank_weights": {"chatgpt": 0}},
        {"source_rank_weights": {"chatgpt": float("inf")}},
        {"source_rank_weights": {"chatgpt": "high"}},
        {"live_rank_weight": "heavy"},
    ],
)
def test_invalid_rank_weights_are_rejected(monkeypatch, settings):
    with pytest.raises(ValueError):
        local_manager(monkeypatch, settings=settings)


def test_imported_kinds_flow_through_default_retrieval_and_filters(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("A live fact about the fence")
    manager.store_imported_memory(
        "An imported gist about the fence",
        source="chatgpt",
        kind="imported-chat-gist",
    )
    manager.store_imported_memory(
        "An imported memory about the fence",
        source="chatgpt",
        kind="imported-memory",
    )

    default_results = manager.retrieve("fence")
    assert sorted(
        entry["metadata"]["kind"] for entry in default_results
    ) == ["fact", "imported-chat-gist", "imported-memory"]

    gists = manager.retrieve("fence", include_kinds=("imported-chat-gist",))
    assert [entry["metadata"]["kind"] for entry in gists] == ["imported-chat-gist"]

    live_only = manager.retrieve("fence", include_kinds=("fact",))
    assert [entry["metadata"]["kind"] for entry in live_only] == ["fact"]


def test_retrieval_entries_surface_imported_provenance(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.store_imported_memory(
        "The Lisbon gist",
        source="chatgpt",
        kind="imported-chat-gist",
        conversation_id="conv-9",
        export_sha="sha-9",
        title="Lisbon",
        confidence=0.9,
        effective_time="2024-05-01T09:00:00+00:00",
    )
    manager.remember_fact("A live fence fact")

    results = manager.retrieve("lisbon fence")

    imported = next(entry for entry in results if entry["origin"] == "imported")
    assert imported["source"] == "chatgpt"
    assert imported["conversation_id"] == "conv-9"
    assert imported["export_sha"] == "sha-9"
    assert imported["title"] == "Lisbon"
    assert imported["confidence"] == 0.9
    live = next(entry for entry in results if entry["origin"] == "live")
    assert live["source"] == "agent"
    assert live["conversation_id"] is None
    assert live["export_sha"] is None
    assert live["title"] is None
    assert live["confidence"] is None


def test_rebuild_imported_source_wipes_only_that_source(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    install_chroma(monkeypatch, NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()}))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    manager.remember_fact("A live fact that must survive")
    manager.store_imported_memory(
        "Old chatgpt gist one", source="chatgpt", kind="imported-chat-gist"
    )
    manager.store_imported_memory(
        "Old chatgpt gist two", source="chatgpt", kind="imported-chat-gist"
    )
    manager.store_imported_memory(
        "A claude gist that must survive", source="claude", kind="imported-chat-gist"
    )

    deleted = manager.rebuild_imported_source("chatgpt")

    assert deleted == 2
    assert live.deleted_ids == []
    assert len(live.upserts) == 1
    remaining_sources = sorted(
        item["metadatas"][0]["source"] for item in history.upserts
    )
    assert remaining_sources == ["claude"]

    results = manager.retrieve("gist fact")
    assert sorted(entry["source"] for entry in results) == ["agent", "claude"]


def test_rebuild_imported_source_validates_and_tolerates_empty(monkeypatch):
    manager = local_manager(monkeypatch)

    with pytest.raises(ValueError):
        manager.rebuild_imported_source("  ")
    assert manager.rebuild_imported_source("chatgpt") == 0

    manager.store_imported_memory(
        "A gist", source="claude", kind="imported-chat-gist"
    )
    assert manager.rebuild_imported_source("chatgpt") == 0
    assert len(manager._history_memories) == 1


def test_rebuild_on_disabled_memory_is_a_noop():
    manager = MemoryManager(enabled=False)
    assert manager.rebuild_imported_source("chatgpt") == 0


def test_import_upsert_failure_falls_back_to_history_mirror(monkeypatch):
    class FailingHistoryCollection(RecordingCollection):
        def upsert(self, **kwargs):
            raise RuntimeError("history backend refused")

    live = RecordingCollection()
    history = FailingHistoryCollection()
    install_chroma(monkeypatch, NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()}))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    memory_id = manager.store_imported_memory(
        "A gist during an outage", source="chatgpt", kind="imported-chat-gist"
    )

    assert memory_id
    assert manager.health_status == "local_fallback"
    assert len(live.upserts) == 0
    assert manager._history_memories[0]["metadata"]["source"] == "chatgpt"
    assert manager._memories == []


def test_local_fallback_merges_imported_with_live_weighting(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("The fence dispute neighbour story")
    manager.store_imported_memory(
        "The fence dispute neighbour story",
        source="chatgpt",
        kind="imported-chat-gist",
        effective_time="2024-05-01T09:00:00+00:00",
    )

    results = manager.retrieve("fence dispute neighbour")

    assert [entry["origin"] for entry in results] == ["live", "imported"]


def test_local_fallback_imported_weight_can_flip_the_order(monkeypatch):
    manager = local_manager(
        monkeypatch, settings={"imported_rank_weight": 1.2}
    )
    manager.remember_fact("The fence dispute neighbour story")
    manager.store_imported_memory(
        "The fence dispute neighbour story",
        source="chatgpt",
        kind="imported-chat-gist",
        effective_time="2024-05-01T09:00:00+00:00",
    )

    results = manager.retrieve("fence dispute neighbour")

    assert [entry["origin"] for entry in results] == ["imported", "live"]


def test_sort_by_time_merges_sources_newest_first_across_origins(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("A live fact", effective_time="2024-08-01T10:00:00+00:00")
    manager.store_imported_memory(
        "An older imported gist",
        source="chatgpt",
        kind="imported-chat-gist",
        effective_time="2023-02-01T10:00:00+00:00",
    )
    manager.store_imported_memory(
        "An undated imported gist",
        source="chatgpt",
        kind="imported-chat-gist",
    )

    results = manager.retrieve("imported live fact gist", sort_by_time=True)

    assert [entry["text"] for entry in results] == [
        "A live fact",
        "An older imported gist",
        "An undated imported gist",
    ]
    assert [entry["origin"] for entry in results] == [
        "live",
        "imported",
        "imported",
    ]


def test_clear_principal_state_destroys_imported_records(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    install_chroma(monkeypatch, NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()}))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    manager.remember_fact("A live fact")
    manager.store_imported_memory(
        "An imported gist", source="chatgpt", kind="imported-chat-gist"
    )

    manager.clear_principal_state()

    assert live.upserts == []
    assert history.upserts == []
    assert manager._memories == []
    assert manager._history_memories == []


def test_list_memories_merges_sources_and_filters_kinds(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("A live fact")
    manager.store_imported_memory(
        "An imported gist", source="chatgpt", kind="imported-chat-gist"
    )

    everything = manager.list_memories()
    assert sorted(record["metadata"]["kind"] for record in everything) == [
        "fact",
        "imported-chat-gist",
    ]

    gists = manager.list_memories(include_kinds=("imported-chat-gist",))
    assert [record["metadata"]["kind"] for record in gists] == ["imported-chat-gist"]


def test_memory_list_tool_accepts_imported_kinds():
    captured = {}

    def list_memories(**kwargs):
        captured.update(kwargs)
        return []

    manager = SimpleNamespace(list_memories=list_memories)
    tool = build_memory_list_tool(manager)

    result = tool.invoke({"limit": 5, "kind": "imported-chat-gist"})

    assert result == "No memories stored."
    assert captured["include_kinds"] == ["imported-chat-gist"]


def test_configured_backfill_sources_warn_loudly_without_chroma(monkeypatch, caplog):
    import logging

    with caplog.at_level(logging.WARNING, logger="zara.memory"):
        manager = local_manager(
            monkeypatch, settings={"imported_sources": ["chatgpt", "claude"]}
        )

    assert manager.health_status == "local_fallback"
    assert any(
        "chatgpt" in record.message and "claude" in record.message
        for record in caplog.records
        if record.levelno == logging.WARNING
    )


def test_configured_backfill_sources_warn_when_memory_disabled(caplog):
    import logging

    with caplog.at_level(logging.WARNING, logger="zara.memory"):
        MemoryManager(enabled=False, settings={"imported_sources": ["chatgpt"]})

    assert any(
        "chatgpt" in record.message
        for record in caplog.records
        if record.levelno == logging.WARNING
    )


def test_no_backfill_warning_without_configured_sources(monkeypatch, caplog):
    import logging

    with caplog.at_level(logging.WARNING, logger="zara.memory"):
        manager = local_manager(monkeypatch)

    assert manager.health_status == "local_fallback"
    assert not any(
        "backfill" in record.message.lower()
        for record in caplog.records
        if record.levelno == logging.WARNING
    )


def test_no_backfill_warning_when_chroma_is_healthy(monkeypatch, caplog):
    import logging

    live = RecordingCollection()
    history = RecordingCollection()
    install_chroma(monkeypatch, NamedClient({"zara_memory": live, "zara_ai_history": history, "zara_social": ScriptedCollection()}))

    with caplog.at_level(logging.WARNING, logger="zara.memory"):
        manager = MemoryManager(
            embedding_function=lambda texts: [[1.0] for _ in texts],
            settings={"imported_sources": ["chatgpt"]},
        )

    assert manager.health_status == "persistent"
    assert not any(
        record.levelno == logging.WARNING for record in caplog.records
    )


def test_persisted_history_survives_restart_for_retrieval_and_rebuild(monkeypatch):
    client = PersistentNamedClient()
    install_chroma(monkeypatch, client)

    first = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    first.store_imported_memory(
        "Lisbon planning gist", source="chatgpt", kind="imported-chat-gist"
    )
    first.store_imported_memory(
        "Claude session gist", source="claude", kind="imported-chat-gist"
    )

    second = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = second.retrieve("lisbon planning gist")
    assert sorted(entry["source"] for entry in results) == ["chatgpt", "claude"]

    deleted = second.rebuild_imported_source("chatgpt")
    assert deleted == 1

    remaining = second.retrieve("gist")
    assert sorted(entry["source"] for entry in remaining) == ["claude"]
    assert client.collections["zara_memory"].deleted_ids == []


def test_undated_import_penalty_composes_with_rank_weight_chroma(monkeypatch):
    live = ScriptedCollection()
    live.script(
        [
            {
                "id": "live-1",
                "text": "fence dispute neighbour",
                "metadata": {
                    "kind": "fact",
                    "tags": "",
                    "effective_time": "2024-05-01T10:00:00+00:00",
                },
                "distance": 0.2,
            }
        ]
    )
    history = ScriptedCollection()
    history.script([gist("fence dispute neighbour", "import-1", distance=0.2)])
    manager = scripted_manager(
        monkeypatch, live, history, settings={"imported_rank_weight": 1.2}
    )

    boosted = manager.retrieve("fence dispute neighbour")
    assert [entry["id"] for entry in boosted] == ["live-1", "import-1"]

    history.script(
        [
            gist(
                "fence dispute neighbour",
                "import-1",
                distance=0.2,
                metadata={"effective_time": "2024-05-01T10:00:00+00:00"},
            )
        ]
    )
    dated = manager.retrieve("fence dispute neighbour")
    assert [entry["id"] for entry in dated] == ["import-1", "live-1"]


def test_undated_import_penalty_composes_with_rank_weight_local(monkeypatch):
    undated = local_manager(monkeypatch, settings={"imported_rank_weight": 1.2})
    undated.remember_fact(
        "The fence dispute neighbour story",
        effective_time="2024-05-01T10:00:00+00:00",
    )
    undated.store_imported_memory(
        "The fence dispute neighbour story",
        source="chatgpt",
        kind="imported-chat-gist",
    )

    assert [entry["origin"] for entry in undated.retrieve("fence dispute neighbour")] == [
        "live",
        "imported",
    ]

    dated = local_manager(monkeypatch, settings={"imported_rank_weight": 1.2})
    dated.remember_fact(
        "The fence dispute neighbour story",
        effective_time="2024-05-01T10:00:00+00:00",
    )
    dated.store_imported_memory(
        "The fence dispute neighbour story",
        source="chatgpt",
        kind="imported-chat-gist",
        effective_time="2024-05-01T10:00:00+00:00",
    )

    assert [entry["origin"] for entry in dated.retrieve("fence dispute neighbour")] == [
        "imported",
        "live",
    ]
