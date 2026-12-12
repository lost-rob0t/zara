from types import SimpleNamespace

import pytest

from zara.agent import AgentManager
from zara.memory import MemoryManager, memory_entry_date_suffix
from zara.agent.tools.memory_tools import build_memory_list_tool, build_recall_tool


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
        self.upserts = [item for item in self.upserts if item["ids"][0] not in selected]

    def script(self, entries):
        self.query_results = {
            "documents": [[entry["text"] for entry in entries]],
            "ids": [[entry["id"] for entry in entries]],
            "metadatas": [[entry.get("metadata", {}) for entry in entries]],
            "distances": [[entry["distance"] for entry in entries]],
        }


class ScriptedClient:
    def __init__(self, collection):
        self.collection = collection
        self.other_collections = {}

    def get_or_create_collection(self, *, name="zara_memory", **_kwargs):
        if name == "zara_memory":
            return self.collection
        return self.other_collections.setdefault(name, ScriptedCollection())


def install_chroma(monkeypatch, collection):
    import zara.memory as memory_module

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(
            Client=lambda: ScriptedClient(collection),
            PersistentClient=lambda path: ScriptedClient(collection),
        ),
    )


def local_manager(monkeypatch, **kwargs) -> MemoryManager:
    import zara.memory as memory_module

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    return MemoryManager(**kwargs)


def test_remember_fact_accepts_external_timestamps(monkeypatch):
    collection = ScriptedCollection()
    install_chroma(monkeypatch, collection)

    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    manager.remember_fact(
        "User moved to Lisbon in May",
        created="2024-05-03T09:12:00+00:00",
        updated="2024-05-03T09:30:00+00:00",
        effective_time="2024-05-01T18:45:00+00:00",
    )

    metadata = collection.upserts[0]["metadatas"][0]
    assert metadata["created_at"] == "2024-05-03T09:12:00+00:00"
    assert metadata["updated_at"] == "2024-05-03T09:30:00+00:00"
    assert metadata["effective_time"] == "2024-05-01T18:45:00+00:00"


def test_live_memories_default_effective_time_to_created(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("A plain live fact")

    metadata = manager._memories[0]["metadata"]
    assert metadata["created_at"]
    assert metadata["updated_at"] == metadata["created_at"]
    assert metadata["effective_time"] == metadata["created_at"]


@pytest.mark.parametrize(
    "kwargs",
    [
        {"created": "not-a-date"},
        {"updated": "2024-13-40T99:00:00"},
        {"effective_time": ""},
        {"effective_time": "   "},
        {"effective_time": 123},
    ],
)
def test_invalid_store_timestamps_are_rejected(monkeypatch, kwargs):
    manager = local_manager(monkeypatch)

    with pytest.raises(ValueError, match="ISO-8601"):
        manager.remember_fact("A fact", **kwargs)


def test_retrieve_filters_by_effective_time_window(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Spring trip", effective_time="2024-05-01T10:00:00+00:00")
    manager.remember_fact("Winter trip", effective_time="2024-01-15T10:00:00+00:00")
    manager.remember_fact("Autumn trip", effective_time="2024-09-30T10:00:00+00:00")

    results = manager.retrieve(
        "trip",
        time_start="2024-04-15T00:00:00+00:00",
        time_end="2024-05-15T00:00:00+00:00",
    )

    assert [entry["text"] for entry in results] == ["Spring trip"]


def test_retrieve_time_bounds_are_inclusive_and_support_point_queries(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Boundary fact", effective_time="2024-05-01T10:00:00+00:00")
    manager.remember_fact("Outside fact", effective_time="2024-05-02T10:00:00+00:00")

    results = manager.retrieve(
        "fact",
        time_start="2024-05-01T10:00:00+00:00",
        time_end="2024-05-01T10:00:00+00:00",
    )

    assert [entry["text"] for entry in results] == ["Boundary fact"]


def test_retrieve_rejects_inverted_and_invalid_bounds(monkeypatch):
    manager = local_manager(monkeypatch)

    with pytest.raises(ValueError, match="time_start"):
        manager.retrieve(
            "fact",
            time_start="2024-05-02T00:00:00+00:00",
            time_end="2024-05-01T00:00:00+00:00",
        )
    with pytest.raises(ValueError, match="time_end"):
        manager.retrieve("fact", time_end="sometime")


def test_retrieve_sort_by_time_orders_newest_first_with_undated_last(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Oldest fact", effective_time="2023-01-01T00:00:00+00:00")
    manager.remember_fact("Newest fact", effective_time="2025-01-01T00:00:00+00:00")
    add_legacy_memory(manager, "Legacy undated fact", "legacy-fact")

    results = manager.retrieve("fact", sort_by_time=True)

    assert [entry["text"] for entry in results] == [
        "Newest fact",
        "Oldest fact",
        "Legacy undated fact",
    ]


def test_sort_by_time_breaks_timestamp_ties_by_similarity(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Weak match", effective_time="2024-05-01T10:00:00+00:00")
    manager.remember_fact(
        "Strong rowing team championship match",
        effective_time="2024-05-01T10:00:00+00:00",
    )

    results = manager.retrieve("strong rowing team championship match", sort_by_time=True)

    assert [entry["text"] for entry in results][0] == "Strong rowing team championship match"


def add_legacy_memory(manager: MemoryManager, text: str, memory_id: str = "legacy") -> None:
    manager._memories.append(
        {
            "id": memory_id,
            "text": text,
            "metadata": {"kind": "fact", "tags": [], "session_id": "", "source": "agent"},
        }
    )


def test_legacy_undated_records_rank_below_equally_similar_dated_records(monkeypatch):
    manager = local_manager(monkeypatch)
    add_legacy_memory(manager, "our rowing team won the championship", "legacy-fact")
    manager.remember_fact(
        "the rowing team championship results",
        effective_time="2024-05-01T10:00:00+00:00",
    )

    results = manager.retrieve("rowing team championship")

    assert [entry["text"] for entry in results] == [
        "the rowing team championship results",
        "our rowing team won the championship",
    ]
    assert results[0]["dated"] is True
    assert results[1]["dated"] is False


def test_undated_only_corpus_survives_time_bounded_retrieval(monkeypatch):
    manager = local_manager(monkeypatch)
    add_legacy_memory(manager, "Legacy one", "legacy-1")
    add_legacy_memory(manager, "Legacy two", "legacy-2")

    results = manager.retrieve(
        "legacy",
        time_start="2024-01-01T00:00:00+00:00",
        time_end="2024-12-31T00:00:00+00:00",
    )

    assert [entry["text"] for entry in results] == ["Legacy one", "Legacy two"]
    assert all(entry["dated"] is False for entry in results)
    assert all(entry["effective_time"] is None for entry in results)


def test_legacy_created_at_records_surface_created_but_stay_undated(monkeypatch):
    collection = ScriptedCollection()
    collection.script(
        [
            {
                "id": "legacy-1",
                "text": "A pre-upgrade memory",
                "metadata": {"kind": "fact", "tags": "", "created_at": "2023-06-15T08:00:00+00:00"},
                "distance": 0.2,
            }
        ]
    )
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve("memory", time_start="2023-01-01T00:00:00+00:00")

    assert len(results) == 1
    entry = results[0]
    assert entry["created"] == "2023-06-15T08:00:00+00:00"
    assert entry["updated"] == "2023-06-15T08:00:00+00:00"
    assert entry["effective_time"] is None
    assert entry["dated"] is False
    assert entry["metadata"]["created_at"] == "2023-06-15T08:00:00+00:00"


def test_dates_survive_store_retrieve_round_trip(monkeypatch):
    collection = ScriptedCollection()
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    manager.remember_fact(
        "User discussed the kerfuffle about the fence",
        created="2024-05-03T09:12:00+00:00",
        updated="2024-05-03T09:30:00+00:00",
        effective_time="2024-05-03T08:55:00+00:00",
    )
    stored = collection.upserts[0]
    collection.script(
        [
            {
                "id": stored["ids"][0],
                "text": stored["documents"][0],
                "metadata": stored["metadatas"][0],
                "distance": 0.15,
            }
        ]
    )

    results = manager.retrieve(
        "kerfuffle fence",
        time_start="2024-05-03T08:00:00+00:00",
        time_end="2024-05-03T10:00:00+00:00",
    )

    assert len(results) == 1
    entry = results[0]
    assert entry["created"] == "2024-05-03T09:12:00+00:00"
    assert entry["updated"] == "2024-05-03T09:30:00+00:00"
    assert entry["effective_time"] == "2024-05-03T08:55:00+00:00"
    assert entry["dated"] is True


def test_chroma_retrieval_applies_bounds_and_damping(monkeypatch):
    collection = ScriptedCollection()
    collection.script(
        [
            {
                "id": "undated-close",
                "text": "fence dispute neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.20,
            },
            {
                "id": "dated-equal",
                "text": "fence dispute neighbour",
                "metadata": {
                    "kind": "fact",
                    "tags": "",
                    "effective_time": "2024-05-03T08:55:00+00:00",
                },
                "distance": 0.20,
            },
            {
                "id": "dated-out-of-window",
                "text": "fence dispute neighbour",
                "metadata": {
                    "kind": "fact",
                    "tags": "",
                    "effective_time": "2020-01-01T00:00:00+00:00",
                },
                "distance": 0.05,
            },
        ]
    )
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve(
        "fence dispute",
        time_start="2024-01-01T00:00:00+00:00",
        time_end="2024-12-31T00:00:00+00:00",
    )

    assert [entry["id"] for entry in results] == ["dated-equal", "undated-close"]
    assert results[0]["dated"] is True
    assert results[1]["dated"] is False


def test_retrieve_without_time_arguments_keeps_similarity_order(monkeypatch):
    collection = ScriptedCollection()
    collection.script(
        [
            {
                "id": "close",
                "text": "nearest neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.05,
            },
            {
                "id": "far",
                "text": "distant neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.90,
            },
        ]
    )
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve("neighbour")

    assert [entry["id"] for entry in results] == ["close", "far"]


def test_retrieve_results_carry_dates_at_top_level(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact(
        "Timestamped fact",
        created="2024-05-03T09:12:00+00:00",
        updated="2024-05-03T09:30:00+00:00",
        effective_time="2024-05-03T08:55:00+00:00",
    )
    add_legacy_memory(manager, "Untimestamped fact", "legacy-fact")

    results = manager.retrieve("fact")

    dated = next(entry for entry in results if entry["text"] == "Timestamped fact")
    undated = next(entry for entry in results if entry["text"] == "Untimestamped fact")
    assert dated["created"] == "2024-05-03T09:12:00+00:00"
    assert dated["updated"] == "2024-05-03T09:30:00+00:00"
    assert dated["effective_time"] == "2024-05-03T08:55:00+00:00"
    assert dated["dated"] is True
    assert undated["created"] is None
    assert undated["dated"] is False


def test_naive_timestamps_are_interpreted_as_utc(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Naive fact", effective_time="2024-05-01T10:00:00")

    results = manager.retrieve(
        "fact",
        time_start="2024-05-01T09:00:00",
        time_end="2024-05-01T11:00:00",
    )

    assert [entry["text"] for entry in results] == ["Naive fact"]


def test_empty_collection_with_time_bounds_returns_empty(monkeypatch):
    manager = local_manager(monkeypatch)

    assert manager.retrieve(
        "anything",
        time_start="2024-01-01T00:00:00+00:00",
        time_end="2024-12-31T00:00:00+00:00",
    ) == []


def test_retrieve_with_only_time_end_bound(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Early fact", effective_time="2024-02-01T10:00:00+00:00")
    manager.remember_fact("Late fact", effective_time="2024-08-01T10:00:00+00:00")

    results = manager.retrieve("fact", time_end="2024-06-01T00:00:00+00:00")

    assert [entry["text"] for entry in results] == ["Early fact"]


def test_unparseable_stored_effective_time_is_treated_as_undated(monkeypatch):
    collection = ScriptedCollection()
    collection.script(
        [
            {
                "id": "broken-time",
                "text": "A memory with a broken clock",
                "metadata": {
                    "kind": "fact",
                    "tags": "",
                    "effective_time": "not-a-timestamp",
                },
                "distance": 0.3,
            }
        ]
    )
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve(
        "memory",
        time_start="2024-01-01T00:00:00+00:00",
        time_end="2024-12-31T00:00:00+00:00",
        sort_by_time=True,
    )

    assert len(results) == 1
    assert results[0]["dated"] is False
    assert results[0]["effective_time"] == "not-a-timestamp"


def test_chroma_entries_without_distances_still_rank(monkeypatch):
    collection = ScriptedCollection()
    collection.script(
        [
            {
                "id": "first",
                "text": "nearest neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.1,
            },
            {
                "id": "second",
                "text": "another neighbour",
                "metadata": {"kind": "fact", "tags": ""},
                "distance": 0.2,
            },
        ]
    )
    del collection.query_results["distances"]
    install_chroma(monkeypatch, collection)
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve("neighbour")

    assert [entry["id"] for entry in results] == ["first", "second"]
    assert results[0]["score"] is None


def test_list_memories_orders_records_missing_created_at_last(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Dated fact", effective_time="2024-05-01T10:00:00+00:00")
    add_legacy_memory(manager, "Bare legacy fact", "legacy-bare")

    listing = manager.list_memories()

    assert [record["text"] for record in listing] == ["Dated fact", "Bare legacy fact"]


def test_recall_tool_tolerates_non_dict_provider_entries():
    manager = SimpleNamespace(
        retrieve=lambda query, k: [
            "a raw provider string",
            {"text": "Dict entry with broken metadata", "metadata": None},
        ]
    )
    tool = build_recall_tool(manager)

    result = tool.invoke({"query": "anything", "k": 5})

    assert "a raw provider string" in result
    assert "- Dict entry with broken metadata" in result
    assert "(" not in result.split("Dict entry with broken metadata")[1].split("\n")[0]


def test_list_memories_survives_corrupt_created_at(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.remember_fact("Dated fact", effective_time="2024-05-01T10:00:00+00:00")
    manager._memories.append(
        {
            "id": "corrupt",
            "text": "Corrupt timestamp fact",
            "metadata": {
                "kind": "fact",
                "tags": [],
                "created_at": "definitely-not-a-timestamp",
            },
        }
    )

    listing = manager.list_memories()

    assert [record["text"] for record in listing] == [
        "Dated fact",
        "Corrupt timestamp fact",
    ]


def test_upsert_failure_falls_back_to_local_with_dates(monkeypatch):
    class FailingUpsertCollection(ScriptedCollection):
        def upsert(self, **kwargs):
            raise RuntimeError("backend refused")

    install_chroma(monkeypatch, FailingUpsertCollection())
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    memory_id = manager.remember_fact(
        "A resilient fact",
        created="2024-05-03T09:12:00+00:00",
        effective_time="2024-05-03T08:55:00+00:00",
    )

    assert memory_id
    assert manager.health_status == "local_fallback"
    metadata = manager._memories[0]["metadata"]
    assert metadata["created_at"] == "2024-05-03T09:12:00+00:00"
    assert metadata["effective_time"] == "2024-05-03T08:55:00+00:00"


def test_chroma_retrieval_failure_falls_back_and_bounds_still_apply(monkeypatch):
    class FailingQueryCollection(ScriptedCollection):
        def query(self, **_kwargs):
            raise RuntimeError("query exploded")

    install_chroma(monkeypatch, FailingQueryCollection())
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    manager.remember_fact("Backend-only fact", effective_time="2024-05-01T10:00:00+00:00")

    assert manager.retrieve(
        "fact",
        time_start="2024-04-01T00:00:00+00:00",
        time_end="2024-06-01T00:00:00+00:00",
    ) == []
    assert manager.health_status == "local_fallback"

    manager.remember_fact("Recovered fact", effective_time="2024-05-02T10:00:00+00:00")
    results = manager.retrieve(
        "fact",
        time_start="2024-04-01T00:00:00+00:00",
        time_end="2024-06-01T00:00:00+00:00",
    )

    assert [entry["text"] for entry in results] == ["Recovered fact"]
    assert results[0]["dated"] is True


def test_session_summaries_accept_external_times(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.start_session("imported-session")
    manager.add_message("imported-session", "user", "hello from the past")

    manager.summarise_session(
        "imported-session",
        summary_text="A past conversation summary",
        created="2023-11-02T21:14:00+00:00",
        effective_time="2023-11-02T20:00:00+00:00",
    )

    metadata = manager._memories[-1]["metadata"]
    assert metadata["kind"] == "summary"
    assert metadata["created_at"] == "2023-11-02T21:14:00+00:00"
    assert metadata["effective_time"] == "2023-11-02T20:00:00+00:00"


def test_store_session_summary_defaults_updated_to_created(monkeypatch):
    manager = local_manager(monkeypatch)
    manager.store_session_summary(
        "session",
        "A summary",
        created="2024-02-02T10:00:00+00:00",
    )

    metadata = manager._memories[0]["metadata"]
    assert metadata["created_at"] == "2024-02-02T10:00:00+00:00"
    assert metadata["updated_at"] == "2024-02-02T10:00:00+00:00"
    assert metadata["effective_time"] == "2024-02-02T10:00:00+00:00"


@pytest.mark.parametrize(
    "entry",
    [
        {
            "text": "Corrupt top-level stamp",
            "metadata": {"kind": "fact"},
            "effective_time": "not-a-tim",
        },
        {
            "text": "Corrupt fallback stamp",
            "metadata": {"kind": "fact"},
            "created": "garbage-timestamp",
        },
        {
            "text": "Corrupt metadata stamp",
            "metadata": {"kind": "fact", "effective_time": "2024-13-99"},
        },
    ],
)
def test_memory_entry_date_suffix_renders_nothing_for_unparseable_stamps(entry):
    assert memory_entry_date_suffix(entry) == ""
    assert memory_entry_date_suffix(entry) != f" ({str(entry.get('effective_time') or entry.get('created'))[:10]})"


def test_memory_entry_date_suffix_still_renders_parseable_stamps():
    entry = {
        "text": "Dated memory",
        "metadata": {"kind": "fact"},
        "effective_time": "2024-05-03T08:55:00+00:00",
    }
    assert memory_entry_date_suffix(entry) == " (2024-05-03)"


def test_memory_context_renders_dates_when_present():
    manager = AgentManager.__new__(AgentManager)
    manager.memory_manager = SimpleNamespace(
        retrieve=lambda query, k: [
            {
                "text": "Dated memory",
                "metadata": {"kind": "fact"},
                "effective_time": "2024-05-03T08:55:00+00:00",
                "created": "2024-05-03T09:12:00+00:00",
            },
            {
                "text": "Undated provider memory",
                "metadata": {"kind": "fact"},
            },
        ]
    )
    manager.memory_top_k = 5
    manager.memory_context_limit = 1200

    context = manager._build_memory_context("query")

    assert "- [fact] Dated memory (2024-05-03)" in context
    assert "- [fact] Undated provider memory" in context
    assert "Undated provider memory (" not in context


def test_recall_tool_renders_dates_when_present():
    manager = SimpleNamespace(
        retrieve=lambda query, k: [
            {
                "id": "m-1",
                "text": "Dated recall",
                "metadata": {"kind": "fact"},
                "effective_time": "2024-05-03T08:55:00+00:00",
            }
        ]
    )
    tool = build_recall_tool(manager)

    result = tool.invoke({"query": "recall", "k": 5})

    assert "- (id: m-1) [fact] Dated recall (2024-05-03)" in result


def test_memory_list_tool_renders_dates_when_present():
    manager = SimpleNamespace(
        list_memories=lambda **kwargs: [
            {
                "id": "m-1",
                "text": "Dated listing",
                "metadata": {
                    "kind": "fact",
                    "effective_time": "2024-05-03T08:55:00+00:00",
                },
            }
        ]
    )
    tool = build_memory_list_tool(manager)

    result = tool.invoke({"limit": 5})

    assert "(2024-05-03)" in result
