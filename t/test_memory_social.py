"""Social corpus memory: per-principal social collection, consent, extra-context retrieval."""

import hashlib
import json
from datetime import datetime, timezone
from types import SimpleNamespace

import pytest

from zara.agent import AgentManager
from zara.chat_import.record import ChatRecord
from zara.memory import (
    DEFAULT_IMPORTED_RANK_WEIGHT,
    DEFAULT_LIVE_RANK_WEIGHT,
    DEFAULT_SOCIAL_RANK_WEIGHT,
    MemoryManager,
    MemoryOperationError,
    SOCIAL_GIST_KIND,
    SourcePurgeResult,
    build_memory_manager,
    social_entry_attribution,
)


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
    return MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts], **kwargs
    )


def consent_config() -> dict:
    return {
        "social_own_author_ids": {"111"},
        "social_allowed_author_ids": {"222"},
        "social_allowed_author_ids_by_channel": {"chan-9": {"333"}},
    }


def principal(name: str):
    from zara.server import PrincipalContext

    return PrincipalContext(f"user:{name}", "authenticated")


def social_gist(text, memory_id, distance=0.1, source="discord", metadata=None):
    base = {"kind": SOCIAL_GIST_KIND, "tags": "", "source": source}
    base.update(metadata or {})
    return {"id": memory_id, "text": text, "metadata": base, "distance": distance}


def make_record(conversation_id=None, **overrides):
    defaults = dict(
        conversation_id=conversation_id or "chan-1",
        source="discord",
        title="Guild — #chan-1",
        created=datetime(2024, 11, 15, 10, 0, tzinfo=timezone.utc),
        updated=datetime(2024, 11, 15, 10, 5, tzinfo=timezone.utc),
        effective_time=datetime(2024, 11, 15, 10, 0, tzinfo=timezone.utc),
        gist="Guild — #chan-1\nYou: hello\nalice: hi",
        model_era=None,
        msg_counts={"You": 2, "alice": 1},
        memory_scope="social",
        confidence=1.0,
        provenance={
            "export_sha": "sha-1",
            "channel_id": "chan-1",
            "guild_id": "guild-7",
        },
    )
    defaults.update(overrides)
    return ChatRecord(**defaults)


def duck_record(**overrides):
    base = dict(
        conversation_id="chan-1",
        source="discord",
        title="Guild — #chan-1",
        created=None,
        updated=None,
        effective_time=None,
        gist="You: hello",
        msg_counts={"You": 1},
        memory_scope="social",
        is_do_not_remember=False,
        confidence=1.0,
        provenance={"export_sha": "sha-1"},
    )
    base.update(overrides)
    return SimpleNamespace(**base)


def social_batch_manager(monkeypatch, social=None) -> MemoryManager:
    return scripted_manager(
        monkeypatch,
        ScriptedCollection(),
        None,
        social if social is not None else RecordingCollection(),
        **consent_config(),
    )


def store_social(manager, text="You: hello\nalice: hi", **overrides):
    kwargs = {
        "source": "discord",
        "author_id": "111",
        "channel_id": "chan-1",
    }
    kwargs.update(overrides)
    return manager.store_social_memory(text, **kwargs)


def test_social_records_land_in_a_dedicated_collection_separate_from_live_and_history(monkeypatch):
    live = RecordingCollection()
    history = RecordingCollection()
    social = RecordingCollection()
    manager = scripted_manager(monkeypatch, live, history, social, **consent_config())

    store_social(manager)

    assert len(social.upserts) == 1
    assert live.upserts == []
    assert history.upserts == []


def test_social_collection_is_eagerly_attached_at_setup_in_collection_order(monkeypatch):
    client = NamedClient(
        {
            "zara_memory": ScriptedCollection(),
            "zara_ai_history": ScriptedCollection(),
            "zara_social": ScriptedCollection(),
        }
    )
    install_chroma(monkeypatch, client)
    MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    assert client.requested_names == [
        "zara_memory",
        "zara_ai_history",
        "zara_social",
    ]


def test_social_collection_is_per_principal_namespaced_and_owned(monkeypatch):
    digest = hashlib.blake2s(b"user:alice", digest_size=10).hexdigest()
    client = PersistentNamedClient()
    install_chroma(monkeypatch, client)
    manager = MemoryManager(
        principal=principal("alice"),
        embedding_function=lambda texts: [[1.0] for _ in texts],
        **consent_config(),
    )

    store_social(manager)
    manager.retrieve_social("hello")

    social = client.collections[f"zara_social_{digest}"]
    assert social.upserts[0]["metadatas"][0]["principal_id"] == "user:alice"
    assert social.queries[0]["where"] == {"principal_id": "user:alice"}


def test_persisted_social_corpus_survives_restart_for_retrieval_and_purge(monkeypatch):
    client = PersistentNamedClient()
    install_chroma(monkeypatch, client)
    first = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts], **consent_config()
    )
    store_social(first, "You: hello", channel_id="chan-1")
    store_social(first, "You: again", channel_id="chan-2")

    second = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts], **consent_config()
    )
    entries = second.retrieve_social("hello")
    assert {entry["text"] for entry in entries} == {"You: hello", "You: again"}

    purge = second.delete_by_source("discord", conversation_id="chan-1")
    assert purge.deleted == 1
    assert purge.by_collection == {"zara_social": 1}
    remaining = second.retrieve_social("hello")
    assert [entry["conversation_id"] for entry in remaining] == ["chan-2"]
    assert client.collections["zara_memory"].deleted_ids == []


def test_clear_principal_state_destroys_social_records(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    memory_id = store_social(manager)

    manager.clear_principal_state()

    assert social.deleted_ids == [memory_id]
    assert manager.retrieve_social("hello") == []


def test_social_record_carries_speaker_channel_and_time_metadata(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(
        manager,
        "Guild — #chan-1\nYou: hello\nalice: hi",
        author_handle="me",
        guild_id="guild-7",
        conversation_id="chan-1",
        export_sha="sha-1",
        title="Guild — #chan-1",
        msg_counts={"You": 1, "alice": 1},
        confidence=1.0,
        created="2024-11-15T10:00:00+00:00",
        updated="2024-11-15T10:05:00+00:00",
        effective_time="2024-11-15T10:00:00+00:00",
    )

    metadata = social.upserts[0]["metadatas"][0]
    assert metadata["kind"] == SOCIAL_GIST_KIND
    assert metadata["source"] == "discord"
    assert metadata["author_id"] == "111"
    assert metadata["author_ids"] == "111"
    assert metadata["author_handle"] == "me"
    assert metadata["own"] is True
    assert metadata["channel_id"] == "chan-1"
    assert metadata["guild_id"] == "guild-7"
    assert metadata["conversation_id"] == "chan-1"
    assert metadata["title"] == "Guild — #chan-1"
    assert metadata["export_sha"] == "sha-1"
    assert json.loads(metadata["msg_counts"]) == {"You": 1, "alice": 1}
    assert metadata["created_at"] == "2024-11-15T10:00:00+00:00"
    assert metadata["updated_at"] == "2024-11-15T10:05:00+00:00"
    assert metadata["effective_time"] == "2024-11-15T10:00:00+00:00"
    assert metadata["session_id"] == ""


def test_social_record_without_conversation_time_stays_undated(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager)

    metadata = social.upserts[0]["metadatas"][0]
    assert "effective_time" not in metadata
    assert metadata["created_at"]
    entry = manager.retrieve_social("hello")[0]
    assert entry["dated"] is False
    assert entry["effective_time"] is None


def test_social_own_flag_is_derived_from_the_own_author_set(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager, channel_id="chan-1")
    store_social(manager, author_id="222", channel_id="chan-2")
    store_social(manager, author_id="333", channel_id="chan-9")

    own_flags = [
        (item["metadatas"][0]["author_id"], item["metadatas"][0]["own"])
        for item in social.upserts
    ]
    assert own_flags == [("111", True), ("222", False), ("333", False)]


def test_social_store_refuses_unconsented_third_party_authors(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    with pytest.raises(ValueError, match="without opt-in"):
        store_social(manager, author_id="444")
    with pytest.raises(ValueError, match="without opt-in"):
        store_social(manager, author_id="333", channel_id="chan-other")
    with pytest.raises(ValueError):
        store_social(manager, author_id="  ")
    assert social.upserts == []


def test_social_store_requires_consent_configuration(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(monkeypatch, ScriptedCollection(), None, social)
    with pytest.raises(ValueError, match="without opt-in"):
        store_social(manager)
    with pytest.raises(ValueError, match="without opt-in"):
        store_social(manager, author_id="444", channel_id="chan-other")
    assert social.upserts == []
    assert manager._social_memories == []


def test_social_store_returns_none_for_blank_text(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    assert store_social(manager, "   ") is None
    assert store_social(manager, "") is None
    assert store_social(manager, None) is None
    assert social.upserts == []
    assert manager._social_memories == []


@pytest.mark.parametrize(
    "settings",
    [
        {"social_own_author_ids": "111"},
        {"social_own_author_ids": [""]},
        {"social_own_author_ids": [" 111"]},
        {"social_own_author_ids": [111]},
        {"social_allowed_author_ids": "222"},
        {"social_allowed_author_ids_by_channel": "chan-1"},
        {"social_allowed_author_ids_by_channel": {"chan-1": "222"}},
        {"social_allowed_author_ids_by_channel": {"": ["222"]}},
        {"social_rank_weight": 0},
        {"social_rank_weight": -1.5},
    ],
)
def test_invalid_social_config_is_rejected(monkeypatch, settings):
    with pytest.raises(ValueError):
        local_manager(monkeypatch, settings=settings)


def test_social_consent_config_resolves_from_settings_before_enabled_check():
    manager = MemoryManager(enabled=False, settings={"social_own_author_ids": ["111"]})
    assert manager._social_own_author_ids == frozenset({"111"})


def test_apply_social_records_stores_real_discord_records_with_consent(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)

    result = manager.apply_social_records(
        [make_record()],
        source="discord",
        author_ids_by_conversation={"chan-1": ["111", "222"]},
    )

    assert result.source == "discord"
    assert result.stored == 1
    assert len(result.record_ids) == 1
    assert result.skipped_excluded == ()
    assert result.skipped_do_not_remember == ()
    metadata = social.upserts[0]["metadatas"][0]
    assert metadata["kind"] == SOCIAL_GIST_KIND
    assert metadata["source"] == "discord"
    assert metadata["author_id"] == "111"
    assert metadata["author_ids"] == "111,222"
    assert metadata["own"] is True
    assert metadata["channel_id"] == "chan-1"
    assert metadata["guild_id"] == "guild-7"
    assert metadata["conversation_id"] == "chan-1"
    assert metadata["title"] == "Guild — #chan-1"
    assert metadata["export_sha"] == "sha-1"
    assert json.loads(metadata["msg_counts"]) == {"You": 2, "alice": 1}
    assert metadata["created_at"] == "2024-11-15T10:00:00+00:00"
    assert metadata["updated_at"] == "2024-11-15T10:05:00+00:00"
    assert metadata["effective_time"] == "2024-11-15T10:00:00+00:00"
    assert metadata["confidence"] == 1.0


def test_apply_social_records_refuses_personal_scope_records(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    with pytest.raises(ValueError, match="social corpus"):
        manager.apply_social_records(
            [make_record(memory_scope="personal")],
            source="discord",
            author_ids_by_conversation={"chan-1": ["111"]},
        )
    assert social.upserts == []


def test_apply_social_records_exclusions_and_flags_never_reach_the_store(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    records = [
        make_record("chan-1"),
        make_record("chan-2"),
        make_record("chan-3", is_do_not_remember=True),
    ]

    result = manager.apply_social_records(
        records,
        source="discord",
        author_ids_by_conversation={
            "chan-1": ["111"],
            "chan-2": ["222"],
            "chan-3": ["111"],
        },
        exclude_conversation_ids=["chan-2"],
    )

    assert result.stored == 1
    assert result.skipped_excluded == ("chan-2",)
    assert result.skipped_do_not_remember == ("chan-3",)
    assert len(social.upserts) == 1


def test_apply_social_records_exclusion_precedes_validation(monkeypatch):
    manager = social_batch_manager(monkeypatch)
    result = manager.apply_social_records(
        [make_record(memory_scope="personal")],
        source="discord",
        author_ids_by_conversation={},
        exclude_conversation_ids=["chan-1"],
    )
    assert result.skipped_excluded == ("chan-1",)
    assert result.stored == 0


def test_apply_social_records_fails_closed_without_author_identity(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    with pytest.raises(ValueError, match="author identity"):
        manager.apply_social_records([make_record()], source="discord")
    assert social.upserts == []


def test_apply_social_records_refuses_unconsented_author_ids(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    with pytest.raises(ValueError, match="not opted in"):
        manager.apply_social_records(
            [make_record()],
            source="discord",
            author_ids_by_conversation={"chan-1": ["999"]},
        )
    assert social.upserts == []


def test_apply_social_records_is_all_or_nothing(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    records = [make_record("chan-1"), make_record("chan-2", source="chatgpt")]
    with pytest.raises(ValueError):
        manager.apply_social_records(
            records,
            source="discord",
            author_ids_by_conversation={"chan-1": ["111"], "chan-2": ["111"]},
        )
    assert social.upserts == []


@pytest.mark.parametrize(
    "overrides",
    [
        {"source": "chatgpt"},
        {"gist": "   "},
        {"title": 5},
        {"provenance": "nope"},
        {"provenance": {"export_sha": 5}},
        {"created": "2024-11-15"},
        {"msg_counts": {"You": -1}},
        {"msg_counts": "nope"},
        {"msg_counts": {"": 1}},
        {"conversation_id": "   "},
    ],
)
def test_apply_social_records_rejects_invalid_records_without_storing(monkeypatch, overrides):
    manager = social_batch_manager(monkeypatch)
    with pytest.raises(ValueError):
        manager.apply_social_records(
            [duck_record(**overrides)],
            source="discord",
            author_ids_by_conversation={"chan-1": ["111"]},
        )


def test_apply_social_records_validates_the_identity_mapping_itself(monkeypatch):
    manager = social_batch_manager(monkeypatch)
    with pytest.raises(ValueError, match="mapping"):
        manager.apply_social_records([], source="discord", author_ids_by_conversation="chan-1")
    with pytest.raises(ValueError, match="single string"):
        manager.apply_social_records(
            [], source="discord", author_ids_by_conversation={"chan-1": "111"}
        )
    with pytest.raises(ValueError):
        manager.apply_social_records(
            [], source="discord", author_ids_by_conversation={"": ["111"]}
        )
    with pytest.raises(ValueError):
        manager.apply_social_records(
            [], source="discord", author_ids_by_conversation={"chan-1": [" 111"]}
        )
    with pytest.raises(ValueError):
        manager.apply_social_records(
            [], source="discord", author_ids_by_conversation={"chan-1": []}
        )


def test_apply_social_records_empty_batch_and_disabled_manager(monkeypatch):
    manager = social_batch_manager(monkeypatch)
    result = manager.apply_social_records([], source="discord")
    assert result.stored == 0
    assert result.record_ids == ()
    disabled = MemoryManager(enabled=False, **consent_config())
    result = disabled.apply_social_records(
        [make_record()],
        source="discord",
        author_ids_by_conversation={"chan-1": ["111"]},
    )
    assert result.stored == 0


def test_retrieve_social_returns_attributed_entries(monkeypatch):
    social = ScriptedCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    social.script(
        [
            social_gist(
                "Guild — #chan-1\nYou: hello\nalice: hi",
                "m-1",
                metadata={
                    "source": "discord",
                    "author_id": "111",
                    "author_ids": "111,222",
                    "author_handle": "",
                    "own": True,
                    "channel_id": "chan-1",
                    "guild_id": "guild-7",
                    "conversation_id": "chan-1",
                    "title": "Guild — #chan-1",
                    "export_sha": "sha-1",
                    "msg_counts": json.dumps({"You": 1, "alice": 1}),
                    "created_at": "2024-11-15T10:00:00+00:00",
                    "effective_time": "2024-11-15T10:00:00+00:00",
                },
            )
        ]
    )

    entries = manager.retrieve_social("hello", k=3)
    entry = entries[0]
    assert entry["id"] == "m-1"
    assert entry["origin"] == "social"
    assert entry["author_id"] == "111"
    assert entry["author_ids"] == ("111", "222")
    assert entry["own"] is True
    assert entry["channel_id"] == "chan-1"
    assert entry["guild_id"] == "guild-7"
    assert entry["msg_counts"] == {"You": 1, "alice": 1}
    assert entry["title"] == "Guild — #chan-1"
    assert entry["conversation_id"] == "chan-1"
    assert entry["export_sha"] == "sha-1"
    assert entry["dated"] is True
    assert "rank_weight" not in entry


def test_default_social_rank_weight_is_below_imported_and_live():
    assert DEFAULT_SOCIAL_RANK_WEIGHT < DEFAULT_IMPORTED_RANK_WEIGHT
    assert DEFAULT_IMPORTED_RANK_WEIGHT < DEFAULT_LIVE_RANK_WEIGHT


def test_social_rank_weight_is_applied_per_score_path(monkeypatch):
    social = ScriptedCollection()
    manager = scripted_manager(
        monkeypatch,
        ScriptedCollection(),
        None,
        social,
        source_rank_weights={"discord": 1.0},
    )
    social.script(
        [
            social_gist("discord talk", "m-default", distance=0.3, source="othersource"),
            social_gist("discord talk", "m-low", distance=0.4, source="discord"),
        ]
    )

    entries = manager.retrieve_social("talk")
    assert [entry["id"] for entry in entries] == ["m-low", "m-default"]


def test_retrieve_never_leaks_social_records_into_personal_retrieval(monkeypatch):
    live = ScriptedCollection()
    history = ScriptedCollection()
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, live, history, social, **consent_config()
    )
    store_social(manager, "You: secret social talk")
    live.script(
        [
            {
                "id": "l-1",
                "text": "live fact",
                "metadata": {"kind": "fact", "tags": "", "source": "agent"},
                "distance": 0.2,
            }
        ]
    )

    entries = manager.retrieve("secret social talk")

    assert [entry["text"] for entry in entries] == ["live fact"]
    assert social.queries == []


def test_retrieve_local_fallback_never_scans_the_social_mirror(monkeypatch):
    manager = local_manager(monkeypatch, **consent_config())
    store_social(manager, "You: secret")
    manager.remember_fact("secret plans")

    entries = manager.retrieve("secret")

    assert [entry["text"] for entry in entries] == ["secret plans"]
    assert manager.retrieve_social("secret")[0]["text"] == "You: secret"


def test_undated_social_records_are_damped_never_dated(monkeypatch):
    social = ScriptedCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    social.script(
        [
            social_gist(
                "undated talk",
                "m-undated",
                distance=0.2,
                metadata={"source": "discord", "created_at": "2024-11-15T10:00:00+00:00"},
            ),
            social_gist(
                "dated talk",
                "m-dated",
                distance=0.2,
                metadata={
                    "source": "discord",
                    "created_at": "2024-11-15T10:00:00+00:00",
                    "effective_time": "2024-11-15T10:00:00+00:00",
                },
            ),
        ]
    )

    entries = manager.retrieve_social("talk")
    assert [entry["id"] for entry in entries] == ["m-dated", "m-undated"]
    assert entries[0]["dated"] is True
    assert entries[1]["dated"] is False
    assert entries[1]["effective_time"] is None


def test_retrieve_social_empty_query_and_disabled_manager(monkeypatch):
    manager = local_manager(monkeypatch, **consent_config())
    assert manager.retrieve_social("   ") == []
    disabled = MemoryManager(enabled=False, **consent_config())
    assert disabled.retrieve_social("hello") == []


def test_delete_by_source_purges_the_social_source(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    first = store_social(manager, channel_id="chan-1")
    second = store_social(manager, channel_id="chan-2")

    result = manager.delete_by_source("discord")

    assert isinstance(result, SourcePurgeResult)
    assert result.source == "discord"
    assert result.deleted == 2
    assert result.by_kind == {SOCIAL_GIST_KIND: 2}
    assert result.by_collection == {"zara_social": 2}
    assert set(social.deleted_ids) == {first, second}
    assert manager.retrieve_social("hello") == []


def test_delete_by_source_purges_a_single_channel_within_a_source(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager, channel_id="chan-1")
    store_social(manager, "You: again", channel_id="chan-2")

    result = manager.delete_by_source("discord", conversation_id="chan-1")

    assert result.deleted == 1
    assert result.by_collection == {"zara_social": 1}
    remaining = manager.retrieve_social("hello")
    assert [entry["conversation_id"] for entry in remaining] == ["chan-2"]


def test_delete_by_source_purges_across_history_and_social_collections(monkeypatch):
    history = RecordingCollection()
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), history, social, **consent_config()
    )
    social_id = store_social(manager)
    history.upsert(
        ids=["h-1"],
        documents=["stray"],
        metadatas=[
            {
                "kind": "imported-chat-gist",
                "source": "discord",
                "principal_id": manager.principal_id,
            }
        ],
    )

    result = manager.delete_by_source("discord")

    assert result.deleted == 2
    assert result.by_kind == {SOCIAL_GIST_KIND: 1, "imported-chat-gist": 1}
    assert result.by_collection == {"zara_ai_history": 1, "zara_social": 1}
    assert social.deleted_ids == [social_id]
    assert history.deleted_ids == ["h-1"]


def test_delete_by_source_social_read_failure_is_all_or_nothing(monkeypatch):
    class ExplodingGet(ScriptedCollection):
        def get(self, **_kwargs):
            raise RuntimeError("boom")

    history = RecordingCollection()
    social = ExplodingGet()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), history, social, **consent_config()
    )

    with pytest.raises(MemoryOperationError, match="Social memory could not be read"):
        manager.delete_by_source("discord")
    assert history.deleted_ids == []


def test_delete_by_source_social_delete_failure_keeps_mirrors(monkeypatch):
    class ExplodingDelete(RecordingCollection):
        def delete(self, ids):
            raise RuntimeError("boom")

    social = ExplodingDelete()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager)

    with pytest.raises(MemoryOperationError, match="Imported source purge failed"):
        manager.delete_by_source("discord")
    assert manager._social_memories == []
    assert manager._history_memories == []


def test_cross_collection_purge_completes_on_a_second_run(monkeypatch):
    class OneShotExplodingDelete(RecordingCollection):
        def __init__(self) -> None:
            super().__init__()
            self.exploded = False

        def delete(self, ids):
            if not self.exploded:
                self.exploded = True
                raise RuntimeError("boom")
            super().delete(ids)

    history = RecordingCollection()
    social = OneShotExplodingDelete()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), history, social, **consent_config()
    )
    social_id = store_social(manager)
    history.upsert(
        ids=["h-1"],
        documents=["stray"],
        metadatas=[
            {
                "kind": "imported-chat-gist",
                "source": "discord",
                "principal_id": manager.principal_id,
            }
        ],
    )

    with pytest.raises(MemoryOperationError, match="Imported source purge failed"):
        manager.delete_by_source("discord")
    assert history.deleted_ids == ["h-1"]
    assert manager._social_memories == []
    assert manager._history_memories == []

    result = manager.delete_by_source("discord")

    assert result.deleted == 1
    assert result.by_collection == {"zara_social": 1}
    assert social.deleted_ids == [social_id]
    assert manager.retrieve_social("hello") == []


def test_delete_by_source_validates_the_channel_selector(monkeypatch):
    manager = social_batch_manager(monkeypatch)
    with pytest.raises(ValueError):
        manager.delete_by_source("discord", conversation_id="  ")
    with pytest.raises(ValueError):
        manager.delete_by_source("discord", conversation_id="")


def test_delete_by_source_unknown_social_source_and_disabled_manager(monkeypatch):
    manager = social_batch_manager(monkeypatch)
    result = manager.delete_by_source("nothing")
    assert result == SourcePurgeResult(
        source="nothing", deleted=0, by_kind={}, by_collection={}
    )
    disabled = MemoryManager(enabled=False, **consent_config())
    assert disabled.delete_by_source("discord").deleted == 0


def test_social_purge_in_fallback_mirror_names_the_memory_label(monkeypatch):
    manager = local_manager(monkeypatch, **consent_config())
    store_social(manager)

    result = manager.delete_by_source("discord")

    assert result.by_collection == {"memory": 1}
    assert manager.retrieve_social("hello") == []


def test_rebuild_imported_source_covers_the_social_corpus(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager)

    assert manager.rebuild_imported_source("discord") == 1
    assert manager.retrieve_social("hello") == []


def test_social_store_falls_back_to_mirror_and_retrieves_locally(monkeypatch):
    manager = local_manager(monkeypatch, **consent_config())
    memory_id = store_social(manager, "You: plan the raid")

    assert memory_id
    entries = manager.retrieve_social("raid")
    assert entries[0]["text"] == "You: plan the raid"
    assert entries[0]["own"] is True


def test_social_local_ranking_applies_weight_per_path(monkeypatch):
    manager = local_manager(
        monkeypatch, source_rank_weights={"discord": 1.0}, **consent_config()
    )
    store_social(manager, "raid night plan", author_id="111", channel_id="c2", source="other")
    store_social(
        manager, "raid night plan", author_id="111", channel_id="c1"
    )

    entries = manager.retrieve_social("raid night")
    assert [entry["source"] for entry in entries] == ["discord", "other"]


def test_social_context_block_renders_attribution_and_dates():
    manager = AgentManager.__new__(AgentManager)
    manager.memory_manager = SimpleNamespace(
        retrieve=lambda query, k: [],
        retrieve_social=lambda query, k: [
            {
                "text": "Guild — #chan\nYou: hello\nalice: hi",
                "metadata": {"kind": SOCIAL_GIST_KIND},
                "effective_time": "2024-11-15T10:00:00+00:00",
                "msg_counts": {"You": 1, "alice": 1},
            }
        ],
    )
    manager.memory_top_k = 5
    manager.memory_context_limit = 1200

    context = manager._build_social_context("query")

    assert context.startswith("Social context:\n")
    assert "- Guild — #chan" in context
    assert " (2024-11-15)" in context
    assert "(speakers: You, alice)" in context


def test_context_recall_appends_the_social_block_after_memory():
    manager = AgentManager.__new__(AgentManager)
    manager.memory_manager = SimpleNamespace(
        retrieve=lambda query, k: [{"text": "live fact", "metadata": {"kind": "fact"}}],
        retrieve_social=lambda query, k: [{"text": "You: hello", "metadata": {}}],
    )
    manager.memory_top_k = 5
    manager.memory_context_limit = 1200

    state = {"user_input": "q", "_zara_context_transients": []}
    manager._context_memory_recall(None, None, state)

    kinds = [item.kind for item in state["_zara_context_transients"]]
    assert kinds == ["memory", "social"]
    assert state["_zara_context_transients"][1].text.startswith("Social context:")


def test_manager_without_social_surface_renders_no_social_block():
    manager = AgentManager.__new__(AgentManager)
    manager.memory_manager = SimpleNamespace(retrieve=lambda query, k: [])
    manager.memory_top_k = 5
    manager.memory_context_limit = 1200

    assert manager._build_social_context("q") is None
    state = {"user_input": "q", "_zara_context_transients": []}
    manager._context_memory_recall(None, None, state)
    assert state["_zara_context_transients"] == []


def test_social_entry_attribution_prefers_census_then_ids_then_handle():
    assert social_entry_attribution({"msg_counts": {"You": 1, "alice": 2}}) == (
        " (speakers: You, alice)"
    )
    assert social_entry_attribution({"author_ids": ("111", "222")}) == (
        " (speakers: 111, 222)"
    )
    assert social_entry_attribution({"author_handle": "alice"}) == " (speakers: alice)"
    assert social_entry_attribution({"author_id": "111"}) == " (speakers: 111)"
    assert social_entry_attribution({}) == " (speakers: unknown)"
    assert social_entry_attribution("nope") == ""


def test_build_memory_manager_plumbs_social_config():
    manager = build_memory_manager(
        {
            "enabled": False,
            "social_collection_name": "zara_social_custom",
            "social_own_author_ids": ["111"],
        }
    )
    assert manager.social_collection_name == "zara_social_custom"
    assert manager._social_own_author_ids == frozenset({"111"})


def test_social_collection_attaches_eagerly_without_an_embedding_function(monkeypatch):
    client = NamedClient(
        {
            "zara_memory": ScriptedCollection(),
            "zara_ai_history": ScriptedCollection(),
            "zara_social": RecordingCollection(),
        }
    )
    install_chroma(monkeypatch, client)
    manager = MemoryManager(settings={"embedding_backend": "unknown"}, **consent_config())
    assert client.requested_names == [
        "zara_memory",
        "zara_ai_history",
        "zara_social",
    ]
    manager._social_collection = None
    store_social(manager)
    assert len(client.collections["zara_social"].upserts) == 1


def test_social_collection_lazily_reattaches_when_reset(monkeypatch):
    social = RecordingCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    manager._social_collection = None

    memory_id = store_social(manager)

    assert manager._social_collection is social
    assert social.upserts[0]["ids"][0] == memory_id


def test_social_store_ensure_failure_falls_back_to_mirror(monkeypatch):
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, RecordingCollection(), **consent_config()
    )

    class ExplodingClient:
        def get_or_create_collection(self, **_kwargs):
            raise RuntimeError("boom")

    manager._social_collection = None
    manager._client = ExplodingClient()
    memory_id = store_social(manager)
    assert memory_id
    assert manager.health_status == "local_fallback"
    assert len(manager._social_memories) == 1


def test_retrieve_social_query_failure_falls_back_to_the_mirror(monkeypatch):
    class ExplodingQuery(RecordingCollection):
        def query(self, **kwargs):
            raise RuntimeError("boom")

    social = ExplodingQuery()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    manager._social_memories.append(
        {
            "id": "m-1",
            "text": "You: hello",
            "metadata": {"kind": SOCIAL_GIST_KIND, "source": "discord", "own": True},
        }
    )

    entries = manager.retrieve_social("hello")

    assert [entry["text"] for entry in entries] == ["You: hello"]
    assert manager.health_status == "local_fallback"


def test_social_local_retrieval_uses_term_overlap_and_skips_non_matches(monkeypatch):
    manager = local_manager(monkeypatch, **consent_config())
    store_social(manager, "raid night plan", channel_id="c1")
    store_social(manager, "whisper of the void", channel_id="c2")
    manager._social_memories.append({"id": "m-0", "text": "", "metadata": {}})

    entries = manager.retrieve_social("plan night")

    assert [entry["channel_id"] for entry in entries] == ["c1"]
    assert manager.retrieve_social("completely unrelated words") == []


def test_social_entries_tolerate_corrupt_msg_counts(monkeypatch):
    social = ScriptedCollection()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    social.script(
        [
            social_gist(
                "a", "m-1", metadata={"source": "discord", "msg_counts": "not-json"}
            ),
            social_gist("b", "m-2", metadata={"source": "discord", "msg_counts": "5"}),
        ]
    )

    entries = manager.retrieve_social("a")

    assert all(entry["msg_counts"] is None for entry in entries)


def test_apply_social_records_accepts_duck_records_without_provenance(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)
    result = manager.apply_social_records(
        [duck_record(provenance=None)],
        source="discord",
        author_ids_by_conversation={"chan-1": ["111"]},
    )
    assert result.stored == 1
    metadata = social.upserts[0]["metadatas"][0]
    assert metadata["export_sha"] == ""
    assert metadata["channel_id"] == "chan-1"


def test_apply_social_records_primary_author_prefers_the_own_id(monkeypatch):
    social = RecordingCollection()
    manager = social_batch_manager(monkeypatch, social)

    manager.apply_social_records(
        [make_record(msg_counts={"alice": 3})],
        source="discord",
        author_ids_by_conversation={"chan-1": ["222"]},
    )

    metadata = social.upserts[0]["metadatas"][0]
    assert metadata["author_id"] == "222"
    assert metadata["own"] is False


def test_clear_principal_state_social_teardown_failure_raises(monkeypatch):
    class ExplodingDelete(RecordingCollection):
        def delete(self, ids):
            raise RuntimeError("boom")

    social = ExplodingDelete()
    manager = scripted_manager(
        monkeypatch, ScriptedCollection(), None, social, **consent_config()
    )
    store_social(manager)

    with pytest.raises(MemoryOperationError, match="Principal memory teardown failed"):
        manager.clear_principal_state()
