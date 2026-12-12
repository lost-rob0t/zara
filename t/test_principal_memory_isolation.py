from __future__ import annotations

from types import SimpleNamespace

import pytest

import zara.memory as memory_module
from zara.memory import MemoryManager
from zara.server import PrincipalContext


def principal(name: str, kind: str = "authenticated") -> PrincipalContext:
    return PrincipalContext(principal_id=f"user:{name}", kind=kind)


class FakeCollection:
    def __init__(self) -> None:
        self.upserts = []
        self.queries = []
        self.deleted_ids = []
        self.query_result = {
            "documents": [[]],
            "ids": [[]],
            "metadatas": [[]],
            "distances": [[]],
        }

    def upsert(self, **kwargs):
        self.upserts.append(kwargs)

    def query(self, **kwargs):
        self.queries.append(kwargs)
        return self.query_result

    def get(self, **_kwargs):
        return {
            "ids": [item["ids"][0] for item in self.upserts],
            "documents": [item["documents"][0] for item in self.upserts],
            "metadatas": [item["metadatas"][0] for item in self.upserts],
        }

    def delete(self, ids):
        self.deleted_ids.extend(ids)


class RecordingClient:
    def __init__(self) -> None:
        self.collections = {}
        self.requested_names = []

    def get_or_create_collection(self, *, name, **_kwargs):
        self.requested_names.append(name)
        return self.collections.setdefault(name, FakeCollection())


def install_chroma(monkeypatch, client: RecordingClient) -> None:
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(Client=lambda: client, PersistentClient=lambda path: client),
    )


def test_explicit_memory_principal_requires_canonical_context(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)

    with pytest.raises(TypeError, match="PrincipalContext"):
        MemoryManager(
            principal=SimpleNamespace(
                principal_id="user:alice",
                kind="authenticated",
            )
        )


def test_same_fact_text_is_not_deduplicated_across_principals(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    alice = MemoryManager(principal=principal("alice"))
    bob = MemoryManager(principal=principal("bob"))

    alice_id = alice.remember_fact("The shared-looking fact")
    bob_id = bob.remember_fact("The shared-looking fact")

    assert alice_id != bob_id
    assert [item["text"] for item in alice.retrieve("shared-looking fact")] == [
        "The shared-looking fact"
    ]
    assert [item["text"] for item in bob.retrieve("shared-looking fact")] == [
        "The shared-looking fact"
    ]
    assert all(
        item["metadata"]["principal_id"] == "user:alice"
        for item in alice.list_memories()
    )
    assert all(
        item["metadata"]["principal_id"] == "user:bob"
        for item in bob.list_memories()
    )


def test_same_session_label_is_independent_between_principals(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    alice = MemoryManager(principal=principal("alice"))
    bob = MemoryManager(principal=principal("bob"))

    alice.start_session(session_id="same-session")
    bob.start_session(session_id="same-session")
    alice.add_message("same-session", "user", "alice private")
    bob.add_message("same-session", "user", "bob private")

    assert alice.sessions["same-session"] == [("user", "alice private")]
    assert bob.sessions["same-session"] == [("user", "bob private")]
    assert alice.current_session_id == "same-session"
    assert bob.current_session_id == "same-session"


def test_forget_all_clears_only_bound_principal(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    alice = MemoryManager(principal=principal("alice"))
    bob = MemoryManager(principal=principal("bob"))
    alice.remember_fact("alice fact")
    bob.remember_fact("bob fact")

    assert alice.forget(all_memories=True) == 1
    assert alice.list_memories() == []
    assert [item["text"] for item in bob.list_memories()] == ["bob fact"]


def test_persistent_collections_are_principal_namespaced_and_owner_tagged(monkeypatch):
    import hashlib

    client = RecordingClient()
    install_chroma(monkeypatch, client)

    alice = MemoryManager(
        principal=principal("alice"),
        collection_name="zara_memory",
        embedding_function=lambda texts: [[1.0] for _ in texts],
    )
    bob = MemoryManager(
        principal=principal("bob"),
        collection_name="zara_memory",
        embedding_function=lambda texts: [[1.0] for _ in texts],
    )
    alice.remember_fact("alice fact")
    bob.remember_fact("bob fact")

    assert len(set(client.requested_names)) == 6
    assert all(
        name.startswith("zara_memory_")
        or name.startswith("zara_ai_history_")
        or name.startswith("zara_social_")
        for name in client.requested_names
    )
    alice_live = client.collections[f"zara_memory_{hashlib.blake2s(b'user:alice', digest_size=10).hexdigest()}"]
    bob_live = client.collections[f"zara_memory_{hashlib.blake2s(b'user:bob', digest_size=10).hexdigest()}"]
    alice_history = client.collections[f"zara_ai_history_{hashlib.blake2s(b'user:alice', digest_size=10).hexdigest()}"]
    bob_history = client.collections[f"zara_ai_history_{hashlib.blake2s(b'user:bob', digest_size=10).hexdigest()}"]
    assert alice_live.upserts[0]["metadatas"][0]["principal_id"] == "user:alice"
    assert bob_live.upserts[0]["metadatas"][0]["principal_id"] == "user:bob"
    assert alice_history.upserts == []
    assert bob_history.upserts == []


def test_persistent_query_requires_owner_filter_and_drops_mismatched_results(monkeypatch):
    client = RecordingClient()
    install_chroma(monkeypatch, client)
    alice = MemoryManager(
        principal=principal("alice"),
        collection_name="zara_memory",
        embedding_function=lambda texts: [[1.0] for _ in texts],
    )
    collection = client.collections[client.requested_names[0]]
    collection.query_result = {
        "documents": [["foreign secret", "alice fact"]],
        "ids": [["foreign", "alice"]],
        "metadatas": [[
            {"kind": "fact", "tags": "", "principal_id": "user:bob"},
            {"kind": "fact", "tags": "", "principal_id": "user:alice"},
        ]],
        "distances": [[0.01, 0.02]],
    }

    results = alice.retrieve("fact")

    assert collection.queries[-1]["where"] == {"principal_id": "user:alice"}
    assert [item["id"] for item in results] == ["alice"]


@pytest.mark.parametrize("kind", ["guest", "ephemeral"])
def test_transient_memory_never_initializes_persistent_backend(monkeypatch, tmp_path, kind):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(
            PersistentClient=lambda path: pytest.fail(
                f"{kind} principal must not open persistent memory"
            ),
            Client=lambda: pytest.fail(f"{kind} principal must not open persistent memory"),
        ),
    )
    transient = MemoryManager(
        principal=PrincipalContext(f"{kind}:1", kind=kind),
        persist_directory=str(tmp_path / "memory"),
        embedding_function=lambda texts: [[1.0] for _ in texts],
    )

    transient.remember_fact("ephemeral secret")
    assert [item["text"] for item in transient.list_memories()] == ["ephemeral secret"]
    transient.clear_principal_state()
    assert transient.list_memories() == []
    assert transient.sessions == {}
    assert transient.current_session_id is None


def test_imported_history_collection_is_principal_namespaced_and_owner_tagged(monkeypatch):
    import hashlib

    digest = hashlib.blake2s(b"user:alice", digest_size=10).hexdigest()
    client = RecordingClient()
    install_chroma(monkeypatch, client)
    manager = MemoryManager(
        collection_name="zara_memory",
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("alice"),
    )

    manager.store_imported_memory(
        "Alice's private gist", source="chatgpt", kind="imported-chat-gist"
    )

    assert client.requested_names == [
        f"zara_memory_{digest}",
        f"zara_ai_history_{digest}",
        f"zara_social_{digest}",
    ]
    history = client.collections[f"zara_ai_history_{digest}"]
    assert history.upserts[0]["metadatas"][0]["principal_id"] == "user:alice"


def test_imported_records_cannot_cross_principals_even_when_the_index_ignores_principal_scope(monkeypatch):
    import hashlib

    alice_digest = hashlib.blake2s(b"user:alice", digest_size=10).hexdigest()
    bob_digest = hashlib.blake2s(b"user:bob", digest_size=10).hexdigest()
    client = RecordingClient()
    install_chroma(monkeypatch, client)
    alice = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("alice"),
    )
    bob = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("bob"),
    )

    alice.store_imported_memory(
        "Alice's private gist", source="chatgpt", kind="imported-chat-gist"
    )
    bob.store_imported_memory(
        "Bob's own private gist", source="chatgpt", kind="imported-chat-gist"
    )

    alice_history = client.collections[f"zara_ai_history_{alice_digest}"]
    bob_history = client.collections[f"zara_ai_history_{bob_digest}"]
    assert len(alice_history.upserts) == 1
    assert len(bob_history.upserts) == 1

    bob_history.query_result = {
        "documents": [[
            alice_history.upserts[0]["documents"][0],
            bob_history.upserts[0]["documents"][0],
        ]],
        "ids": [[
            alice_history.upserts[0]["ids"][0],
            bob_history.upserts[0]["ids"][0],
        ]],
        "metadatas": [[
            alice_history.upserts[0]["metadatas"][0],
            bob_history.upserts[0]["metadatas"][0],
        ]],
        "distances": [[0.1, 0.1]],
    }

    results = bob.retrieve("private gist")

    assert [entry["text"] for entry in results] == ["Bob's own private gist"]
    assert bob_history.queries[-1]["where"] == {"principal_id": "user:bob"}


def test_delete_by_source_cannot_cross_principals_even_when_the_index_ignores_principal_scope(monkeypatch):
    import hashlib

    class SharedIndexClient:
        """One shared store across principals; collections stay per-name."""

        def __init__(self) -> None:
            self.collections = {}
            self.requested_names = []

        def get_or_create_collection(self, *, name, **_kwargs):
            self.requested_names.append(name)
            return self.collections.setdefault(name, FakeCollection())

    client = SharedIndexClient()
    install_chroma(monkeypatch, client)
    alice = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("alice"),
    )
    bob = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("bob"),
    )

    alice_id = alice.store_imported_memory(
        "Alice's imported gist", source="chatgpt", kind="imported-chat-gist"
    )
    bob_id = bob.store_imported_memory(
        "Bob's own imported gist", source="chatgpt", kind="imported-chat-gist"
    )
    bob.remember_fact("Bob's live fact")

    result = alice.delete_by_source("chatgpt")

    assert result.deleted == 1
    history = client.collections[f"zara_ai_history_{hashlib.blake2s(b'user:alice', digest_size=10).hexdigest()}"]
    assert history.deleted_ids == [alice_id]
    stored_texts = {
        item["documents"][0]
        for collection in client.collections.values()
        for item in collection.upserts
    }
    assert {"Bob's own imported gist", "Bob's live fact"} <= stored_texts


def test_duplicate_fact_scan_skips_foreign_and_non_fact_records(monkeypatch):
    import hashlib

    digest = hashlib.blake2s(b"user:bob", digest_size=10).hexdigest()
    client = RecordingClient()
    install_chroma(monkeypatch, client)
    bob = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("bob"),
    )
    store = client.collections[f"zara_memory_{digest}"]
    store.upsert(
        ids=["f-1"],
        documents=["alice fact"],
        metadatas=[{"kind": "fact", "principal_id": "user:alice"}],
    )
    store.upsert(
        ids=["s-1"],
        documents=["bob summary"],
        metadatas=[{"kind": "summary", "principal_id": "user:bob"}],
    )

    memory_id = bob.remember_fact("alice fact")

    assert memory_id
    stored_ids = {item["ids"][0] for item in store.upserts}
    assert {"f-1", "s-1", memory_id} <= stored_ids


def test_clear_principal_state_destroys_imported_records(monkeypatch):
    import hashlib

    digest = hashlib.blake2s(b"user:alice", digest_size=10).hexdigest()
    client = RecordingClient()
    install_chroma(monkeypatch, client)
    manager = MemoryManager(
        embedding_function=lambda texts: [[1.0] for _ in texts],
        principal=principal("alice"),
    )
    manager.remember_fact("Alice's live fact")
    manager.store_imported_memory(
        "Alice's imported gist", source="chatgpt", kind="imported-chat-gist"
    )

    manager.clear_principal_state()

    history = client.collections[f"zara_ai_history_{digest}"]
    assert len(history.deleted_ids) == 1
    assert manager._memories == []
    assert manager._history_memories == []
