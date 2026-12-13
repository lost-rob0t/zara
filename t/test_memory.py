import urllib.error
from types import SimpleNamespace

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage

import zara.agent as agent_module
import zara.memory as memory_module
from zara.agent import AgentManager
from zara.agent.conversation import ConversationManager
from zara.agent.tools.registry import ToolRegistry
from zara.memory import MemoryManager
from zara.agent.tools.builtin_tools import (
    build_forget_tool,
    build_memory_list_tool,
    build_recall_tool,
    build_remember_tool,
)


class FakeCollection:
    def __init__(self, query_error=None, delete_error=None):
        self.query_error = query_error
        self.delete_error = delete_error
        self.upserts = []
        self.deleted_ids = []
        self.query_result = {
            "documents": [["remembered text"]],
            "ids": [["memory-1"]],
            "metadatas": [[{"kind": "fact", "tags": ""}]],
            "distances": [[0.1]],
        }

    def query(self, **kwargs):
        if self.query_error:
            raise self.query_error
        return self.query_result

    def upsert(self, **kwargs):
        self.upserts.append(kwargs)

    def get(self, **_kwargs):
        return {
            "ids": [item["ids"][0] for item in self.upserts],
            "documents": [item["documents"][0] for item in self.upserts],
            "metadatas": [item["metadatas"][0] for item in self.upserts],
        }

    def delete(self, ids):
        if self.delete_error:
            raise self.delete_error
        self.deleted_ids.extend(ids)
        selected = set(ids)
        self.upserts = [
            item for item in self.upserts if item["ids"][0] not in selected
        ]


class FakeClient:
    def __init__(self, collection):
        self.collection = collection
        self.other_collections = {}

    def get_or_create_collection(self, *, name="zara_memory", **_kwargs):
        if name == "zara_memory":
            return self.collection
        fresh = FakeCollection()
        fresh.query_result = {
            "documents": [[]],
            "ids": [[]],
            "metadatas": [[]],
            "distances": [[]],
        }
        return self.other_collections.setdefault(name, fresh)


def install_chroma(monkeypatch, client):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(Client=lambda: client, PersistentClient=lambda path: client),
    )


def test_disabled_memory_does_not_initialize_backend(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", True)
    monkeypatch.setattr(
        memory_module,
        "chromadb",
        SimpleNamespace(Client=lambda: pytest.fail("backend should not initialize")),
    )

    manager = MemoryManager(enabled=False)

    assert manager.get_health() == {"status": "disabled", "error": None}
    assert manager.retrieve("anything") == []


def test_chroma_client_failure_uses_local_fallback(monkeypatch, caplog):
    install_chroma(
        monkeypatch,
        SimpleNamespace(get_or_create_collection=lambda **kwargs: None),
    )
    monkeypatch.setattr(
        memory_module.chromadb,
        "Client",
        lambda: (_ for _ in ()).throw(RuntimeError("client unavailable")),
    )

    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    assert manager.health_status == "local_fallback"
    assert "client unavailable" in manager.health_error
    assert "using local memory" in caplog.text


def test_embedding_initialization_failure_uses_local_fallback(monkeypatch):
    install_chroma(monkeypatch, FakeClient(FakeCollection()))
    monkeypatch.setattr(
        memory_module,
        "embedding_functions",
        SimpleNamespace(
            ONNXMiniLM_L6_V2=lambda: (_ for _ in ()).throw(
                RuntimeError("embedding unavailable")
            )
        ),
    )

    manager = MemoryManager(settings={"embedding_backend": "onnx"})

    assert manager.health_status == "local_fallback"
    assert "embedding unavailable" in manager.health_error


def test_unavailable_ollama_embedding_falls_back_during_retrieval(monkeypatch):
    collection = FakeCollection(urllib.error.URLError("ollama unavailable"))
    install_chroma(monkeypatch, FakeClient(collection))
    manager = MemoryManager(settings={"embedding_backend": "ollama"})

    assert manager.health_status == "persistent"
    assert manager.retrieve("query") == []
    assert manager.health_status == "local_fallback"
    assert "ollama unavailable" in manager.health_error


def test_successful_persistent_memory(monkeypatch):
    collection = FakeCollection()
    install_chroma(monkeypatch, FakeClient(collection))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    memory_id = manager.remember_fact("remembered text")

    assert manager.get_health() == {"status": "persistent", "error": None}
    assert memory_id
    assert len(collection.upserts) == 1
    assert manager.retrieve("remembered") == [
        {
            "id": "memory-1",
            "text": "remembered text",
            "metadata": {"kind": "fact", "tags": ""},
            "score": 0.1,
            "created": None,
            "updated": None,
            "effective_time": None,
            "dated": False,
            "origin": "live",
            "source": None,
            "conversation_id": None,
            "export_sha": None,
            "title": None,
            "confidence": None,
        }
    ]


def test_session_transcript_and_summary_are_distinct_and_bounded(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager(settings={"summary_max_chars": 12})
    session_id = manager.start_session()
    manager.add_message(session_id, "user", "a long message")

    transcript = manager.summarise_session(session_id)
    summary = manager.summarise_session(session_id, summary_text="a concise summary")

    assert transcript == "user: a long"
    assert summary == "a concise su"
    assert [record["metadata"]["kind"] for record in manager._memories] == [
        "transcript",
        "summary",
    ]
    assert all(len(record["text"]) <= 12 for record in manager._memories)


def test_direct_session_summary_is_bounded(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager(settings={"summary_max_chars": 5})

    manager.store_session_summary("session", "123456789")

    assert manager._memories[0]["text"] == "12345"


def test_local_recall_matches_meaningful_query_terms(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    manager.remember_fact("My favorite color is blue")

    results = manager.retrieve("what is my favorite color")

    assert [entry["text"] for entry in results] == ["My favorite color is blue"]


def test_duplicate_facts_reuse_existing_memory(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()

    first_id = manager.remember_fact("My favorite color is blue")
    second_id = manager.remember_fact("  my FAVORITE color is blue  ")

    assert second_id == first_id
    assert len(manager.list_memories()) == 1


def test_forget_matching_memory_preserves_unrelated_records(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    manager.remember_fact("My favorite color is blue")
    manager.remember_fact("My dog's name is Pixel")

    deleted = manager.forget(query="forget everything about my favorite color")

    assert deleted == 1
    assert [entry["text"] for entry in manager.list_memories()] == [
        "My dog's name is Pixel"
    ]


def test_forget_current_session_clears_records_and_buffer(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    session_id = manager.start_session()
    manager.add_message(session_id, "user", "private conversation")
    manager.remember_fact("Session fact", session_id=session_id)
    manager.remember_fact("Unrelated fact", session_id="other-session")

    deleted = manager.forget(session_id=session_id)

    assert deleted == 1
    assert session_id not in manager.sessions
    assert manager.current_session_id is None
    assert [entry["text"] for entry in manager.list_memories()] == [
        "Unrelated fact"
    ]


def test_persistent_forget_deletes_exact_backend_ids(monkeypatch):
    collection = FakeCollection()
    install_chroma(monkeypatch, FakeClient(collection))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    target_id = manager.remember_fact("Forget this favorite color")
    manager.remember_fact("Keep this dog's name")

    deleted = manager.forget(memory_id=target_id)

    assert deleted == 1
    assert collection.deleted_ids == [target_id]
    assert [entry["text"] for entry in manager.list_memories()] == [
        "Keep this dog's name"
    ]


def test_persistent_forget_reports_delete_failure(monkeypatch):
    collection = FakeCollection(delete_error=RuntimeError("backend refused"))
    install_chroma(monkeypatch, FakeClient(collection))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    memory_id = manager.remember_fact("Do not pretend this was deleted")

    with pytest.raises(memory_module.MemoryOperationError, match="backend refused"):
        manager.forget(memory_id=memory_id)


def test_forget_return_records_reports_receipts_on_both_storage_paths(monkeypatch):
    collection = FakeCollection()
    install_chroma(monkeypatch, FakeClient(collection))
    persistent = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])
    persistent.remember_fact("Keep this receipt fact")
    target_id = persistent.remember_fact("Delete this receipt fact")

    receipts = persistent.forget(memory_id=target_id, return_records=True)

    assert receipts == [
        {"id": target_id, "kind": "fact", "text": "Delete this receipt fact"}
    ]
    assert collection.deleted_ids == [target_id]

    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    local = MemoryManager()
    local_id = local.remember_fact("Local receipt fact")

    assert local.forget(memory_id=local_id, return_records=True) == [
        {"id": local_id, "kind": "fact", "text": "Local receipt fact"}
    ]


def test_forget_default_return_stays_a_count(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    manager.remember_fact("Counted receipt fact")

    assert manager.forget(query="counted receipt fact") == 1


def test_forget_return_records_bounds_receipt_text(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    target_id = manager.remember_fact("x" * 400)

    receipts = manager.forget(memory_id=target_id, return_records=True)

    assert receipts == [{"id": target_id, "kind": "fact", "text": "x" * 120}]


def test_forget_return_records_session_receipts_carry_kind_and_text(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    session_id = manager.start_session()
    manager.remember_fact("Session receipt fact", session_id=session_id)

    receipts = manager.forget(session_id=session_id, return_records=True)

    assert [receipt["text"] for receipt in receipts] == ["Session receipt fact"]
    assert all(receipt["kind"] == "fact" for receipt in receipts)
    assert all(receipt["id"] for receipt in receipts)


def test_forget_tool_requires_confirmation_for_all_memories(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    manager.remember_fact("A private fact")
    tool = build_forget_tool(manager)

    refused = tool.invoke({"all_memories": True, "confirm": False})
    deleted = tool.invoke({"all_memories": True, "confirm": True})

    assert "Refusing" in refused
    assert deleted.startswith("Permanently deleted 1 memory.")
    assert "[fact] A private fact" in deleted
    assert manager.list_memories() == []


def test_memory_list_tool_exposes_ids_for_targeted_deletion(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    memory_id = manager.remember_fact("A visible fact")
    tool = build_memory_list_tool(manager)

    result = tool.invoke({"limit": 20})

    assert memory_id in result
    assert "A visible fact" in result


def test_remember_tool_returns_stored_memory_id(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    tool = build_remember_tool(manager)

    result = tool.invoke({"text": "A rememberable fact"})
    stored_id = manager.list_memories()[0]["id"]

    assert f"Stored memory (id: {stored_id})." == result


def test_forget_tool_echoes_deleted_record_by_id(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    target_id = manager.remember_fact("My favorite color is blue")
    manager.remember_fact("My dog's name is Pixel")
    tool = build_forget_tool(manager)

    result = tool.invoke({"memory_id": target_id})

    assert result.startswith("Permanently deleted 1 memory.")
    assert f"- (id: {target_id}) [fact] My favorite color is blue" in result
    assert "Pixel" not in result


def test_forget_tool_echoes_every_matched_record(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    blue_id = manager.remember_fact("My favorite color is blue")
    sky_id = manager.remember_fact("The sky is blue today")
    manager.remember_fact("My dog's name is Pixel")
    tool = build_forget_tool(manager)

    result = tool.invoke({"query": "blue"})

    assert result.startswith("Permanently deleted 2 memories.")
    assert f"- (id: {blue_id}) [fact] My favorite color is blue" in result
    assert f"- (id: {sky_id}) [fact] The sky is blue today" in result
    assert "Pixel" not in result


def test_forget_tool_session_path_echoes_receipts(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    session_id = manager.start_session()
    fact_id = manager.remember_fact("Session receipt fact", session_id=session_id)
    manager.remember_fact("Unrelated receipt fact", session_id="other-session")
    tool = build_forget_tool(manager)

    result = tool.invoke({"current_session": True})

    assert result.startswith("Permanently deleted 1 memory.")
    assert f"- (id: {fact_id}) [fact] Session receipt fact" in result
    assert "Unrelated receipt fact" not in result


def test_forget_tool_receipt_caps_at_ten_records(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    for index in range(12):
        manager.remember_fact(f"Cap receipt fact number {index}")
    tool = build_forget_tool(manager)

    result = tool.invoke({"query": "cap receipt fact"})

    assert result.startswith("Permanently deleted 12 memories.")
    assert result.count("- (id: ") == 10
    assert "... and 2 more deleted." in result


def test_forget_tool_pins_zero_match_refusal_and_scope_messages(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    tool = build_forget_tool(manager)

    assert tool.invoke({"query": "nothing matches this"}) == "No matching memories found."
    assert (
        tool.invoke({"all_memories": True, "confirm": True})
        == "All memory sessions cleared; no stored memories matched."
    )
    assert (
        tool.invoke({"current_session": True})
        == "There is no current memory session to forget."
    )
    assert (
        tool.invoke({"all_memories": True, "confirm": False})
        == "Refusing to delete all memories without explicit confirmation."
    )
    assert (
        tool.invoke({})
        == "Choose exactly one target: query, memory ID, current session, or all memories."
    )
    assert (
        tool.invoke({"query": "a", "memory_id": "b"})
        == "Choose exactly one target: query, memory ID, current session, or all memories."
    )


def test_only_forget_declares_approval_requirement(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()

    assert build_forget_tool(manager).metadata == {"zara_requires_approval": True}
    for tool in (
        build_remember_tool(manager),
        build_recall_tool(manager),
        build_memory_list_tool(manager),
    ):
        assert not (getattr(tool, "metadata", None) or {}).get(
            "zara_requires_approval", False
        )


def test_registry_gates_forget_but_not_memory_reads(monkeypatch):
    monkeypatch.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    manager = MemoryManager()
    registry = ToolRegistry()
    registry.register_tools(
        [
            build_remember_tool(manager),
            build_recall_tool(manager),
            build_memory_list_tool(manager),
            build_forget_tool(manager),
        ]
    )

    assert registry.requires_approval("forget", "chat-1") is True
    for name in ("remember", "recall", "memory_list"):
        assert registry.requires_approval(name, "chat-1") is False, name


def test_forget_tool_falls_back_to_count_for_closed_signature_providers():
    class ClosedProvider:
        current_session_id = None

        def remember_fact(self, text, tags=None, session_id=None, source="agent"):
            return "fact-1"

        def retrieve(self, query, k=5):
            return []

        def list_memories(self, limit=50, include_kinds=None):
            return []

        def forget(self, memory_id=None, query=None, session_id=None, all_memories=False):
            return 2

        def start_session(self):
            return "session-1"

        def add_message(self, session, role, text):
            return None

        def summarise_session(self, session):
            return None

    tool = build_forget_tool(ClosedProvider())

    assert tool.invoke({"query": "outdated fact"}) == "Permanently deleted 2 memories."


def test_forget_tool_surfaces_provider_typeerror_without_retry():
    class ExplodingReceiptsProvider:
        current_session_id = None
        calls = 0

        def remember_fact(self, text, tags=None, session_id=None, source="agent"):
            return "fact-1"

        def retrieve(self, query, k=5):
            return []

        def list_memories(self, limit=50, include_kinds=None):
            return []

        def forget(
            self,
            memory_id=None,
            query=None,
            session_id=None,
            all_memories=False,
            return_records=False,
        ):
            self.calls += 1
            raise TypeError("boom")

        def start_session(self):
            return "session-1"

        def add_message(self, session, role, text):
            return None

        def summarise_session(self, session):
            return None

    provider = ExplodingReceiptsProvider()
    tool = build_forget_tool(provider)

    assert tool.invoke({"query": "anything"}) == "Memory deletion failed: boom"
    assert provider.calls == 1


@pytest.mark.asyncio
async def test_memory_context_is_transient_across_turns(monkeypatch):
    class FakeConfig:
        def get_section(self, name):
            if name == "agent":
                return {"max_steps": 3}
            return {}

        def get_agent_system_prompt(self):
            return "system prompt"

    memory = SimpleNamespace(
        retrieve=lambda query, k: [
            {"text": f"memory for {query}", "metadata": {"kind": "fact"}}
        ]
    )
    manager = AgentManager.__new__(AgentManager)
    manager.config = FakeConfig()
    manager.llm_client = object()
    manager.tool_registry = object()
    manager.memory_manager = memory
    manager.memory_context_limit = 1200
    manager.memory_top_k = 5
    manager.conversation_manager = ConversationManager()
    manager.principal = None
    manager.approval_controller = SimpleNamespace(publisher=None)

    calls = []

    async def fake_loop(llm_client, tool_registry, state, **_kwargs):
        calls.append(list(state["messages"]))
        return {
            "messages": [*state["messages"], AIMessage(content="answer")],
            "response": "answer",
            "tool_results": [],
        }

    monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)

    await manager.process_async("first")
    await manager.process_async("second")

    persisted = manager.conversation_manager.conversation_history
    assert not any(isinstance(message, SystemMessage) for message in persisted)
    assert all("Relevant memories:" not in str(message.content) for message in persisted)
    assert [type(message) for message in persisted] == [
        HumanMessage,
        AIMessage,
        HumanMessage,
        AIMessage,
    ]
    assert all(
        sum(isinstance(message, SystemMessage) for message in call) == 2
        for call in calls
    )


def test_agent_manager_replaces_only_builtin_memory_tools():
    class Registry:
        def __init__(self):
            self.unregistered = []
            self.registered = []

        def get_tool(self, _name):
            return None

        def unregister_tools(self, names):
            self.unregistered.extend(names)

        def register_tools(self, tools):
            self.registered.extend(tools)

    class Provider:
        current_session_id = None

        def remember_fact(self, *args, **kwargs):
            return "memory-id"

        def retrieve(self, *args, **kwargs):
            return []

        def list_memories(self, *args, **kwargs):
            return []

        def forget(self, *args, **kwargs):
            return 0

        def start_session(self, *args, **kwargs):
            return "session"

        def add_message(self, *args, **kwargs):
            return None

        def summarise_session(self, *args, **kwargs):
            return None

    manager = AgentManager.__new__(AgentManager)
    manager.tool_registry = Registry()
    manager.memory_manager = object()
    provider = Provider()

    manager.replace_memory_manager(provider)

    assert manager.memory_manager is provider
    assert manager.tool_registry.unregistered == [
        "remember",
        "recall",
        "memory_list",
        "forget",
    ]
    assert [tool.name for tool in manager.tool_registry.registered] == [
        "remember",
        "recall",
        "memory_list",
        "forget",
    ]


def test_rejected_custom_embedding_fully_neutralizes_persistent_handles(monkeypatch):
    install_chroma(
        monkeypatch,
        SimpleNamespace(
            get_or_create_collection=lambda **kwargs: (_ for _ in ()).throw(
                ValueError("embedding function rejected")
            )
        ),
    )

    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    assert manager.health_status == "local_fallback"
    assert "embedding function rejected" in manager.health_error
    assert manager._client is None
    assert manager._collection is None
    assert manager._embedding_function is None
    memory_id = manager.remember_fact("Fallback stored fact")
    assert [entry["id"] for entry in manager.retrieve("Fallback stored fact")] == [
        memory_id
    ]
    assert [entry["id"] for entry in manager.list_memories()] == [memory_id]


def test_lazy_recreation_after_fallback_refused_and_local_store_stays_canonical(
    monkeypatch,
):
    collection = FakeCollection(query_error=RuntimeError("backend died"))
    install_chroma(monkeypatch, FakeClient(collection))
    manager = MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])

    assert manager.retrieve("anything") == []
    assert manager.health_status == "local_fallback"
    local_id = manager.remember_fact("Written while in fallback")

    with pytest.raises(memory_module.MemoryOperationError):
        manager._setup_chroma(lambda texts: [[1.0] for _ in texts])

    results = manager.retrieve("Written while in fallback")
    assert [entry["id"] for entry in results] == [local_id]
    assert [entry["text"] for entry in results] == ["Written while in fallback"]
    assert manager._client is None
    assert manager._collection is None
    assert manager._embedding_function is None
    assert manager.health_status == "local_fallback"


def test_agent_manager_rejects_incomplete_memory_provider_before_tool_mutation():
    class Registry:
        def unregister_tools(self, _names):
            raise AssertionError("registry must not mutate")

        def register_tools(self, _tools):
            raise AssertionError("registry must not mutate")

    manager = AgentManager.__new__(AgentManager)
    manager.tool_registry = Registry()
    manager.memory_manager = object()

    with pytest.raises(TypeError, match="memory provider"):
        manager.replace_memory_manager(object())
