"""Per-chat model pinning (spp2).

Selecting a provider/model pins a resolved snapshot on that conversation
only. Default selection changes never rewrite existing pins, a turn keeps
its resolved client for the whole generation, and new conversations inherit
the default at capture time so later default changes cannot move them.
"""

from __future__ import annotations

import sqlite3
from pathlib import Path
from typing import Optional

import pytest
from langchain_core.messages import AIMessage

from zara.agent import AgentManager
from zara.desktop.conversation.models import ConversationRecord
from zara.desktop.conversation.service import ConversationService
from zara.desktop.conversation.store import ConversationStore
from zara.runtime import events
from zara.llm import ProviderSelectionError
from zara.principals import PrincipalContext
from zara.runtime.backend import LangGraphRuntimeBackend
from zara.database import DatabaseManager


class RecordingLLM:
    def __init__(self, provider: str, model: str):
        self.provider = provider
        self.model = model
        self.calls: list[list] = []

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        return AIMessage(content="done")


class PinningConfig:
    """Stub config exposing a mutable default llm selection."""

    def __init__(self, config_dir: Path, provider: str = "ollama", model: str = ""):
        self.config_dir = config_dir
        self._provider = provider
        self._model = model
        self._agent = {"conversation_timeout": 60, "max_steps": 3}

    def get_llm_config(self):
        return {
            "provider": self._provider,
            "model": self._model or None,
            "endpoint": None,
            "anthropic_api_key": None,
            "openai_api_key": None,
            "openrouter_api_key": None,
        }

    def get_section(self, name: str):
        sections = {
            "agent": dict(self._agent),
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {"required_tools": [], "timeout_seconds": 5.0, "max_pending": 4},
            "context": {},
            "skills": {"enabled": False},
            "hooks": {"enabled": True, "allow_override": True},
        }
        return sections.get(name, {})

    def get_hooks_config(self):
        return {"enabled": True, "allow_override": True}

    def get_module_search_paths(self):
        return []

    def get_tool_config(self):
        return {"file_tools": False}

    def get_experts_config(self):
        return {"enabled": False, "extra_roots": []}

    def get_agent_system_prompt(self):
        return "Test assistant."

    def get_approval_policy_config(self):
        return {"approvals_enabled": False}


@pytest.fixture
def manager(tmp_path, monkeypatch):
    monkeypatch.setenv("OPENAI_API_KEY", "test-openai")
    monkeypatch.setenv("ANTHROPIC_API_KEY", "test-anthropic")
    monkeypatch.setenv("OPENROUTER_API_KEY", "test-openrouter")
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    created: list[tuple[str, Optional[str]]] = []
    clients: dict[tuple[str, Optional[str]], RecordingLLM] = {}

    def fake_client_factory(_self, llm_config):
        selection = (llm_config.get("provider", "ollama"), llm_config.get("model"))
        if selection not in clients:
            created.append(selection)
            clients[selection] = RecordingLLM(*selection)
        return clients[selection]

    monkeypatch.setattr(AgentManager, "_create_llm_client", fake_client_factory)
    manager = AgentManager(
        config=PinningConfig(tmp_path / "cfg"),
        memory_manager=None,
        principal=PrincipalContext("test:pinning", kind="test"),
    )
    manager._test_created_selections = created
    return manager


# --- pinning records on the right conversation only -------------------------------


def test_pin_records_on_target_conversation_only(manager):
    manager.pin_conversation("chat-a", "openai", "gpt-4o")

    assert manager.conversation_selection("chat-a") == ("openai", "gpt-4o")
    assert manager.conversation_selection("chat-b") == ("ollama", None)
    assert manager._provider_selection == ("ollama", None)


def test_pin_snapshot_resolves_endpoint_and_key_source(manager):
    manager.pin_conversation("chat-a", "openai", "gpt-4o")

    snapshot = manager.conversation_snapshot("chat-a")
    assert snapshot["provider"] == "openai"
    assert snapshot["model"] == "gpt-4o"
    assert snapshot["endpoint"] is None
    assert snapshot["key_source"] == "env:OPENAI_API_KEY"


def test_default_change_leaves_existing_pins_untouched(manager):
    manager.pin_conversation("chat-a", "openai", "gpt-4o")

    manager.select_provider("openrouter", "openrouter/free")

    assert manager.conversation_selection("chat-a") == ("openai", "gpt-4o")
    assert manager.conversation_selection("chat-b") == ("openrouter", "openrouter/free")


def test_new_conversation_inherits_default_at_capture(manager):
    manager.client_for_turn("chat-new")

    manager.select_provider("openai", "gpt-4o")

    assert manager.conversation_selection("chat-new") == ("ollama", None)


def test_pin_rejects_unknown_provider_without_recording(manager):
    with pytest.raises(ProviderSelectionError):
        manager.pin_conversation("chat-a", "gemini")

    assert manager.conversation_selection("chat-a") == ("ollama", None)


# --- mid-generation stability ------------------------------------------------------


def test_running_turn_client_not_swapped_mid_generation(manager):
    running_client = manager.client_for_turn("chat-a")
    manager.pin_conversation("chat-a", "openai", "gpt-4o")
    manager.select_provider("openrouter", "openrouter/free")

    assert running_client.provider == "ollama"
    assert running_client.model is None


def test_next_turn_uses_new_pin(manager):
    first = manager.client_for_turn("chat-a")
    manager.pin_conversation("chat-a", "openai", "gpt-4o")

    second = manager.client_for_turn("chat-a")

    assert second is not first
    assert second.provider == "openai"
    assert second.model == "gpt-4o"


def test_clients_reused_across_turns_of_same_snapshot(manager):
    first = manager.client_for_turn("chat-a")
    second = manager.client_for_turn("chat-a")

    assert second is first
    assert manager._test_created_selections == [("ollama", None)]


def test_backend_pins_conversation_through_manager(manager):
    backend = LangGraphRuntimeBackend(manager_factory=lambda: manager)
    backend._manager = manager

    backend.pin_conversation_provider("chat-a", "openai", "gpt-4o")

    assert manager.conversation_selection("chat-a") == ("openai", "gpt-4o")


def test_backend_pin_without_manager_support_raises_unsupported(tmp_path, monkeypatch):
    from zara.runtime.backend import UnsupportedRuntimeCommand

    class ManagerWithoutPins:
        def select_provider(self, provider, model=None):
            return provider, model

    backend = LangGraphRuntimeBackend(manager_factory=lambda: None)
    backend._manager = ManagerWithoutPins()

    with pytest.raises(UnsupportedRuntimeCommand):
        backend.pin_conversation_provider("chat-a", "openai", "gpt-4o")


def test_backend_pin_without_started_manager_raises(tmp_path):
    backend = LangGraphRuntimeBackend(manager_factory=lambda: None)

    with pytest.raises(RuntimeError, match="not started"):
        backend.pin_conversation_provider("chat-a", "openai", "gpt-4o")


def test_pin_requires_conversation_id(manager):
    with pytest.raises(ValueError):
        manager.pin_conversation("", "openai", "gpt-4o")


def test_snapshot_key_source_is_none_for_keyless_providers(manager):
    manager.client_for_turn("chat-a")

    assert manager.conversation_snapshot("chat-a")["key_source"] == "none"


def test_snapshot_key_source_is_config_for_non_env_key(tmp_path, monkeypatch):
    monkeypatch.setenv("OPENAI_API_KEY", "env-openai")

    class KeyedConfig(PinningConfig):
        def get_llm_config(self):
            config = super().get_llm_config()
            config["openai_api_key"] = "config-openai"
            return config

    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    monkeypatch.setattr(AgentManager, "_create_llm_client", lambda _s, _c: object())
    manager = AgentManager(
        config=KeyedConfig(tmp_path / "cfg"),
        memory_manager=None,
        principal=PrincipalContext("test:pinning", kind="test"),
    )
    manager.pin_conversation("chat-a", "openai", "gpt-4o")

    assert manager.conversation_snapshot("chat-a")["key_source"] == "config"


def test_pin_snapshot_keeps_config_endpoint_for_same_provider(tmp_path, monkeypatch):
    class EndpointConfig(PinningConfig):
        def get_llm_config(self):
            config = super().get_llm_config()
            config["endpoint"] = "http://10.0.0.5:11434/api/chat"
            return config

    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    created: list[tuple] = []

    def factory(_self, llm_config):
        created.append((llm_config.get("provider"), llm_config.get("endpoint")))
        return RecordingLLM(llm_config.get("provider"), llm_config.get("model"))

    monkeypatch.setattr(AgentManager, "_create_llm_client", factory)
    manager = AgentManager(
        config=EndpointConfig(tmp_path / "cfg"),
        memory_manager=None,
        principal=PrincipalContext("test:pinning", kind="test"),
    )
    manager.pin_conversation("chat-a", "ollama", "llama3.1")

    snapshot = manager.conversation_snapshot("chat-a")
    assert snapshot["endpoint"] == "http://10.0.0.5:11434/api/chat"
    assert manager.client_for_turn("chat-a").model == "llama3.1"


# --- store round-trip and migration ------------------------------------------------


def test_record_pin_snapshot_round_trip(tmp_path):
    store = ConversationStore(DatabaseManager(tmp_path / "history.db"))
    record = store.create_conversation("Pinned chat")
    record.provider = "openai"
    record.model = "gpt-4o"
    record.provider_endpoint = "https://proxy.example/v1"
    record.provider_key_source = "profile:work"
    store.save_conversation(record)

    loaded = store.get_conversation(record.id)

    assert loaded.provider == "openai"
    assert loaded.model == "gpt-4o"
    assert loaded.provider_endpoint == "https://proxy.example/v1"
    assert loaded.provider_key_source == "profile:work"


def test_migration_adds_pin_columns_to_legacy_database(tmp_path):
    db_path = tmp_path / "legacy.db"
    connection = sqlite3.connect(db_path)
    connection.execute(
        """
        CREATE TABLE desktop_conversations (
            id TEXT PRIMARY KEY,
            title TEXT NOT NULL,
            created_at TEXT NOT NULL,
            updated_at TEXT NOT NULL,
            provider TEXT NOT NULL DEFAULT '',
            model TEXT NOT NULL DEFAULT '',
            principal_id TEXT NOT NULL DEFAULT 'local:owner'
        )
        """
    )
    connection.execute(
        """
        INSERT INTO desktop_conversations
            (id, title, created_at, updated_at, provider, model)
        VALUES ('legacy-1', 'Old chat', '2026-01-01', '2026-01-01', 'ollama', 'llama3.2')
        """
    )
    connection.commit()
    connection.close()

    store = ConversationStore(DatabaseManager(db_path))

    columns = {
        row["name"]
        for row in store.database.fetch_one("SELECT * FROM desktop_conversations LIMIT 1") is None
        and []
        or _table_columns(store, "desktop_conversations")
    }
    assert "provider_endpoint" in columns
    assert "provider_key_source" in columns
    legacy = store.get_conversation("legacy-1")
    assert legacy.provider == "ollama"
    assert legacy.provider_endpoint == ""
    assert legacy.provider_key_source == ""

    record = store.create_conversation("After migration")
    record.provider_endpoint = "https://api.example/v1"
    record.provider_key_source = "config"
    store.save_conversation(record)
    assert store.get_conversation(record.id).provider_endpoint == "https://api.example/v1"


def _table_columns(store, table):
    return [
        {"name": row[1]}
        for row in store.database.fetch_all(f"PRAGMA table_info({table})")
    ]


# --- desktop service semantics ------------------------------------------------------


def _service(tmp_path):
    return ConversationService(ConversationStore(DatabaseManager(tmp_path / "svc.db")))


def test_provider_changed_event_does_not_rewrite_pinned_conversation(tmp_path):
    service = _service(tmp_path)
    state = service.create_conversation("Pinned")
    state.conversation.provider = "openai"
    state.conversation.model = "gpt-4o"
    state.conversation.provider_endpoint = "https://proxy.example/v1"
    state.conversation.provider_key_source = "profile:work"
    service.store.save_conversation(state.conversation)

    service.apply_event(events.ProviderChanged(provider="openrouter", model="openrouter/free"))

    loaded = service.store.get_conversation(state.conversation.id)
    assert loaded.provider == "openai"
    assert loaded.model == "gpt-4o"
    assert loaded.provider_endpoint == "https://proxy.example/v1"
    assert loaded.provider_key_source == "profile:work"


def test_provider_changed_event_does_not_retarget_any_conversation(tmp_path):
    service = _service(tmp_path)
    state = service.create_conversation("Unpinned")

    update = service.apply_event(
        events.ProviderChanged(provider="openai", model="gpt-4o")
    )

    loaded = service.store.get_conversation(state.conversation.id)
    assert loaded.provider == ""
    assert loaded.model == ""
    assert update is None
