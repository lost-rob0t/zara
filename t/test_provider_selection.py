"""Provider gadget runtime plumbing (issue #619).

The provider catalog and selection command are the daemon half of the
prompt-area gadget: a validated provider set, a bounded wire surface, a live
client swap between turns, credential failures that never crash the loop,
persisted selection restored on restart, and a context budget that follows
the selected model.
"""

from __future__ import annotations

import asyncio
import concurrent.futures
import json
from pathlib import Path
from typing import Optional

import pytest
import zmq
from langchain_core.messages import AIMessage

from zara.agent import AgentManager
from zara.agent.provider_selection import ProviderSelectionStore
from zara.llm import (
    LLMClient,
    PROVIDER_DEFAULT_MODELS,
    PROVIDER_MODEL_CATALOG,
    ProviderCatalogEntry,
    ProviderSelectionError,
    SUPPORTED_LLM_PROVIDERS,
    provider_requires_key,
)
from zara.principals import PrincipalContext
from zara.protocol import ProtocolMessage
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    provider_catalog_body,
    provider_catalog_entries_from_wire,
    provider_selection_body,
)
from zara.runtime.backend import (
    LangGraphRuntimeBackend,
    RuntimeBackend,
    UnsupportedRuntimeCommand,
)
from zara.runtime.commands import (
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    RequestProviderCatalog,
    SelectProvider,
)
from zara.runtime import bridge
from zara.runtime.host import RuntimeHost, RuntimeHostState
from zara.server import PrincipalContext, ServerState
from zara.zmq_transport import TransportConfig, ZaraZmqGateway, apply_socket_options


@pytest.fixture
def zmq_context():
    context = zmq.Context()
    try:
        yield context
    finally:
        context.term()


def protocol_message(message_type, body=None):
    return ProtocolMessage(
        type=message_type,
        id="req-619",
        timestamp_ns=1_000,
        payload_count=0,
        body=body,
    )


class RecordingLLM:
    def __init__(self, provider: str, model: str, max_input_tokens: Optional[int]):
        self.provider = provider
        self.model = model
        self.profile = {"max_input_tokens": max_input_tokens} if max_input_tokens else None
        self.calls: list[list] = []

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        self.calls.append(list(messages))
        return AIMessage(content="done")


class SelectionConfig:
    """Stub config with a real on-disk config_dir for the selection store."""

    def __init__(self, config_dir: Path, provider: str = "ollama", model: str = "", agent: dict | None = None):
        self.config_dir = config_dir
        self._provider = provider
        self._model = model
        self._agent = {"conversation_timeout": 60, "max_steps": 3, **(agent or {})}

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


def build_manager(config: SelectionConfig, clients: dict[str, RecordingLLM], monkeypatch):
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )

    def fake_client_factory(_self, llm_config):
        provider = llm_config.get("provider", "ollama")
        return clients[provider]

    monkeypatch.setattr(AgentManager, "_create_llm_client", fake_client_factory)
    return AgentManager(
        config=config,
        memory_manager=None,
        principal=PrincipalContext("test:provider", kind="test"),
    )


# ---------------------------------------------------------------------------
# Provider vocabulary


def test_provider_catalog_shape():
    assert SUPPORTED_LLM_PROVIDERS == ("anthropic", "openai", "openrouter", "ollama")
    assert set(PROVIDER_MODEL_CATALOG) == set(SUPPORTED_LLM_PROVIDERS)
    for provider, models in PROVIDER_MODEL_CATALOG.items():
        assert models, f"{provider} catalog must not be empty"
        assert PROVIDER_DEFAULT_MODELS[provider] in models
        assert all(isinstance(model, str) and model for model in models)
        assert len(models) <= 16
    assert [provider_requires_key(provider) for provider in SUPPORTED_LLM_PROVIDERS] == [
        True,
        True,
        True,
        False,
    ]


def test_missing_key_message_is_short_and_actionable(monkeypatch):
    monkeypatch.delenv("ANTHROPIC_API_KEY", raising=False)
    with pytest.raises(ValueError) as error:
        LLMClient._provider_config("anthropic", None, None, None)
    assert "ANTHROPIC_API_KEY" in str(error.value)


# ---------------------------------------------------------------------------
# Command validation


def test_select_provider_command_validation():
    command = SelectProvider(provider="ollama", model="llama3.2")
    assert command.provider == "ollama"
    assert command.model == "llama3.2"
    assert SelectProvider(provider="anthropic").model is None

    with pytest.raises(ValueError):
        SelectProvider(provider="zai")
    with pytest.raises(ValueError):
        SelectProvider(provider="")
    with pytest.raises(ValueError):
        SelectProvider(provider=123)
    with pytest.raises(ValueError):
        SelectProvider(provider="anthropic", model="")
    with pytest.raises(ValueError):
        SelectProvider(provider="anthropic", model="x" * 200)
    with pytest.raises(ValueError):
        SelectProvider(provider="anthropic", model="bad\x00model")
    with pytest.raises(ValueError):
        SelectProvider(provider="anthropic", model="bad\nmodel")


def test_catalog_command_is_a_runtime_command():
    command = RequestProviderCatalog()
    assert command.request_id


# ---------------------------------------------------------------------------
# Wire codec


def test_provider_select_codec():
    command = command_from_message(
        protocol_message("provider.select", body={"provider": "openai", "model": "gpt-4o"})
    )
    assert isinstance(command, SelectProvider)
    assert command.provider == "openai"
    assert command.model == "gpt-4o"
    assert command.request_id == "req-619"

    default_model = command_from_message(
        protocol_message("provider.select", body={"provider": "ollama"})
    )
    assert default_model.model is None

    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("provider.select", body={"provider": "nope"}))
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("provider.select", body={}))
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("provider.select", body={"provider": "openai", "extra": 1})
        )
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("provider.select", body={"provider": "openai", "model": "x" * 500})
        )


def test_provider_catalog_codec():
    command = command_from_message(protocol_message("provider.catalog", body={}))
    assert isinstance(command, RequestProviderCatalog)
    assert command.request_id == "req-619"
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("provider.catalog", body={"token": "x"}))


def test_provider_selection_body_round_trip():
    selection = ProviderSelectionReceipt(
        request_id="req-619",
        provider="openai",
        model="gpt-4o",
        applied=True,
    )
    assert provider_selection_body(selection) == {
        "provider": "openai",
        "model": "gpt-4o",
        "applied": True,
        "error": "",
    }

    failure = ProviderSelectionReceipt(
        request_id="req-619",
        provider="anthropic",
        model="",
        applied=False,
        error="ANTHROPIC_API_KEY is not set",
    )
    assert provider_selection_body(failure)["applied"] is False
    assert provider_selection_body(failure)["error"] == "ANTHROPIC_API_KEY is not set"


def test_provider_catalog_body_round_trip():
    catalog = ProviderCatalogReceipt(
        request_id="req-619",
        providers=(
            ProviderCatalogEntry(id="openai", requires_key=True, models=("gpt-4o",)),
            ProviderCatalogEntry(id="ollama", requires_key=False, models=("llama3.2",)),
        ),
        active_provider="ollama",
        active_model="llama3.2",
    )
    body = provider_catalog_body(catalog)
    assert body["active"] == {"provider": "ollama", "model": "llama3.2"}
    assert body["providers"][0]["id"] == "openai"
    assert body["providers"][0]["requires_key"] is True
    assert provider_catalog_entries_from_wire(body) == catalog.providers

    with pytest.raises(RuntimeCodecError):
        provider_catalog_entries_from_wire({"providers": "nope"})
    with pytest.raises(RuntimeCodecError):
        provider_catalog_body(ProviderSelectionReceipt(request_id="req-619"))


# ---------------------------------------------------------------------------
# Backend contract


def test_runtime_backend_defaults_are_unsupported():
    backend = RuntimeBackend()
    with pytest.raises(UnsupportedRuntimeCommand):
        backend.select_provider("ollama", None)
    with pytest.raises(UnsupportedRuntimeCommand):
        backend.provider_catalog()


def test_langgraph_backend_delegates_to_manager(monkeypatch, tmp_path):
    clients = {"ollama": RecordingLLM("ollama", "llama3.2", 4096)}
    manager = build_manager(SelectionConfig(tmp_path), clients, monkeypatch)
    backend = LangGraphRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    entries, active_provider, active_model = backend.provider_catalog()
    assert {entry.id for entry in entries} == set(SUPPORTED_LLM_PROVIDERS)
    assert (active_provider, active_model) == ("ollama", "llama3.2")

    selected_provider, selected_model = backend.select_provider("ollama", "qwen2.5")
    assert (selected_provider, selected_model) == ("ollama", "qwen2.5")


# ---------------------------------------------------------------------------
# Live switch semantics


def test_next_turn_uses_selected_provider(monkeypatch, tmp_path):
    monkeypatch.setenv("OPENAI_API_KEY", "test-key")
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    openai = RecordingLLM("openai", "gpt-4o", 100000)
    clients = {"ollama": ollama, "openai": openai}
    manager = build_manager(SelectionConfig(tmp_path), clients, monkeypatch)

    seen_clients: list[object] = []

    async def recording_loop(llm, _registry, state, **_kwargs):
        seen_clients.append(llm)
        state["response"] = "ok"
        return state

    manager.register_agent_loop_backend("recording", "test:recording", recording_loop)
    manager.config._agent["backend"] = "recording"

    asyncio.run(manager.process_async("first turn"))
    assert seen_clients == [ollama]

    provider, model = manager.select_provider("openai", "gpt-4o")
    assert (provider, model) == ("openai", "gpt-4o")
    assert manager.llm_client is openai

    asyncio.run(manager.process_async("second turn"))
    assert seen_clients == [ollama, openai]
    assert seen_clients[1].provider == "openai"


def test_missing_credential_keeps_current_provider(monkeypatch, tmp_path):
    monkeypatch.delenv("ANTHROPIC_API_KEY", raising=False)
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    manager = build_manager(SelectionConfig(tmp_path), {"ollama": ollama}, monkeypatch)
    original_client = manager.llm_client

    with pytest.raises(ProviderSelectionError) as error:
        manager.select_provider("anthropic", "claude-sonnet-4-20250514")
    assert "ANTHROPIC_API_KEY" in str(error.value)
    assert manager.llm_client is original_client
    assert not (tmp_path / "provider_selection.json").exists()


def test_unknown_provider_rejected(monkeypatch, tmp_path):
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    manager = build_manager(SelectionConfig(tmp_path), {"ollama": ollama}, monkeypatch)
    original_client = manager.llm_client
    with pytest.raises(ProviderSelectionError):
        manager.select_provider("zai", "glm-4.6")
    assert manager.llm_client is original_client


def test_budget_rederives_after_switch(monkeypatch, tmp_path):
    monkeypatch.setenv("OPENAI_API_KEY", "test-key")
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    openai = RecordingLLM("openai", "gpt-4o", 100000)
    clients = {"ollama": ollama, "openai": openai}
    manager = build_manager(SelectionConfig(tmp_path), clients, monkeypatch)
    manager._ensure_context_runtime()
    assert manager.context_manager.effective_max_tokens == 4096
    manager.select_provider("openai", "gpt-4o")
    assert manager._model_context_limit() == 100000
    assert manager.context_manager.effective_max_tokens == 100000


# ---------------------------------------------------------------------------
# Persistence + restore precedence


def test_selection_persists_and_restores(monkeypatch, tmp_path):
    monkeypatch.delenv("ZARA_LLM_PROVIDER", raising=False)
    monkeypatch.delenv("ZARA_LLM_MODEL", raising=False)
    monkeypatch.setenv("OPENAI_API_KEY", "test-key")
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    openai = RecordingLLM("openai", "gpt-4o", 100000)
    clients = {"ollama": ollama, "openai": openai}
    config = SelectionConfig(tmp_path)
    manager = build_manager(config, clients, monkeypatch)
    manager.select_provider("openai", "gpt-4o")

    document = json.loads((tmp_path / "provider_selection.json").read_text())
    assert document["provider"] == "openai"
    assert document["model"] == "gpt-4o"

    restored = build_manager(config, clients, monkeypatch)
    assert restored.llm_client is openai
    assert restored.provider_selection() == ("openai", "gpt-4o")


def test_env_overrides_persisted_selection(monkeypatch, tmp_path):
    monkeypatch.setenv("ZARA_LLM_PROVIDER", "ollama")
    monkeypatch.delenv("ZARA_LLM_MODEL", raising=False)
    monkeypatch.setenv("OPENAI_API_KEY", "test-key")
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    openai = RecordingLLM("openai", "gpt-4o", 100000)
    clients = {"ollama": ollama, "openai": openai}
    config = SelectionConfig(tmp_path)
    manager = build_manager(config, clients, monkeypatch)
    manager.select_provider("openai", "gpt-4o")

    restarted = build_manager(config, clients, monkeypatch)
    assert restarted.llm_client is ollama


def test_corrupt_store_is_ignored(monkeypatch, tmp_path):
    monkeypatch.delenv("ZARA_LLM_PROVIDER", raising=False)
    (tmp_path / "provider_selection.json").write_text("{not json")
    ollama = RecordingLLM("ollama", "llama3.2", 4096)
    manager = build_manager(SelectionConfig(tmp_path), {"ollama": ollama}, monkeypatch)
    assert manager.provider_selection() == ("ollama", "llama3.2")


def test_store_rejects_unknown_provider(tmp_path):
    store = ProviderSelectionStore(tmp_path / "provider_selection.json")
    with pytest.raises(ValueError):
        store.save("zai", "glm-4.6")
    assert store.load() is None


# ---------------------------------------------------------------------------
# RuntimeHost dispatch


class StubProviderBackend(RuntimeBackend):
    def __init__(self, *, selection_error: Optional[Exception] = None):
        self.selection_error = selection_error
        self.selected: list[tuple[str, Optional[str]]] = []

    def select_provider(self, provider, model=None):
        if self.selection_error is not None:
            raise self.selection_error
        self.selected.append((provider, model))
        return provider, model

    def provider_catalog(self):
        return (
            (ProviderCatalogEntry(id="ollama", requires_key=False, models=("llama3.2",)),),
            "ollama",
            "llama3.2",
        )


def build_host(backend):
    host = RuntimeHost(lambda: backend, publisher=lambda _event: None)
    host.start().result(timeout=5)
    return host


def stop_host(host):
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def test_host_select_provider_happy_path():
    backend = StubProviderBackend()
    host = build_host(backend)
    try:
        receipt = host.submit(SelectProvider(provider="ollama", model="qwen2.5")).result(timeout=5)
        assert isinstance(receipt, ProviderSelectionReceipt)
        assert receipt.applied is True
        assert (receipt.provider, receipt.model) == ("ollama", "qwen2.5")
        assert backend.selected == [("ollama", "qwen2.5")]
    finally:
        stop_host(host)


def test_host_provider_failure_receipt_is_actionable():
    backend = StubProviderBackend(
        selection_error=ProviderSelectionError("ANTHROPIC_API_KEY is not set")
    )
    host = build_host(backend)
    try:
        receipt = host.submit(SelectProvider(provider="anthropic")).result(timeout=5)
        assert isinstance(receipt, ProviderSelectionReceipt)
        assert receipt.applied is False
        assert "ANTHROPIC_API_KEY" in receipt.error
    finally:
        stop_host(host)


def test_host_unsupported_backend_receipt():
    host = build_host(RuntimeBackend())
    try:
        receipt = host.submit(SelectProvider(provider="ollama")).result(timeout=5)
        assert receipt.applied is False
        assert "provider selection is not available" in receipt.error
        catalog = host.submit(RequestProviderCatalog()).result(timeout=5)
        assert catalog.providers == ()
        assert "not available" in catalog.detail
    finally:
        stop_host(host)


def test_host_catalog_receipt():
    backend = StubProviderBackend()
    host = build_host(backend)
    try:
        receipt = host.submit(RequestProviderCatalog()).result(timeout=5)
        assert isinstance(receipt, ProviderCatalogReceipt)
        assert receipt.active_provider == "ollama"
        assert receipt.providers[0].id == "ollama"
    finally:
        stop_host(host)


def test_provider_wire_capabilities():
    from zara.security import Capability
    from zara.security_gateway import SecureZaraZmqGateway

    assert (
        SecureZaraZmqGateway._capability_for("provider.catalog")
        is Capability.SESSION_BASIC
    )
    assert (
        SecureZaraZmqGateway._capability_for("provider.select")
        is Capability.TOOL_APPROVE
    )


# ---------------------------------------------------------------------------
# ZARA/1 transport round trip


class ReceiptSupervisor:
    def __init__(self, receipts: dict[str, object]):
        self.state = ServerState.READY
        self.bus = bridge.RuntimeEventBus()
        self.receipts = receipts

    def submit(self, principal, command):
        receipt = self.receipts[type(command).__name__]
        future: concurrent.futures.Future = concurrent.futures.Future()
        future.set_result(receipt)
        return future

    def subscribe(self, principal, *, maxsize=0):
        return self.bus.subscribe(maxsize=maxsize)


def test_provider_wire_round_trip(zmq_context):
    import time

    from zara.protocol import decode_message, encode_message

    config = TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
        linger_ms=0,
        request_timeout=1.0,
        event_queue_size=16,
        pending_request_limit=8,
    )
    supervisor = ReceiptSupervisor(
        {
            "SelectProvider": ProviderSelectionReceipt(
                request_id="x", provider="openai", model="gpt-4o", applied=True
            ),
            "RequestProviderCatalog": ProviderCatalogReceipt(
                request_id="x",
                providers=(ProviderCatalogEntry(id="ollama", requires_key=False, models=("llama3.2",)),),
                active_provider="ollama",
                active_model="llama3.2",
            ),
        }
    )
    endpoint = f"inproc://provider-round-trip-{time.time_ns()}"
    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=zmq_context,
        config=config,
    )
    gateway.start().result(timeout=1.0)
    dealer = zmq_context.socket(zmq.DEALER)
    apply_socket_options(dealer, config, router=False)
    dealer.connect(endpoint)
    poller = zmq.Poller()
    poller.register(dealer, zmq.POLLIN)

    def receive(expected_type: str):
        assert dict(poller.poll(1500)).get(dealer) == zmq.POLLIN
        message = decode_message(dealer.recv_multipart()).message
        assert message.type == expected_type
        return message

    try:
        dealer.send_multipart(
            encode_message(
                ProtocolMessage(
                    type="hello", id="hello-1", timestamp_ns=1, payload_count=0,
                    body={"versions": [1]},
                )
            )
        )
        hello = receive("hello.ok")
        session_id = hello.session_id

        dealer.send_multipart(
            encode_message(
                ProtocolMessage(
                    type="provider.select",
                    id="sel-1",
                    session_id=session_id,
                    timestamp_ns=2,
                    payload_count=0,
                    body={"provider": "openai", "model": "gpt-4o"},
                )
            )
        )
        selected = receive("provider.selected")
        assert selected.reply_to == "sel-1"
        assert selected.body == {
            "provider": "openai",
            "model": "gpt-4o",
            "applied": True,
            "error": "",
        }

        dealer.send_multipart(
            encode_message(
                ProtocolMessage(
                    type="provider.catalog",
                    id="cat-1",
                    session_id=session_id,
                    timestamp_ns=3,
                    payload_count=0,
                )
            )
        )
        catalog = receive("provider.catalog.completed")
        assert catalog.reply_to == "cat-1"
        assert catalog.body["active"] == {"provider": "ollama", "model": "llama3.2"}
        assert catalog.body["providers"][0]["id"] == "ollama"
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)
