from __future__ import annotations

import asyncio
import json

import pytest
from langchain_core.messages import AIMessage, HumanMessage

from t.test_task_turn_context import CapturingLLM, build_manager
from zara.agent import AgentManager
from zara.agent.context import (
    ContextCompactionPolicy,
    ContextConfig,
    ContextError,
    ContextManager,
    ContextUsage,
    ContextUsageSnapshot,
)
from zara.config import ConfigError, ZaraConfig
from zara.runtime.backend import (
    LangGraphRuntimeBackend,
    RuntimeTurnResult,
    UnsupportedRuntimeCommand,
    create_runtime_backend,
)


class FakeBackendConfig:
    def __init__(self, backend: str = "langgraph") -> None:
        self.backend = backend

    def get(self, section: str, key: str, default=None):
        if section == "agent" and key == "backend":
            return self.backend
        return default


def _manager_with_history(monkeypatch, llm, groups: int = 12):
    monkeypatch.setattr(AgentManager, "_create_llm_client", lambda *args: llm)
    manager = build_manager(llm)
    manager._ensure_context_runtime()
    manager._context_conversation_id = "conv-1"
    manager.context_manager.replace_history(
        [HumanMessage(content=f"turn {index}") for index in range(groups)]
    )
    return manager


def _backend_for(manager) -> LangGraphRuntimeBackend:
    backend = LangGraphRuntimeBackend(lambda: manager)
    backend._manager = manager
    return backend


async def _drain_auto_compact(backend) -> None:
    for _ in range(200):
        task = backend._auto_compact_task
        if task is not None and task.done():
            return
        await asyncio.sleep(0)
    pytest.fail("auto-compaction task did not settle")


def _config_with(tmp_path, line: str) -> ZaraConfig:
    path = tmp_path / "config.toml"
    ZaraConfig(str(path))
    text = path.read_text()
    if line.startswith("auto_compact_threshold"):
        text = text.replace("auto_compact_threshold = 0.5", line, 1)
    else:
        text = text.replace("auto_compact = true", line, 1)
    path.write_text(text)
    return ZaraConfig(str(path))


def test_default_config_enables_auto_compaction_at_half_budget(tmp_path):
    config = ZaraConfig(str(tmp_path / "config.toml"))
    section = config.get_section("context")
    assert section["auto_compact"] is True
    assert section["auto_compact_threshold"] == 0.5


@pytest.mark.parametrize(
    "line,reason",
    [
        ('auto_compact = "yes"', "auto_compact"),
        ("auto_compact = 1", "auto_compact"),
        ("auto_compact_threshold = 0", "auto_compact_threshold"),
        ("auto_compact_threshold = 1.5", "auto_compact_threshold"),
        ("auto_compact_threshold = -0.2", "auto_compact_threshold"),
        ('auto_compact_threshold = "half"', "auto_compact_threshold"),
    ],
)
def test_config_rejects_invalid_auto_compaction_values(tmp_path, line, reason):
    with pytest.raises(ConfigError, match=reason):
        _config_with(tmp_path, line)


def test_config_accepts_threshold_boundary_of_one(tmp_path):
    config = _config_with(tmp_path, "auto_compact_threshold = 1")
    assert config.get_section("context")["auto_compact_threshold"] == 1


def test_context_usage_reports_history_tokens_against_effective_budget():
    manager = ContextManager(
        system_prompt="base",
        config=ContextConfig(max_tokens=900, summary_max_tokens=200, skill_max_tokens=200),
    )
    manager.replace_history([HumanMessage(content="hello"), AIMessage(content="hi")])
    usage = manager.context_usage()
    assert isinstance(usage, ContextUsage)
    assert usage.used_tokens == manager._count(manager.history)
    assert usage.budget_tokens == 900


def test_context_usage_prefers_the_model_window_budget():
    manager = ContextManager(
        system_prompt="base",
        config=ContextConfig(max_tokens=900, summary_max_tokens=200, skill_max_tokens=200),
        model_limit=lambda: 4000,
    )
    assert manager.context_usage().budget_tokens == 4000


def test_context_usage_snapshot_rejects_bad_values():
    with pytest.raises(ValueError):
        ContextUsageSnapshot(
            used_tokens=-1, budget_tokens=100, auto_compact=True,
            auto_compact_threshold=0.5, compaction_supported=True,
            active_conversation_id="conv-1",
        )
    with pytest.raises(ValueError):
        ContextUsageSnapshot(
            used_tokens=0, budget_tokens=100, auto_compact=True,
            auto_compact_threshold=1.5, compaction_supported=True,
            active_conversation_id="conv-1",
        )
    with pytest.raises(ValueError):
        ContextUsageSnapshot(
            used_tokens=0, budget_tokens=100, auto_compact=True,
            auto_compact_threshold=0.5, compaction_supported=True,
            active_conversation_id="conv " * 64,
        )


def test_compaction_policy_defaults_and_validation():
    policy = ContextCompactionPolicy()
    assert policy.enabled is True
    assert policy.threshold == 0.5
    with pytest.raises(ValueError):
        ContextCompactionPolicy(enabled="yes")
    with pytest.raises(ValueError):
        ContextCompactionPolicy(threshold=0)
    with pytest.raises(ValueError):
        ContextCompactionPolicy(threshold=1.5)
    with pytest.raises(ValueError):
        ContextCompactionPolicy(threshold=True)
    with pytest.raises(ValueError):
        ContextCompactionPolicy(enabled=True, threshold=0.5).set_enabled("no")


def test_compaction_policy_toggle_persists_and_reloads(tmp_path):
    store = tmp_path / "context_compaction.json"
    policy = ContextCompactionPolicy(store_path=store)
    policy.set_enabled(False)
    assert policy.enabled is False
    document = json.loads(store.read_text())
    assert document["version"] == 1
    assert document["auto_compact"] is False
    assert ContextCompactionPolicy(store_path=store).enabled is False
    policy.set_enabled(True)
    assert ContextCompactionPolicy(store_path=store).enabled is True


def test_compaction_policy_survives_a_broken_store(tmp_path):
    store = tmp_path / "context_compaction.json"
    store.write_text("not json {")
    policy = ContextCompactionPolicy(store_path=store)
    assert policy.enabled is True
    policy.set_enabled(False)
    assert policy.enabled is False


def test_agent_context_usage_snapshot_carries_policy_and_conversation(monkeypatch):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=0)
    snapshot = manager.context_usage()
    assert isinstance(snapshot, ContextUsageSnapshot)
    assert snapshot.auto_compact is True
    assert snapshot.auto_compact_threshold == 0.5
    assert snapshot.compaction_supported is True
    assert snapshot.budget_tokens == manager.context_manager.effective_max_tokens
    assert snapshot.used_tokens == manager.context_manager._count(
        manager.context_manager.history
    )
    assert snapshot.active_conversation_id == "conv-1"
    manager.context_compaction_policy.set_enabled(False)
    assert manager.context_usage().auto_compact is False


def test_manual_compact_targets_active_context_and_reports_counts(monkeypatch):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=12)
    result = asyncio.run(manager.compact_context())
    assert result.changed is True
    assert result.reason == "manual"
    assert result.after_tokens < result.before_tokens
    assert manager.context_manager.audit.reason == "manual"


def test_manual_compact_rejects_a_foreign_conversation(monkeypatch):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=2)
    with pytest.raises(ContextError, match="not the active context"):
        asyncio.run(manager.compact_context("conv-other"))


@pytest.mark.asyncio
async def test_commit_turn_result_auto_compacts_above_threshold(monkeypatch, tmp_path):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=12)
    policy = manager.context_compaction_policy
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=True, threshold=0.01, store_path=tmp_path / "compaction-store.json"
    )
    backend = _backend_for(manager)
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-1"
    )
    await _drain_auto_compact(backend)
    assert any(
        "Summarize conversation data" in str(message[0].content)
        for message in llm.calls
    )
    assert manager.context_manager.audit.reason == "auto"
    usage = manager.context_usage()
    assert usage.used_tokens < usage.budget_tokens


@pytest.mark.asyncio
async def test_commit_turn_result_skips_auto_compaction_below_threshold(monkeypatch):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=2)
    backend = _backend_for(manager)
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-1"
    )
    await asyncio.sleep(0)
    assert llm.calls == []
    assert manager.context_manager.audit.reason == "build"


@pytest.mark.asyncio
async def test_commit_turn_result_skips_auto_compaction_when_disabled(monkeypatch, tmp_path):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=12)
    policy = manager.context_compaction_policy
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=False, threshold=0.01, store_path=tmp_path / "compaction-store.json"
    )
    backend = _backend_for(manager)
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-1"
    )
    await asyncio.sleep(0)
    assert llm.calls == []


@pytest.mark.asyncio
async def test_auto_compaction_failure_never_breaks_the_completed_turn(monkeypatch, tmp_path):
    llm = CapturingLLM()

    manager = _manager_with_history(monkeypatch, llm, groups=12)
    policy = manager.context_compaction_policy
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=True, threshold=0.01, store_path=tmp_path / "compaction-store.json"
    )

    async def broken_summarize(messages, max_tokens):
        raise ContextError("summarizer exploded")

    manager.context_manager._summarizer = broken_summarize
    backend = _backend_for(manager)
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-1"
    )
    await _drain_auto_compact(backend)
    assert manager.context_manager.audit.reason != "auto"
    assert manager.context_manager.history


@pytest.mark.asyncio
async def test_auto_compaction_loses_the_busy_race_and_skips(monkeypatch, tmp_path):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=12)
    policy = manager.context_compaction_policy
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=True, threshold=0.01, store_path=tmp_path / "compaction-store.json"
    )
    backend = _backend_for(manager)
    lease = manager.context_manager.begin_turn("active-turn")
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-1"
    )
    await _drain_auto_compact(backend)
    assert llm.calls == []
    manager.context_manager._require_active(lease)


@pytest.mark.asyncio
async def test_auto_compaction_skips_a_foreign_conversation(monkeypatch, tmp_path):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=12)
    policy = manager.context_compaction_policy
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=True, threshold=0.01, store_path=tmp_path / "compaction-store.json"
    )
    backend = _backend_for(manager)
    backend.commit_turn_result(
        RuntimeTurnResult(response="ok"), turn_id="t1", conversation_id="conv-other"
    )
    await asyncio.sleep(0)
    assert llm.calls == []


def test_langgraph_backend_exposes_usage_toggle_and_compaction(monkeypatch, tmp_path):
    llm = CapturingLLM()
    manager = _manager_with_history(monkeypatch, llm, groups=2)
    manager.context_compaction_policy = ContextCompactionPolicy(
        enabled=True,
        threshold=0.5,
        store_path=tmp_path / "compaction-store.json",
    )
    backend = _backend_for(manager)
    snapshot = backend.context_usage()
    assert snapshot.compaction_supported is True
    assert snapshot.active_conversation_id == "conv-1"
    assert snapshot.auto_compact is True
    backend.set_context_auto_compact(False)
    assert backend.context_usage().auto_compact is False
    result = asyncio.run(backend.compact_context(None))
    assert result[0] is False
    assert result[1] == result[2]


def test_non_langgraph_backends_report_unsupported_compaction():
    backend = create_runtime_backend(FakeBackendConfig("prolog_rlm"))
    snapshot = backend.context_usage()
    assert snapshot.compaction_supported is False
    assert snapshot.used_tokens == 0
    assert snapshot.budget_tokens == 0
    assert snapshot.auto_compact is False
    with pytest.raises(UnsupportedRuntimeCommand):
        asyncio.run(backend.compact_context(None))
    with pytest.raises(UnsupportedRuntimeCommand):
        backend.set_context_auto_compact(False)
    with pytest.raises(UnsupportedRuntimeCommand):
        asyncio.run(backend.compact_context("conv-1"))
