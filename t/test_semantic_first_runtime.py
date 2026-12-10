"""Semantic-first daemon routing regressions for issues #160 and #460."""

from __future__ import annotations

from dataclasses import dataclass

import pytest

from zara.runtime.backend import (
    SYMBOLIC_COMMAND_REFUSED,
    SYMBOLIC_COMMAND_UNAVAILABLE,
    LangGraphRuntimeBackend,
)
from zara.runtime.intent_router import RouteDecision


class FakeConversationManager:
    def __init__(self) -> None:
        self.in_conversation = False
        self.conversation_history = []

    def enter_conversation(self) -> None:
        self.in_conversation = True

    def exit_conversation(self) -> None:
        self.in_conversation = False

    def update_activity(self) -> None:
        pass


class FakeManager:
    def __init__(self) -> None:
        self.conversation_manager = FakeConversationManager()
        self.memory_manager = None
        self.process_calls: list[str] = []

    async def process_async(self, text: str, **kwargs):
        self.process_calls.append(text)
        return {"response": "model response", "tool_results": []}

    async def shutdown_async(self) -> None:
        pass


@dataclass
class FakeRouter:
    decision: RouteDecision
    calls: list[str]

    async def route(self, text: str, **kwargs):
        self.calls.append(text)
        return self.decision


@pytest.mark.asyncio
async def test_routerless_agent_runtime_preserves_tool_capable_turns():
    manager = FakeManager()
    backend = LangGraphRuntimeBackend(lambda: manager, router=None)
    await backend.start()

    result = await backend.submit_turn(
        "run protected effect",
        turn_id="turn-1",
    )

    assert result.response == "model response"
    assert manager.process_calls == ["run protected effect"]


@pytest.mark.asyncio
async def test_symbolic_mode_refuses_llm_fallback_after_deterministic_failure():
    manager = FakeManager()
    router = FakeRouter(RouteDecision("delegate"), [])
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=router,
        semantic_first=True,
        fail_closed=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "set a timer for 2 hours",
        turn_id="turn-2",
    )

    assert result.response == SYMBOLIC_COMMAND_REFUSED
    assert result.metadata["route"] == "deterministic_failed"
    assert router.calls == ["set a timer for 2 hours"]
    assert manager.process_calls == []


@pytest.mark.asyncio
async def test_failed_deterministic_command_falls_back_to_llm_in_normal_mode():
    manager = FakeManager()
    router = FakeRouter(RouteDecision("delegate"), [])
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=router,
        semantic_first=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "set a timer for 2 hours",
        turn_id="turn-2",
    )

    assert result.response == "model response"
    assert router.calls == ["set a timer for 2 hours"]
    assert manager.process_calls == ["set a timer for 2 hours"]


@pytest.mark.asyncio
async def test_misrouted_informational_question_reaches_the_llm():
    manager = FakeManager()
    router = FakeRouter(RouteDecision("delegate"), [])
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=router,
        semantic_first=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "Show off your filetools, tell me about ~/starintel",
        turn_id="turn-460",
    )

    assert result.response == "model response"
    assert manager.process_calls == [
        "Show off your filetools, tell me about ~/starintel"
    ]


@pytest.mark.asyncio
async def test_routerless_command_falls_back_to_llm_in_normal_mode():
    manager = FakeManager()
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=None,
        semantic_first=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "open firefox",
        turn_id="turn-5",
    )

    assert result.response == "model response"
    assert manager.process_calls == ["open firefox"]


@pytest.mark.asyncio
async def test_symbolic_mode_unavailable_refusal():
    manager = FakeManager()
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=None,
        semantic_first=True,
        fail_closed=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "open firefox",
        turn_id="turn-6",
    )

    assert result.response == SYMBOLIC_COMMAND_UNAVAILABLE
    assert result.metadata["route"] == "deterministic_unavailable"
    assert manager.process_calls == []


def test_symbolic_refusals_are_plain_and_actionable():
    for refusal in (SYMBOLIC_COMMAND_REFUSED, SYMBOLIC_COMMAND_UNAVAILABLE):
        lowered = refusal.lower()
        assert "symbolic mode" in lowered
        assert "standard" in lowered
        for plumbing in ("deterministic", "llm", "router", "semantic"):
            assert plumbing not in lowered


@pytest.mark.asyncio
async def test_successful_timer_route_returns_without_llm():
    manager = FakeManager()
    router = FakeRouter(
        RouteDecision("respond", "Executed: timer [7200, '']"),
        [],
    )
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=router,
        semantic_first=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "set a timer for 2 hours",
        turn_id="turn-3",
    )

    assert result.response == "Executed: timer [7200, '']"
    assert router.calls == ["set a timer for 2 hours"]
    assert manager.process_calls == []


@pytest.mark.asyncio
async def test_conversational_text_still_uses_llm_fallback():
    manager = FakeManager()
    router = FakeRouter(RouteDecision("delegate"), [])
    backend = LangGraphRuntimeBackend(
        lambda: manager,
        router=router,
        semantic_first=True,
    )
    await backend.start()

    result = await backend.submit_turn(
        "what do you think about symbolic memory",
        turn_id="turn-4",
    )

    assert result.response == "model response"
    assert router.calls == ["what do you think about symbolic memory"]
    assert manager.process_calls == ["what do you think about symbolic memory"]


def _daemon_policy_host(tmp_path, policy_line):
    from zara.config import ZaraConfig
    from zara.principals import PrincipalContext
    from zara.runtime.bridge import RuntimeEventBus
    from zara.server_core import RuntimeSupervisor

    config_file = tmp_path / "config.toml"
    config_file.write_text(f'[agent]\nbackend = "langgraph"\n{policy_line}\n')

    class Prolog:
        def get_wake_words(self):
            return []

        def query_all(self, query, *args, **kwargs):
            return []

    supervisor = RuntimeSupervisor(
        config=ZaraConfig(str(config_file)),
        prolog_factory=lambda _: Prolog(),
    )
    host = supervisor._build_default_host(
        PrincipalContext("user:alice"), RuntimeEventBus()
    )
    return host._backend_factory()


def test_daemon_wires_symbolic_policy_into_command_refusal(tmp_path):
    symbolic = _daemon_policy_host(
        tmp_path, '[conversation]\nexecution_policy = "pure_symbolic"'
    )
    assert symbolic._delegate._fail_closed is True

    standard = _daemon_policy_host(tmp_path, "")
    assert standard._delegate._fail_closed is False
