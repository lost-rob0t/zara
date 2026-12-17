"""The /goal command (#650): per-conversation goals, turn-context injection,
and the diagnosed early-stop regression (missing continuation prompts after
tool results)."""

from __future__ import annotations

from pathlib import Path
from types import SimpleNamespace

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage, ToolMessage

import zara.agent as agent_module
from zara.agent import AgentManager
from zara.agent.context import ContextConfig, ContextManager
from zara.agent.conversation import ConversationManager
from zara.agent.graph import run_conversation_loop
from zara.agent.prompting import goal_context_text, reply_format_guidance
from zara.prolog_engine import PrologEngine
from zara.slash_commands import SlashCommandService

REPO_ROOT = Path(__file__).resolve().parent.parent
MAIN_PL = REPO_ROOT / "main.pl"


@pytest.fixture(scope="module")
def isolated_goal_config(tmp_path_factory):
    config_home = tmp_path_factory.mktemp("goal-config")
    config_dir = config_home / "zarathushtra"
    config_dir.mkdir(parents=True, exist_ok=True)
    config_dir.joinpath("config.pl").write_text("", encoding="utf-8")
    import os

    old = os.environ.get("XDG_CONFIG_HOME")
    os.environ["XDG_CONFIG_HOME"] = str(config_home)
    yield config_home
    if old is None:
        os.environ.pop("XDG_CONFIG_HOME", None)
    else:
        os.environ["XDG_CONFIG_HOME"] = old


@pytest.fixture(scope="module")
def engine(isolated_goal_config) -> PrologEngine:
    engine = PrologEngine(MAIN_PL)
    engine.query_once("config_loader:reload_user_config")
    return engine


def run_goal_swipl(goal: str, config_home) -> None:
    """One swipl process, one engine: pyswip owns a single embedded runtime,
    so cross-process persistence evidence uses real subprocesses."""

    script = Path(config_home) / "restart_probe.pl"
    script.write_text(
        f":- use_module('{REPO_ROOT}/modules/goal_store').\n"
        f":- initialization(({goal}) -> halt(0) ; halt(1)).\n",
        encoding="utf-8",
    )
    import os
    import subprocess

    env = dict(os.environ)
    env["XDG_CONFIG_HOME"] = str(config_home)
    subprocess.run(
        ["swipl", "-q", "-s", str(script)],
        check=True,
        env=env,
        timeout=60,
    )


# -- Prolog goal store ---------------------------------------------------


def test_goal_set_and_read_back(engine):
    assert engine.query_once('goal_store:set_conversation_goal("conv-g1", "ship the batch")') is not None
    result = engine.query_once('goal_store:active_goal("conv-g1", Text)')
    assert result is not None
    assert str(result.get("Text")) == "ship the batch"


def test_goal_clear_resets(engine):
    engine.query_once('goal_store:set_conversation_goal("conv-g2", "temporary")')
    assert engine.query_once('goal_store:clear_conversation_goal("conv-g2")') is not None
    assert engine.query_once('goal_store:active_goal("conv-g2", Text)') is None


def test_goal_is_scoped_per_conversation(engine):
    engine.query_once('goal_store:set_conversation_goal("conv-a", "goal a")')
    engine.query_once('goal_store:set_conversation_goal("conv-b", "goal b")')
    assert str(engine.query_once('goal_store:active_goal("conv-a", T)').get("T")) == "goal a"
    assert str(engine.query_once('goal_store:active_goal("conv-b", T)').get("T")) == "goal b"


def test_goal_persists_across_engine_restart(isolated_goal_config):
    run_goal_swipl(
        'goal_store:set_conversation_goal("conv-restart", "survive restarts")',
        isolated_goal_config,
    )
    second = Path(isolated_goal_config) / "read_probe.pl"
    second.write_text(
        f":- use_module('{REPO_ROOT}/modules/goal_store').\n"
        ":- initialization(\n"
        "    (   goal_store:active_goal(\"conv-restart\", Text),\n"
        "        atom_string(Text, \"survive restarts\")\n"
        "    ->  halt(0)\n"
        "    ;   halt(1))).\n",
        encoding="utf-8",
    )
    import os
    import subprocess

    env = dict(os.environ)
    env["XDG_CONFIG_HOME"] = str(isolated_goal_config)
    subprocess.run(
        ["swipl", "-q", "-s", str(second)],
        check=True,
        env=env,
        timeout=60,
    )


def test_goal_rides_the_slash_registry(engine):
    service = SlashCommandService(engine)
    decision = service.resolve("/goal write the report")
    assert decision.kind == "builtin"
    assert decision.text == "goal"
    assert decision.detail == "write the report"

    cleared = service.resolve("/goal clear")
    assert cleared.kind == "builtin"
    assert cleared.detail == "clear"


# -- Turn-context injection ---------------------------------------------


class _Config:
    def get_section(self, name):
        if name == "agent":
            return {"max_steps": 3}
        return {}

    def get_agent_system_prompt(self):
        return "canonical"


class _GoalEngine:
    """Engine double answering goal lookups without a real Prolog runtime."""

    def __init__(self, goal: str | None, fail: bool = False) -> None:
        self.goal = goal
        self.fail = fail
        self.queries: list[str] = []

    def query_once(self, goal_text):
        self.queries.append(goal_text)
        if self.fail:
            raise RuntimeError("engine unavailable")
        if "goal_store:active_goal" in goal_text:
            if not self.goal:
                return None
            return {"Text": self.goal}
        return None


def make_manager(engine) -> AgentManager:
    manager = AgentManager.__new__(AgentManager)
    manager.config = _Config()
    manager.llm_client = object()
    manager.tool_registry = SimpleNamespace(
        prepare_async=None, dynamic_system_context=None, to_langchain_tools=lambda: []
    )
    manager.memory_manager = None
    manager.memory_context_limit = 1200
    manager.memory_top_k = 5
    manager.skill_registry = None
    manager.principal = None
    manager.prolog_engine = engine
    manager.context_manager = ContextManager(
        system_prompt="canonical",
        config=ContextConfig(max_tokens=200, summary_max_tokens=20, skill_max_tokens=20),
        token_counter=lambda messages: len(messages),
    )
    manager.conversation_manager = ConversationManager(
        history_provider=lambda: manager.context_manager.history,
        history_clear=manager.context_manager.clear,
    )
    manager.approval_controller = SimpleNamespace(publisher=None)
    return manager


@pytest.mark.asyncio
async def test_goal_is_injected_into_turn_context(monkeypatch):
    manager = make_manager(_GoalEngine("finish the operator batch"))
    captured: list[dict] = []

    async def fake_loop(llm_client, tool_registry, state, **_kwargs):
        captured.append(dict(state))
        return {
            "messages": list(state["messages"]) + [AIMessage(content="done")],
            "response": "done",
            "tool_results": [],
        }

    monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)

    await manager.process_async(
        "keep going",
        conversation_id="conv-inject",
    )

    state = captured[0]
    assert state.get("goal") == "finish the operator batch"
    transients = state["_zara_context_transients"]
    goal_transients = [item for item in transients if item.kind == "goal"]
    assert goal_transients, "an active goal must enter the turn context"
    assert "finish the operator batch" in goal_transients[0].text
    assert "blocker" in goal_transients[0].text.lower()


@pytest.mark.asyncio
async def test_no_goal_means_no_goal_transient(monkeypatch):
    manager = make_manager(_GoalEngine(None))
    captured: list[dict] = []

    async def fake_loop(llm_client, tool_registry, state, **_kwargs):
        captured.append(dict(state))
        return {
            "messages": list(state["messages"]),
            "response": "done",
            "tool_results": [],
        }

    monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)

    await manager.process_async("hello", conversation_id="conv-inject-none")

    state = captured[0]
    assert state.get("goal", "") in ("", None)
    assert all(item.kind != "goal" for item in state["_zara_context_transients"])


@pytest.mark.asyncio
async def test_goal_lookup_failure_never_breaks_the_turn(monkeypatch):
    manager = make_manager(_GoalEngine("goal", fail=True))
    captured: list[dict] = []

    async def fake_loop(llm_client, tool_registry, state, **_kwargs):
        captured.append(dict(state))
        return {
            "messages": list(state["messages"]),
            "response": "done",
            "tool_results": [],
        }

    monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)

    result = await manager.process_async("hello", conversation_id="conv-fail")
    assert result["response"] == "done"
    state = captured[0]
    assert state.get("goal", "") in ("", None)


def test_goal_context_text_carries_iteration_policy():
    text = goal_context_text("write the release notes")
    assert "write the release notes" in text
    assert "goal" in text.lower()
    assert "blocker" in text.lower()


# -- Early-stop regression: continuation prompts after tool results -----


class _ContinuationCaptureRegistry:
    def to_langchain_tools(self):
        from langchain_core.tools import tool as lc_tool

        @lc_tool
        def probe() -> str:
            """Intermediate progress."""

            return "probe result"

        return [probe]

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return None


class _LegCapturingLLM:
    """First leg wants a tool, second leg answers; captures each leg's view."""

    def __init__(self) -> None:
        self.seen_legs: list[list] = []

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        self.seen_legs.append(list(messages))
        if any(isinstance(message, ToolMessage) for message in messages):
            return AIMessage(content="The goal is met: everything is done.")
        return AIMessage(
            content="",
            tool_calls=[{"id": "call-1", "name": "probe", "args": {}}],
        )


def base_state(goal=None):
    state = {
        "messages": [
            SystemMessage(content="canonical", id="context:base"),
            HumanMessage(content="work toward the goal"),
        ],
        "step_count": 0,
        "max_steps": 5,
        "turn_id": "turn-goal",
        "conversation_id": "conv-goal",
    }
    if goal is not None:
        state["goal"] = goal
    return state


@pytest.mark.asyncio
async def test_goal_continuation_prompt_follows_tool_results():
    llm = _LegCapturingLLM()

    await run_conversation_loop(
        llm,
        _ContinuationCaptureRegistry(),
        base_state(goal="finish the operator batch"),
    )

    assert len(llm.seen_legs) == 2
    first_leg, second_leg = llm.seen_legs
    assert not any(
        getattr(message, "id", "") == "zara-goal-continuation" for message in first_leg
    )
    # The continuation rides the LEADING system message (providers reject
    # system messages at index > 0); the marker attribute keeps it visible.
    leading = second_leg[0]
    assert isinstance(leading, SystemMessage)
    assert "finish the operator batch" in str(leading.content)
    assert leading.additional_kwargs.get("zara_goal_continuation") is True
    assert not any(
        isinstance(message, SystemMessage) for message in second_leg[1:]
    )


@pytest.mark.asyncio
async def test_without_goal_no_continuation_prompt_is_injected():
    llm = _LegCapturingLLM()

    await run_conversation_loop(
        llm,
        _ContinuationCaptureRegistry(),
        base_state(goal=None),
    )

    assert len(llm.seen_legs) == 2
    for leg in llm.seen_legs:
        assert not any(
            getattr(message, "id", "") == "zara-goal-continuation" for message in leg
        )


@pytest.mark.asyncio
async def test_continuation_prompt_is_view_only_and_never_committed():
    llm = _LegCapturingLLM()

    result = await run_conversation_loop(
        llm,
        _ContinuationCaptureRegistry(),
        base_state(goal="finish the operator batch"),
    )

    assert all(
        getattr(message, "id", "") != "zara-goal-continuation"
        for message in result.get("messages", [])
    )


@pytest.mark.asyncio
async def test_goal_continuation_is_provider_portable():
    """The post-tool leg must survive real provider message validation.

    langchain-anthropic rejects any SystemMessage that is not the leading
    message, so a continuation appended after tool results would kill every
    goal-pinned tool leg on anthropic. The continuation must ride the
    leading system message instead.
    """

    from langchain_anthropic.chat_models import _format_messages

    llm = _LegCapturingLLM()

    await run_conversation_loop(
        llm,
        _ContinuationCaptureRegistry(),
        base_state(goal="finish the operator batch"),
    )

    assert len(llm.seen_legs) == 2
    second_leg = llm.seen_legs[1]
    trailing_systems = [
        message
        for message in second_leg[1:]
        if isinstance(message, SystemMessage)
    ]
    assert not trailing_systems, (
        "no injected SystemMessage may appear at index > 0"
    )
    leading = second_leg[0]
    assert isinstance(leading, SystemMessage)
    assert "finish the operator batch" in str(leading.content)
    assert "canonical" in str(leading.content), (
        "the original system prompt content must survive the merge"
    )
    try:
        _format_messages(second_leg)
    except Exception as error:  # noqa: BLE001 - the assertion IS the check
        raise AssertionError(
            f"post-tool leg rejected by provider message validation: {error}"
        ) from error


@pytest.mark.asyncio
async def test_goal_continuation_view_only_with_merged_carrier():
    llm = _LegCapturingLLM()

    result = await run_conversation_loop(
        llm,
        _ContinuationCaptureRegistry(),
        base_state(goal="finish the operator batch"),
    )

    for message in result.get("messages", []):
        if isinstance(message, SystemMessage):
            assert "finish the operator batch" not in str(message.content)
        assert not getattr(message, "additional_kwargs", {}).get(
            "zara_goal_continuation"
        )


def test_org_guidance_is_available_for_prompt_checks():
    assert "Org" in reply_format_guidance("org")
