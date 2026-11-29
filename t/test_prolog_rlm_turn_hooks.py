from __future__ import annotations

import pytest

from zara.runtime.prolog_rlm_backend import (
    PrologRLMRuntimeBackend,
    RuntimeTurnHookContext,
    runtime_turn_hooks,
    unregister_runtime_turn_hook,
)


class FakeTool:
    def __init__(self, name: str) -> None:
        self.name = name
        self.description = "test tool"
        self.args = {"value": {"type": "integer"}}


class FakeToolRegistry:
    def __init__(self) -> None:
        self._tools = {"double": FakeTool("double")}
        self.calls = []

    def list_tools(self):
        return list(self._tools)

    def get_tool(self, name):
        return self._tools.get(name)

    def requires_approval(self, name):
        return False

    def execute_tool(self, name, **kwargs):
        self.calls.append((name, kwargs))
        return str(int(kwargs["value"]) * 2)

    def register_tools(self, tools):
        for tool in tools:
            self._tools[tool.name] = tool

    def unregister_tools(self, names):
        for name in names:
            self._tools.pop(name, None)

    async def prepare_async(self):
        return None

    async def shutdown_async(self):
        return None


class FakeMemory:
    def __init__(self) -> None:
        self.messages = []

    def start_session(self):
        return "session-1"

    def add_message(self, session_id, role, text):
        self.messages.append((session_id, role, text))

    def retrieve(self, _query, k=5):
        return []

    def summarise_session(self, _session_id):
        return None


class FakeRouter:
    def __init__(self, action: str, response: str = "routed reply") -> None:
        self.action = action
        self.response = response

    async def route(self, text, *, state, latency_trace=None, conversation_id=None):
        return type(
            "Decision",
            (),
            {"action": self.action, "response": self.response},
        )()


class FakeConfig:
    def __init__(self, *, max_steps: int = 4, router=None) -> None:
        self._max_steps = max_steps
        self._router = router

    def get(self, section: str, key: str, default=None):
        return default

    def get_section(self, section: str):
        if section == "agent":
            return {"max_steps": self._max_steps, "conversation_timeout": 60}
        if section == "prolog_rlm":
            return {}
        if section == "memory":
            return {"enabled": False, "top_k": 5, "max_chars": 1200}
        if section == "tool_approval":
            return {"required_tools": [], "timeout_seconds": 5.0, "max_pending": 4}
        return {}

    def get_module_search_paths(self):
        return []

    def get_agent_system_prompt(self):
        return "Test Zara system prompt"


class ScriptedRunner:
    def __init__(self, actions) -> None:
        self.actions = list(actions)
        self.calls = []
        self.stopped = False

    async def run(self, *, prompt, context, turn_id):
        self.calls.append((prompt, context, turn_id))
        return self.actions.pop(0)

    async def cancel(self, turn_id):
        return None

    async def stop(self):
        self.stopped = True


@pytest.fixture(autouse=True)
def clean_registry():
    runtime_turn_hooks.clear()
    yield
    runtime_turn_hooks.clear()


@pytest.mark.asyncio
async def test_agent_turn_fires_all_four_stages_in_order() -> None:
    stages = []

    def hook(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        stages.append(context.stage)
        return None

    for stage in (
        "before_turn",
        "on_prompt_complete",
        "after_completion",
        "on_turn_finish",
    ):
        runtime_turn_hooks.register(stage, "recorder", hook)

    runner = ScriptedRunner([{"type": "final", "text": "hello"}])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    result = await backend.submit_turn("hi", turn_id="turn-1", conversation_id="conv-1")

    assert result.response == "hello"
    assert stages == [
        "before_turn",
        "on_prompt_complete",
        "after_completion",
        "on_turn_finish",
    ]


@pytest.mark.asyncio
async def test_before_turn_hook_rewrites_request_text() -> None:
    def rewrite(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        if context.stage == "before_turn":
            return context.with_updates(text="rewritten request")
        return None

    for stage in ("before_turn", "on_prompt_complete", "after_completion", "on_turn_finish"):
        runtime_turn_hooks.register(stage, "rewrite", rewrite)

    runner = ScriptedRunner([{"type": "final", "text": "ok"}])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    await backend.submit_turn("original", turn_id="turn-2")

    planner_context = runner.calls[0][1]
    assert planner_context["user_input"] == "rewritten request"


@pytest.mark.asyncio
async def test_prompt_and_completion_hooks_rewrite_response() -> None:
    seen = []

    def rewrite(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        seen.append((context.stage, context.response))
        if context.stage == "on_prompt_complete":
            return context.with_updates(response="cleaned response")
        return None

    for stage in ("before_turn", "on_prompt_complete", "after_completion", "on_turn_finish"):
        runtime_turn_hooks.register(stage, "rewrite", rewrite)

    runner = ScriptedRunner([{"type": "final", "text": "  raw model text  "}])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    result = await backend.submit_turn("hi", turn_id="turn-3", conversation_id="conv-3")

    assert result.response == "cleaned response"
    assert ("on_prompt_complete", "raw model text") in seen
    assert ("after_completion", "cleaned response") in seen
    assert seen[-1] == ("on_turn_finish", "cleaned response")


@pytest.mark.asyncio
async def test_routed_reply_skips_planner_hooks_but_finishes_turn() -> None:
    stages = []

    def hook(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        stages.append(context.stage)
        return None

    for stage in ("before_turn", "on_prompt_complete", "after_completion", "on_turn_finish"):
        runtime_turn_hooks.register(stage, "recorder", hook)

    runner = ScriptedRunner([])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        router=FakeRouter("greeting"),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    result = await backend.submit_turn("hey", turn_id="turn-4")

    assert result.response == "routed reply"
    assert runner.calls == []
    assert stages == ["before_turn", "on_turn_finish"]


@pytest.mark.asyncio
async def test_finish_hook_sees_steps_and_metadata_but_cannot_rewrite() -> None:
    def rewrite(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        if context.stage == "on_turn_finish":
            finish_seen.append(context)
            return context.with_updates(response="hijacked")
        return None

    finish_seen = []
    for stage in ("before_turn", "on_prompt_complete", "after_completion", "on_turn_finish"):
        runtime_turn_hooks.register(stage, "rewrite", rewrite)

    runner = ScriptedRunner([{"type": "final", "text": "final text"}])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    result = await backend.submit_turn("hi", turn_id="turn-5")

    assert finish_seen[0].steps == 1
    assert finish_seen[0].turn_id == "turn-5"
    assert result.response == "final text"


@pytest.mark.asyncio
async def test_hook_exception_fails_the_turn_loudly() -> None:
    def broken(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        raise ValueError("hook exploded")

    runtime_turn_hooks.register("before_turn", "broken", broken)
    runner = ScriptedRunner([{"type": "final", "text": "never"}])
    backend = PrologRLMRuntimeBackend(
        FakeConfig(),
        runner=runner,
        tool_registry=FakeToolRegistry(),
        memory_manager=FakeMemory(),
    )
    await backend.start()
    with pytest.raises(ValueError, match="hook exploded"):
        await backend.submit_turn("hi", turn_id="turn-6")
    assert runner.calls == []


def test_registry_rejects_unknown_stage_and_stage_changes() -> None:
    with pytest.raises(ValueError, match="unknown"):
        runtime_turn_hooks.register("not_a_stage", "x", lambda ctx: None)

    def mutate_stage(context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        return context.with_updates(stage="after_completion")

    runtime_turn_hooks.register("before_turn", "mutator", mutate_stage)
    with pytest.raises(ValueError, match="stage"):
        runtime_turn_hooks.run(
            RuntimeTurnHookContext(stage="before_turn", turn_id="t")
        )


def test_hooks_run_in_priority_order_and_unregister_works() -> None:
    order = []

    runtime_turn_hooks.register("before_turn", "late", lambda ctx: order.append("late") or None, priority=200)
    runtime_turn_hooks.register("before_turn", "early", lambda ctx: order.append("early") or None, priority=50)

    runtime_turn_hooks.run(RuntimeTurnHookContext(stage="before_turn", turn_id="t"))
    assert order == ["early", "late"]

    assert unregister_runtime_turn_hook("before_turn", "early") is True
    assert unregister_runtime_turn_hook("before_turn", "early") is False
    order.clear()
    runtime_turn_hooks.run(RuntimeTurnHookContext(stage="before_turn", turn_id="t"))
    assert order == ["late"]
