"""Model-derived context budget.

Regression gate for the live desktop outage behind issue #529: the context
budget was pinned to the static 32000 default, disconnected from the running
model's real context window, so turns assembled against a window the model
did not have (or starved a model with a huge window). The budget now derives
from the already-built chat model's profile (``max_input_tokens``) unless
``[context].max_tokens`` is explicitly configured; every budget check inside
ContextManager flows through one effective-budget accessor.
"""

from __future__ import annotations

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage, ToolMessage

from zara.agent import AgentManager
from zara.agent.context import (
    ContextBudgetError,
    ContextConfig,
    ContextManager,
    SummaryWork,
    check_provider_context,
    provider_context_scope,
    trim_provider_context,
)


def _char_counter(messages):
    return sum(len(str(message.content)) for message in messages)


def _manager(*, max_tokens=32000, model_limit=None):
    return ContextManager(
        system_prompt="base",
        config=ContextConfig(
            strategy="truncate",
            max_tokens=max_tokens,
            preserve_recent_turns=1,
            summary_max_tokens=10,
            skill_max_tokens=20,
        ),
        token_counter=_char_counter,
        model_limit=model_limit,
    )


def _seed_history(manager):
    manager.replace_history(
        [
            HumanMessage(content="old " + "x" * 300, id="user:old"),
            AIMessage(content="old answer", id="ai:old"),
            HumanMessage(content="mid question", id="user:mid"),
            AIMessage(content="mid answer", id="ai:mid"),
            HumanMessage(content="recent question", id="user:recent"),
            AIMessage(content="recent answer", id="ai:recent"),
        ]
    )


async def _build(manager, user_input):
    lease = manager.begin_turn("budget-turn")
    return await manager.build_messages(lease, user_input)


def test_effective_budget_follows_model_limit():
    assert _manager(model_limit=lambda: 4000).effective_max_tokens == 4000


def test_effective_budget_falls_back_without_a_model_limit():
    assert _manager().effective_max_tokens == 32000
    assert _manager(model_limit=lambda: None).effective_max_tokens == 32000


def test_model_limit_is_resolved_lazily_on_every_use():
    holder = {"limit": None}
    manager = _manager(model_limit=lambda: holder["limit"])
    assert manager.effective_max_tokens == 32000
    holder["limit"] = 8000
    assert manager.effective_max_tokens == 8000


@pytest.mark.parametrize("invalid", [0, -5, True, "8000", 4000.0])
def test_invalid_model_limits_are_ignored(invalid):
    assert _manager(model_limit=lambda: invalid).effective_max_tokens == 32000


@pytest.mark.asyncio
async def test_truncation_targets_model_budget_not_static_default():
    static = _manager()
    _seed_history(static)
    derived = _manager(model_limit=lambda: 100)
    _seed_history(derived)

    static_build = await _build(static, "now")
    derived_build = await _build(derived, "now")

    assert static_build.audit.removed_groups == ()
    assert derived_build.audit.removed_groups != ()
    assert derived_build.token_count <= 100
    derived_contents = [str(message.content) for message in derived_build.messages]
    assert "recent question" in derived_contents
    assert "old " + "x" * 300 not in derived_contents


@pytest.mark.asyncio
async def test_commit_bound_uses_effective_budget():
    manager = _manager(model_limit=lambda: 100)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")

    with pytest.raises(ContextBudgetError, match="active history limit"):
        manager.commit_result(lease, [*build.messages, AIMessage(content="y" * 500)])

    manager.commit_result(lease, [*build.messages, AIMessage(content="ok")])
    assert manager.history


@pytest.mark.asyncio
async def test_leg_guard_trims_against_model_budget():
    manager = _manager(model_limit=lambda: 600)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        HumanMessage(content="older question", id="user:old"),
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-0", "type": "tool_call"}],
        ),
        ToolMessage(content="y" * 500, tool_call_id="call-0"),
        HumanMessage(content="follow-up", id="user:fresh"),
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-1", "type": "tool_call"}],
        ),
        ToolMessage(content="z" * 500, tool_call_id="call-1"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 600
    assert fat_view[-1].content == "z" * 500
    assert not any(
        isinstance(message, ToolMessage) and message.tool_call_id == "call-0"
        for message in trimmed
    )
    fresh = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ]
    assert fresh and fresh[0].content == "z" * 500


@pytest.mark.asyncio
async def test_trim_keeps_fresh_results_at_or_above_the_fresh_floor():
    from zara.agent.context import _LEG_TOOL_FRESH_FLOOR, _LEG_TOOL_TRUNCATION_SUFFIX

    manager = _manager(model_limit=lambda: 4100)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-1", "type": "tool_call"}],
        ),
        ToolMessage(content="z" * 12000, tool_call_id="call-1"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    fresh = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ]
    assert fresh
    clipped = fresh[0]
    assert clipped.content.endswith(_LEG_TOOL_TRUNCATION_SUFFIX)
    assert len(clipped.content) - len(_LEG_TOOL_TRUNCATION_SUFFIX) >= _LEG_TOOL_FRESH_FLOOR
    assert clipped.additional_kwargs["zara_truncated"] == {
        "shown": len(clipped.content),
        "total": 12000,
    }


def _byte_budget_manager(max_tokens=32000):
    return ContextManager(
        system_prompt="base",
        config=ContextConfig(
            strategy="truncate",
            max_tokens=max_tokens,
            preserve_recent_turns=1,
            summary_max_tokens=10,
            skill_max_tokens=20,
        ),
    )


def _byte_counter_view(results=17, result_size=4700):
    messages = [
        SystemMessage(content="base", id="context:base"),
        HumanMessage(content="run the checks", id="user:leg"),
    ]
    for index in range(results):
        messages.append(
            AIMessage(
                content="",
                tool_calls=[{"name": "bash", "args": {}, "id": f"call-{index}", "type": "tool_call"}],
            )
        )
        messages.append(ToolMessage(content="x" * result_size, tool_call_id=f"call-{index}"))
    return messages


async def _multi_result_view(model_limit=9000, results=3, result_size=6000):
    manager = _manager(model_limit=lambda: model_limit)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    messages = list(build.messages)
    for index in range(results):
        call_id = f"call-{index + 1}"
        messages.append(
            AIMessage(
                content="",
                tool_calls=[{"name": "t", "args": {}, "id": call_id, "type": "tool_call"}],
            )
        )
        messages.append(ToolMessage(content="z" * result_size, tool_call_id=call_id))
    return manager, lease, messages


def test_clip_floor_ladder_descends_from_fresh_floor_to_terminal_floor():
    from zara.agent.context import _LEG_TOOL_CLIP_TIERS, _LEG_TOOL_FLOOR, _LEG_TOOL_FRESH_FLOOR

    assert _LEG_TOOL_CLIP_TIERS == (4000, 2000, 1000, 500, 250, 125, _LEG_TOOL_FLOOR)
    assert _LEG_TOOL_CLIP_TIERS[0] == _LEG_TOOL_FRESH_FLOOR
    assert [
        higher
        for higher, lower in zip(_LEG_TOOL_CLIP_TIERS, _LEG_TOOL_CLIP_TIERS[1:])
        if higher <= lower
    ] == []


def test_recorded_turn_191703fd71e4_fits_without_trimming_under_realistic_counter():
    from zara.agent.context import _default_token_counter

    manager = _byte_budget_manager()
    fat_view = _byte_counter_view()

    with provider_context_scope(manager, manager.begin_turn("turn-191703fd71e4")):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is None
    assert _default_token_counter(fat_view) <= 32000
    assert [
        message.tool_call_id
        for message in fat_view
        if isinstance(message, ToolMessage)
    ] == [f"call-{index}" for index in range(17)]
    assert all(
        isinstance(message, ToolMessage) is False or len(message.content) == 4700
        for message in fat_view
    )
    assert all(
        "zara_truncated" not in (message.additional_kwargs or {})
        for message in fat_view
        if isinstance(message, ToolMessage)
    )
    assert str(fat_view[1].content) == "run the checks"


def test_seventeen_wide_bash_results_fit_the_static_budget_under_realistic_counter():
    from zara.agent.context import _default_token_counter

    assert _default_token_counter(_byte_counter_view()) <= 32000


def test_trim_recovers_a_realistic_counter_overflow_at_the_fresh_floor():
    from zara.agent.context import (
        _LEG_TOOL_FRESH_FLOOR,
        _LEG_TOOL_TRUNCATION_SUFFIX,
        _default_token_counter,
    )

    manager = _byte_budget_manager()
    lease = manager.begin_turn("turn-realistic-overflow")
    fat_view = _byte_counter_view(result_size=20000)

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _default_token_counter(trimmed) <= 32000
    clipped = [message for message in trimmed if isinstance(message, ToolMessage)]
    assert [message.tool_call_id for message in clipped] == [f"call-{index}" for index in range(17)]
    for message in clipped:
        assert message.content.endswith(_LEG_TOOL_TRUNCATION_SUFFIX)
        assert message.additional_kwargs["zara_truncated"]["shown"] == (
            _LEG_TOOL_FRESH_FLOOR + len(_LEG_TOOL_TRUNCATION_SUFFIX)
        )
        assert message.additional_kwargs["zara_truncated"]["total"] == 20000


@pytest.mark.asyncio
async def test_trimmed_results_at_descended_tiers_carry_truncation_metadata():
    from zara.agent.context import _LEG_TOOL_FRESH_FLOOR, _LEG_TOOL_TRUNCATION_SUFFIX

    manager, lease, fat_view = await _multi_result_view()

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 9000
    clipped = [message for message in trimmed if isinstance(message, ToolMessage)]
    assert [message.tool_call_id for message in clipped] == ["call-1", "call-2", "call-3"]
    for message in clipped:
        assert message.content.endswith(_LEG_TOOL_TRUNCATION_SUFFIX)
        assert message.additional_kwargs["zara_truncated"] == {
            "shown": len(message.content),
            "total": 6000,
        }
    assert any(
        len(message.content) - len(_LEG_TOOL_TRUNCATION_SUFFIX) < _LEG_TOOL_FRESH_FLOOR
        for message in clipped
    )
    assert fat_view[-1].content == "z" * 6000
    assert all(
        "zara_truncated" not in (message.additional_kwargs or {})
        for message in fat_view
        if isinstance(message, ToolMessage)
    )


def test_trimmed_view_passes_provider_context_ordering_validation():
    manager = _byte_budget_manager()
    lease = manager.begin_turn("turn-191703fd71e4")
    fat_view = _byte_counter_view(result_size=20000)

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)
        assert trimmed is not None
        check_provider_context(trimmed)


@pytest.mark.asyncio
async def test_trim_fails_loudly_when_even_the_terminal_floor_cannot_fit():
    manager = _manager(model_limit=lambda: 30)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-1", "type": "tool_call"}],
        ),
        ToolMessage(content="z" * 12000, tool_call_id="call-1"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is None
    assert fat_view[-1].content == "z" * 12000


@pytest.mark.asyncio
async def test_trim_descends_below_dead_tiers_to_the_first_fitting_floor():
    manager = _manager(model_limit=lambda: 700)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-a", "type": "tool_call"}],
        ),
        ToolMessage(content="x" * 800, tool_call_id="call-a"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 700
    clipped = [message for message in trimmed if isinstance(message, ToolMessage)][0]
    assert clipped.additional_kwargs["zara_truncated"] == {"shown": 693, "total": 800}


@pytest.mark.asyncio
async def test_trim_reduces_lead_after_descended_tier_clipping():
    manager = _manager(model_limit=lambda: 700)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    transient = SystemMessage(content="T" * 300, id="context:transient:1")
    fat_view = [
        build.messages[0],
        transient,
        *build.messages[1:],
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-a", "type": "tool_call"}],
        ),
        ToolMessage(content="x" * 800, tool_call_id="call-a"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 700
    assert not any(
        isinstance(message, SystemMessage) and message.id == "context:transient:1"
        for message in trimmed
    )
    assert trimmed[0].id == "context:base"
    clipped = [message for message in trimmed if isinstance(message, ToolMessage)][0]
    assert clipped.additional_kwargs["zara_truncated"] == {"shown": 512, "total": 800}


@pytest.mark.asyncio
async def test_trim_skips_non_string_tool_content_while_clipping():
    manager = _manager(model_limit=lambda: 4100)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-1", "type": "tool_call"}],
        ),
        ToolMessage(content="z" * 12000, tool_call_id="call-1"),
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-2", "type": "tool_call"}],
        ),
        ToolMessage(content=["structured"], tool_call_id="call-2"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 4100
    structured = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-2"
    ][0]
    assert structured.content == ["structured"]
    assert "zara_truncated" not in (structured.additional_kwargs or {})
    clipped = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ][0]
    assert clipped.additional_kwargs["zara_truncated"]["total"] == 12000


@pytest.mark.asyncio
async def test_trim_never_shreds_results_below_the_active_floor():
    manager = _manager(model_limit=lambda: 4100)
    lease = manager.begin_turn("budget-turn")
    build = await manager.build_messages(lease, "now")
    fat_view = [
        *build.messages,
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-1", "type": "tool_call"}],
        ),
        ToolMessage(content="z" * 4000, tool_call_id="call-1"),
        AIMessage(
            content="",
            tool_calls=[{"name": "t", "args": {}, "id": "call-2", "type": "tool_call"}],
        ),
        ToolMessage(content="q" * 200, tool_call_id="call-2"),
    ]

    with provider_context_scope(manager, lease):
        trimmed = trim_provider_context(fat_view)

    assert trimmed is not None
    assert _char_counter(trimmed) <= 4100
    short = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-2"
    ][0]
    assert short.content == "q" * 200
    assert "zara_truncated" not in (short.additional_kwargs or {})
    clipped = [
        message
        for message in trimmed
        if isinstance(message, ToolMessage) and message.tool_call_id == "call-1"
    ][0]
    assert clipped.additional_kwargs["zara_truncated"] == {"shown": 3893, "total": 4000}


@pytest.mark.asyncio
async def test_trim_requires_scope_and_messages():
    assert trim_provider_context([]) is None
    manager = _manager()
    lease = manager.begin_turn("budget-turn")
    fat_view = _byte_counter_view()
    with provider_context_scope(manager, lease):
        assert trim_provider_context([]) is None
    assert trim_provider_context(fat_view) is None
    assert fat_view[-1].content == "x" * 4700


class _ProfileLLM:
    def __init__(self, profile=None):
        if profile is not None:
            self.profile = profile


class _ContextConfig:
    def __init__(self, values):
        self._values = values

    def get_section(self, name):
        return dict(self._values) if name == "context" else {}

    def get_agent_system_prompt(self):
        return "canonical"


def _agent(llm, context_values):
    manager = AgentManager.__new__(AgentManager)
    manager.config = _ContextConfig(context_values)
    manager.llm_client = llm
    return manager


def test_agent_budget_defaults_to_running_model_window():
    manager = _agent(_ProfileLLM({"max_input_tokens": 8000}), {})
    context = manager._new_context_manager()
    assert context.effective_max_tokens == 8000


def test_agent_explicit_max_tokens_overrides_the_model_window():
    manager = _agent(_ProfileLLM({"max_input_tokens": 8000}), {"max_tokens": 12345})
    context = manager._new_context_manager()
    assert context.effective_max_tokens == 12345
    assert context.config.max_tokens == 12345


def test_agent_without_model_profile_keeps_static_default():
    manager = _agent(_ProfileLLM(), {})
    context = manager._new_context_manager()
    assert context.effective_max_tokens == 32000


def test_agent_model_limit_ignores_unusable_profile_values():
    for profile in [None, {}, {"max_input_tokens": None}, {"max_input_tokens": 0}, {"max_input_tokens": True}]:
        manager = _agent(_ProfileLLM(profile), {})
        assert manager._model_context_limit() is None
    manager = _agent(_ProfileLLM({"max_input_tokens": 200000}), {})
    assert manager._model_context_limit() == 200000


def test_agent_model_limit_survives_a_missing_client():
    manager = AgentManager.__new__(AgentManager)
    assert manager._model_context_limit() is None


def test_agent_context_owner_shares_the_model_limit_provider():
    manager = _agent(_ProfileLLM({"max_input_tokens": 8000}), {})
    manager._context_summary_work = SummaryWork()
    context = manager._new_context_manager()
    assert context._model_limit == manager._model_context_limit
