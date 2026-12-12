"""Commit-time history overflow degrades instead of discarding turns (issue #556).

A desktop turn that ran many agent steps kept every step's full-size tool
output in the committed result, so long tool-heavy turns exceeded twice the
effective input budget and commit_result raised, discarding an already
finished turn: the user saw "assistant failed". The commit now degrades:
oldest tool outputs are clipped first, then oldest complete turn groups are
dropped, while the canonical summary and the turn's final assistant response
always survive. Only when even that minimal protected content cannot fit does
the commit still raise.
"""

from __future__ import annotations

import pytest
from langchain_core.messages import AIMessage, HumanMessage, SystemMessage, ToolMessage

from zara.agent.context import (
    ContextBudgetError,
    ContextConfig,
    ContextManager,
)


def _char_counter(messages):
    return sum(len(str(message.content)) for message in messages)


def _manager(*, max_tokens=100):
    return ContextManager(
        system_prompt="base",
        config=ContextConfig(
            strategy="truncate",
            max_tokens=max_tokens,
            preserve_recent_turns=8,
            summary_max_tokens=10,
            skill_max_tokens=20,
        ),
        token_counter=_char_counter,
    )


def _tool_step(index, size):
    call_id = f"call-{index}"
    return [
        AIMessage(
            content="",
            id=f"ai:{index}",
            tool_calls=[{"name": "t", "args": {}, "id": call_id, "type": "tool_call"}],
        ),
        ToolMessage(content="e" * size, id=f"tool:{index}", tool_call_id=call_id),
    ]


@pytest.mark.asyncio
async def test_tool_heavy_completed_turn_degrades_by_clipping_instead_of_raising():
    manager = _manager()
    lease = manager.begin_turn("research")
    build = await manager.build_messages(lease, "task")

    manager.commit_result(
        lease,
        [
            *build.messages,
            *_tool_step(0, 120),
            *_tool_step(1, 120),
            AIMessage(content="final answer", id="ai:final"),
        ],
    )

    history = manager.history
    tools = [message for message in history if isinstance(message, ToolMessage)]
    assert tools[0].content == "e" * 52 + "\n[truncated]"
    assert tools[1].content == "e" * 120
    assert any(isinstance(m, AIMessage) and m.content == "final answer" for m in history)
    assert _char_counter(history) <= 200
    assert manager.audit.reason == "commit_degrade"
    assert manager.audit.clipped_tool_results == ("call-0",)
    assert manager.audit.removed_groups == ()


@pytest.mark.asyncio
async def test_degraded_history_still_assembles_a_valid_next_turn():
    manager = _manager()
    lease = manager.begin_turn("research")
    steps = [message for index in range(6) for message in _tool_step(index, 150)]
    manager.commit_result(
        lease,
        [
            HumanMessage(content="task", id="user:cur"),
            *steps,
            AIMessage(content="final answer", id="ai:final"),
        ],
    )

    lease = manager.begin_turn("next")
    build = await manager.build_messages(lease, "follow-up")
    contents = [str(message.content) for message in build.messages]
    assert "final answer" in contents
    call_ids = [
        call["id"] for message in build.messages if isinstance(message, AIMessage)
        for call in (message.tool_calls or [])
    ]
    result_ids = [
        message.tool_call_id for message in build.messages if isinstance(message, ToolMessage)
    ]
    assert call_ids == result_ids

    manager.commit_result(lease, [*build.messages, AIMessage(content="done", id="ai:next")])
    assert any(isinstance(m, AIMessage) and m.content == "done" for m in manager.history)


@pytest.mark.asyncio
async def test_commit_degrade_drops_oldest_turn_groups_and_keeps_the_final_reply():
    manager = _manager()
    lease = manager.begin_turn("turn")
    manager.commit_result(
        lease,
        [
            HumanMessage(content="q0 " + "x" * 120, id="user:0"),
            AIMessage(content="a0", id="ai:0"),
            HumanMessage(content="q1 " + "y" * 120, id="user:1"),
            AIMessage(content="a1", id="ai:1"),
            HumanMessage(content="current task", id="user:2"),
            AIMessage(content="final answer", id="ai:2"),
        ],
    )

    history = manager.history
    assert any(isinstance(m, AIMessage) and m.content == "final answer" for m in history)
    assert not any(getattr(m, "id", None) == "user:0" for m in history)
    assert any(getattr(m, "id", None) == "user:1" for m in history)
    assert _char_counter(history) <= 200
    assert manager.audit.reason == "commit_degrade"
    assert manager.audit.removed_groups == (("user:0", "ai:0"),)
    assert manager.audit.clipped_tool_results == ()


@pytest.mark.asyncio
async def test_commit_degrade_falls_back_to_the_protected_final_reply():
    manager = _manager()
    lease = manager.begin_turn("turn")
    steps = [message for index in range(6) for message in _tool_step(index, 150)]
    manager.commit_result(
        lease,
        [
            HumanMessage(content="task", id="user:cur"),
            *steps,
            AIMessage(content="final answer", id="ai:final"),
        ],
    )

    history = manager.history
    assert [type(message) for message in history] == [AIMessage]
    assert history[0].content == "final answer"
    assert _char_counter(history) <= 200
    assert manager.audit.reason == "commit_degrade"
    assert manager.audit.clipped_tool_results == tuple(f"call-{index}" for index in range(6))
    assert manager.audit.removed_groups == ((
        "user:cur", "ai:0", "tool:0", "ai:1", "tool:1", "ai:2", "tool:2",
        "ai:3", "tool:3", "ai:4", "tool:4", "ai:5", "tool:5", "ai:final",
    ),)


@pytest.mark.asyncio
async def test_commit_still_raises_when_even_the_final_reply_cannot_fit():
    manager = _manager()
    lease = manager.begin_turn("turn")

    with pytest.raises(ContextBudgetError, match="active history limit"):
        manager.commit_result(
            lease,
            [
                HumanMessage(content="task", id="user:0"),
                AIMessage(content="y" * 300, id="ai:0"),
            ],
        )

    assert manager.history == ()
    manager.commit_result(
        lease,
        [HumanMessage(content="task", id="user:0"), AIMessage(content="ok", id="ai:0")],
    )
    assert len(manager.history) == 2


@pytest.mark.asyncio
async def test_commit_within_the_bound_keeps_the_build_audit_and_full_history():
    manager = _manager()
    lease = manager.begin_turn("turn")
    build = await manager.build_messages(lease, "question")

    manager.commit_result(lease, [*build.messages, AIMessage(content="answer", id="ai:0")])

    assert [type(message) for message in manager.history] == [HumanMessage, AIMessage]
    assert manager.audit.reason == "truncate"
    assert manager.audit.removed_groups == ()
    assert manager.audit.clipped_tool_results == ()


@pytest.mark.asyncio
async def test_commit_degrade_preserves_the_canonical_summary_and_its_revision():
    manager = _manager()
    lease = manager.begin_turn("turn")
    manager.commit_result(
        lease,
        [
            SystemMessage(content="prior context summary", id="context:summary"),
            HumanMessage(content="q0 " + "x" * 200, id="user:0"),
            AIMessage(content="a0", id="ai:0"),
            HumanMessage(content="current task", id="user:1"),
            AIMessage(content="final answer", id="ai:1"),
        ],
    )

    summaries = [
        message for message in manager.history
        if getattr(message, "id", None) == "context:summary"
    ]
    assert len(summaries) == 1
    assert summaries[0].content == "prior context summary"
    assert any(isinstance(m, AIMessage) and m.content == "final answer" for m in manager.history)
    assert not any(getattr(m, "id", None) == "user:0" for m in manager.history)
    assert manager.audit.summary_revision == 1
    assert manager.audit.reason == "commit_degrade"


@pytest.mark.asyncio
async def test_failed_turn_recovery_commits_through_degrade():
    manager = _manager()
    lease = manager.begin_turn("turn")
    build = await manager.build_messages(lease, "task")
    snapshot = [
        *build.messages,
        AIMessage(
            content="",
            id="ai:0",
            tool_calls=[{"name": "t", "args": {}, "id": "call-0", "type": "tool_call"}],
        ),
        ToolMessage(content="e" * 500, id="tool:0", tool_call_id="call-0"),
        AIMessage(content="recovered answer", id="ai:final"),
    ]
    manager.note_provider_activity(lease, snapshot)

    assert manager.commit_failed_turn(lease) is True

    history = manager.history
    assert any(isinstance(m, AIMessage) and m.content == "recovered answer" for m in history)
    assert _char_counter(history) <= 200
    tool = next(message for message in history if isinstance(message, ToolMessage))
    assert tool.content.endswith("[truncated]")
