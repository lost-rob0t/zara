"""Tool-call turn integrity: one terminal per turn, failures always visible.

Regression gate for Forgejo issues #440 (a tool-call leg published a premature
assistant completion that cleared the active turn and left the generating
indicator stuck) and the client half of the failure-identity fix
(turn.completed{success:false} must decode as AgentFailed, not as a
successful-looking AgentCompleted).
"""

from __future__ import annotations

import pytest
import zmq

from zara.database import DatabaseManager
from zara.desktop.conversation import (
    ConversationService,
    ConversationStore,
    MessageRole,
    MessageStatus,
)
from zara.protocol import ProtocolMessage
from zara.runtime import events
from zara.runtime.commands import CommandReceipt, SubmitTurn
from zara.zmq_transport import TransportConfig, ZmqZaraClient


def make_service(tmp_path) -> tuple[ConversationService, object]:
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "turn-stream.db"))
    )
    state = service.create_conversation("Turn integrity")
    return service, state


def start_bound_turn(service, state, conversation_id, text, request_id, turn_id):
    service.add_user_message(conversation_id, text, request_id=request_id)
    service.bind_receipt(CommandReceipt(request_id=request_id, turn_id=turn_id))
    service.apply_event(
        events.TurnStarted(conversation_id=conversation_id, turn_id=turn_id)
    )


def test_tool_then_text_turn_has_one_terminal_and_active_turn_survives_the_leg(tmp_path):
    """Text → tool → text interleaves at the call position: the tool row sits
    between two assistant legs, the final text leg completes only the leg it
    belongs to, and only AgentCompleted clears the active turn."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "what is 2+2?", "req-a", "turn-a")

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-a")
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-a", text="Let me check. "
        )
    )
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-a",
            tool_run_id="run-1",
            tool_name="calc",
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-a",
            tool_run_id="run-1",
            tool_name="calc",
        )
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-a", text="The answer is 4."
        )
    )

    final_update = service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-a",
            text="Let me check. The answer is 4.",
        )
    )
    assert final_update is not None
    # The completion of the final text leg is NOT yet the turn terminal: the
    # active turn stays bound until AgentCompleted so steering and the
    # stop/send control keep working through the whole turn.
    assert state.active_turn_id == "turn-a"

    terminal_update = service.apply_event(
        events.AgentCompleted(
            conversation_id=conversation_id, turn_id="turn-a", success=True
        )
    )
    assert terminal_update is not None
    assert terminal_update.active_turn_changed
    assert state.active_turn_id is None

    legs = [
        message
        for message in state.messages
        if message.role is MessageRole.ASSISTANT and message.turn_id == "turn-a"
    ]
    assert [leg.content for leg in legs] == ["Let me check. ", "The answer is 4."]
    assert [leg.status for leg in legs] == [
        MessageStatus.COMPLETE,
        MessageStatus.COMPLETE,
    ]
    tools = [
        message
        for message in state.messages
        if message.role is MessageRole.TOOL and message.turn_id == "turn-a"
    ]
    assert len(tools) == 1
    positions = [message.id for message in state.messages]
    assert positions.index(legs[0].id) < positions.index(tools[0].id)
    assert positions.index(tools[0].id) < positions.index(legs[1].id)


def test_multi_tool_turns_keep_per_call_positions_across_reload(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "plan", "req-m", "turn-m")

    def delta(text):
        service.apply_event(
            events.AssistantDelta(conversation_id=conversation_id, turn_id="turn-m", text=text)
        )

    def tool(run_id, name):
        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-m",
                tool_run_id=run_id,
                tool_name=name,
            )
        )
        service.apply_event(
            events.ToolCompleted(
                conversation_id=conversation_id,
                turn_id="turn-m",
                tool_run_id=run_id,
                tool_name=name,
            )
        )

    delta("First, ")
    tool("run-a", "remember")
    delta("then ")
    tool("run-b", "persona_context")
    delta("finally done.")
    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-m",
            text="First, then finally done.",
        )
    )

    turns = [
        (message.role, message.content)
        for message in state.messages
        if message.turn_id == "turn-m"
        and message.role is not MessageRole.USER
    ]
    assert turns == [
        (MessageRole.ASSISTANT, "First, "),
        (MessageRole.TOOL, "remember: completed"),
        (MessageRole.ASSISTANT, "then "),
        (MessageRole.TOOL, "persona_context: completed"),
        (MessageRole.ASSISTANT, "finally done."),
    ]

    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "turn-stream.db"))
    )
    restored = reloaded.get_state(conversation_id)
    assert [
        (message.role, message.content)
        for message in restored.messages
        if message.turn_id == "turn-m"
        and message.role is not MessageRole.USER
    ] == turns


def test_legacy_premature_leg_completion_recovers_to_the_real_terminal(tmp_path):
    """Legacy wire order (a completion emitted after every leg): the empty
    leg completion must not kill the active turn, and leg-2 events must
    bring the message back to STREAMING before the real terminal."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "weather?", "req-b", "turn-b")

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-b")
    )
    premature = service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id, turn_id="turn-b", text=""
        )
    )
    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-b")
    assert premature is not None
    assert assistant.status is MessageStatus.COMPLETE
    assert assistant.content == ""
    # The premature completion must not detach the active turn: failures and
    # AgentCompleted still correlate, steering and the stop button keep working.
    assert state.active_turn_id == "turn-b"

    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-b",
            tool_run_id="run-b",
            tool_name="weather",
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-b",
            tool_run_id="run-b",
            tool_name="weather",
        )
    )

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-b")
    )
    assert assistant.status is MessageStatus.STREAMING
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-b", text="Sunny, 21C."
        )
    )
    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id,
            turn_id="turn-b",
            text="Sunny, 21C.",
        )
    )
    assert assistant.status is MessageStatus.COMPLETE
    assert assistant.content == "Sunny, 21C."
    assert state.active_turn_id == "turn-b"

    service.apply_event(
        events.AgentCompleted(
            conversation_id=conversation_id, turn_id="turn-b", success=True
        )
    )
    assert state.active_turn_id is None

    assistants = [
        message
        for message in state.messages
        if message.role is MessageRole.ASSISTANT and message.turn_id == "turn-b"
    ]
    assert len(assistants) == 1


def test_tool_only_failure_marks_error_and_clears_active_turn(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "run the tool", "req-c", "turn-c")

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-c")
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-c", text="Working on it."
        )
    )
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-c",
            tool_run_id="run-c",
            tool_name="shell",
        )
    )
    failed_update = service.apply_event(
        events.AgentFailed(
            conversation_id=conversation_id, turn_id="turn-c", reason="provider died"
        )
    )

    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-c")
    assert failed_update is not None
    assert failed_update.active_turn_changed
    assert assistant.status is MessageStatus.ERROR
    assert assistant.error == "provider died"
    assert assistant.content == "Working on it."
    assert state.active_turn_id is None


def test_turn_failed_marks_error_and_clears_active_turn(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "search the web", "req-f", "turn-f")

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-f")
    )
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-f",
            tool_run_id="run-f",
            tool_name="websearch",
        )
    )

    failed_update = service.apply_event(
        events.TurnFailed(
            conversation_id=conversation_id,
            turn_id="turn-f",
            reason="ContextBudgetError: provider context exceeds configured budget",
        )
    )

    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-f")
    assert failed_update is not None
    assert failed_update.active_turn_changed
    assert assistant.status is MessageStatus.ERROR
    assert assistant.error == "ContextBudgetError: provider context exceeds configured budget"
    assert assistant.content == "Zara could not complete this response."
    assert state.active_turn_id is None


def test_wire_failure_completion_decodes_as_agent_failed():
    """turn.completed{success:false} is a failure, not a completion: the
    desktop must reduce it through the AgentFailed terminal even when the
    premature leg completion already detached the active turn."""
    context = zmq.Context()
    client = ZmqZaraClient(
        "inproc://turn-integrity-decode-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=2)
    try:
        client._publish_runtime_event(
            ProtocolMessage(
                type="turn.completed",
                id="event-fail",
                timestamp_ns=1,
                payload_count=0,
                turn_id="turn-f",
                conversation_id="conversation-f",
                seq=3,
                body={"success": False},
            )
        )
        client._publish_runtime_event(
            ProtocolMessage(
                type="turn.completed",
                id="event-ok",
                timestamp_ns=2,
                payload_count=0,
                turn_id="turn-f",
                conversation_id="conversation-f",
                seq=4,
                body={"success": True},
            )
        )

        failed = subscription.get(timeout=0.05)
        assert isinstance(failed.event, events.AgentFailed)
        assert failed.event.turn_id == "turn-f"
        assert failed.event.conversation_id == "conversation-f"

        completed = subscription.get(timeout=0.05)
        assert completed.event == events.AgentCompleted(
            turn_id="turn-f",
            conversation_id="conversation-f",
            success=True,
        )
    finally:
        client.close(timeout=0.1)
        context.term()


def test_cancelled_mid_tool_clears_active_and_fences_late_turn_events(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "long task", "req-e", "turn-e")

    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-e")
    )
    service.apply_event(
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-e", text="Starting."
        )
    )
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-e",
            tool_run_id="run-e",
            tool_name="timer",
        )
    )

    cancel_update = service.apply_event(
        events.TurnCancelled(
            conversation_id=conversation_id, turn_id="turn-e", reason="user cancelled"
        )
    )
    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-e")
    tool = next(
        message for message in state.messages if message.tool_run_id == "run-e"
    )
    assert cancel_update is not None
    assert assistant.status is MessageStatus.CANCELLED
    assert tool.status is MessageStatus.CANCELLED
    assert state.active_turn_id is None

    message_count = len(state.messages)
    late_events = (
        events.AssistantDelta(
            conversation_id=conversation_id, turn_id="turn-e", text="late text"
        ),
        events.AssistantComplete(
            conversation_id=conversation_id, turn_id="turn-e", text="late final"
        ),
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-e",
            tool_run_id="run-e",
            tool_name="timer",
        ),
        events.AgentFailed(
            conversation_id=conversation_id, turn_id="turn-e", reason="late failure"
        ),
        events.AgentCompleted(
            conversation_id=conversation_id, turn_id="turn-e", success=True
        ),
    )
    for event in late_events:
        assert service.apply_event(event) is None

    persisted = service.store.load_state(conversation_id)
    assert len(persisted.messages) == message_count
    persisted_assistant = persisted.latest_message(
        role=MessageRole.ASSISTANT, turn_id="turn-e"
    )
    assert persisted_assistant.status is MessageStatus.CANCELLED
    assert persisted_assistant.content == "Starting."


def test_late_receipt_does_not_resurrect_a_finished_turn(tmp_path):
    """Events can beat the submit receipt under load (turn.completed applied
    before bind_receipt): binding the receipt afterwards must not mark the
    finished turn active again, or steering and the stop button deadlock."""
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    service.add_user_message(conversation_id, "quick", request_id="req-late")

    service.apply_event(
        events.TurnStarted(conversation_id=conversation_id, turn_id="turn-late")
    )
    service.apply_event(
        events.AssistantComplete(
            conversation_id=conversation_id, turn_id="turn-late", text="reply"
        )
    )
    service.apply_event(
        events.AgentCompleted(
            conversation_id=conversation_id, turn_id="turn-late", success=True
        )
    )
    assert state.active_turn_id is None

    update = service.bind_receipt(
        CommandReceipt(request_id="req-late", turn_id="turn-late")
    )
    user = state.latest_message(role=MessageRole.USER)
    assert user.turn_id == "turn-late"
    assert update is not None
    assert not update.active_turn_changed
    assert state.active_turn_id is None


def test_resubmit_user_message_rebinds_the_existing_row(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    user, _ = service.add_user_message(
        conversation_id, "retry me", request_id="req-r1"
    )
    service.bind_receipt(CommandReceipt(request_id="req-r1", turn_id="turn-r1"))
    service.apply_event(
        events.TurnCancelled(
            conversation_id=conversation_id, turn_id="turn-r1", reason="failed leg"
        )
    )
    assert user.status is MessageStatus.CANCELLED

    row_count = len(service.store.load_state(conversation_id).messages)
    message, update = service.resubmit_user_message(
        conversation_id, user.id, request_id="req-r2"
    )

    assert message.id == user.id
    assert message.status is MessageStatus.COMPLETE
    assert message.error == ""
    assert update.message_ids == (user.id,)
    assert service.owns_request("req-r2")
    assert len(service.store.load_state(conversation_id).messages) == row_count


def test_resubmit_user_message_rejects_unknown_or_non_user_ids(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    user, _ = service.add_user_message(conversation_id, "hi", request_id="req-x")
    service.apply_event(
        events.AssistantStarted(conversation_id=conversation_id, turn_id="turn-x")
    )
    assistant = state.latest_message(role=MessageRole.ASSISTANT, turn_id="turn-x")

    for bad_id in ("missing-id", user.id.replace(user.id[0], "z"), assistant.id):
        try:
            service.resubmit_user_message(conversation_id, bad_id, request_id="req-y")
        except ValueError:
            continue
        raise AssertionError(f"resubmit_user_message accepted invalid id {bad_id!r}")
    assert not service.owns_request("req-y")


def test_submit_turn_rejects_blank_regenerate_turn_ids():
    with pytest.raises(ValueError):
        SubmitTurn(text="ok", regenerate_of_turn="")
    with pytest.raises(ValueError):
        SubmitTurn(text="ok", regenerate_of_turn=7)
    command = SubmitTurn(text="ok", regenerate_of_turn="turn-9")
    assert command.regenerate_of_turn == "turn-9"
    assert SubmitTurn(text="ok").regenerate_of_turn is None


# ---------------------------------------------------------------------------
# #643: expandable tool activity + thinking blocks on desktop.


def apply_tool(service, conversation_id, run_id, name, *, inputs="", diff="", result=""):
    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-643",
            tool_run_id=run_id,
            tool_name=name,
            inputs=inputs,
        )
    )
    service.apply_event(
        events.ToolCompleted(
            conversation_id=conversation_id,
            turn_id="turn-643",
            tool_run_id=run_id,
            tool_name=name,
            success=True,
            result=result,
            diff=diff,
        )
    )


def test_tool_events_carry_inputs_and_diff_on_the_record(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "write", "req-643", "turn-643")

    apply_tool(
        service,
        conversation_id,
        "run-1",
        "edit_file",
        inputs="path=notes.txt, old_text=bravo",
        diff="-bravo\n+bravo-delta",
        result="Edited notes.txt",
    )

    tool_record = next(
        message for message in state.messages if message.role is MessageRole.TOOL
    )
    assert tool_record.tool_inputs == "path=notes.txt, old_text=bravo"
    assert tool_record.tool_diff == "-bravo\n+bravo-delta"

    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "turn-stream.db"))
    )
    restored = reloaded.get_state(conversation_id)
    restored_record = next(
        message for message in restored.messages if message.role is MessageRole.TOOL
    )
    assert restored_record.content == tool_record.content
    assert restored_record.tool_inputs == ""
    assert restored_record.tool_diff == ""


def test_thought_deltas_accumulate_into_per_turn_segments(tmp_path):
    from zara.desktop.conversation.service import MAX_THOUGHT_SEGMENT_CHARS

    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "think", "req-th", "turn-th")

    update = service.apply_event(
        events.AssistantThought(
            conversation_id=conversation_id, turn_id="turn-th", text="First, "
        )
    )
    assert update is not None and update.thoughts_changed
    service.apply_event(
        events.AssistantThought(
            conversation_id=conversation_id, turn_id="turn-th", text="then the plan."
        )
    )

    assert state.thought_segments.get("turn-th") == ()
    assert state.open_thought["turn-th"] == "First, then the plan."
    assert service.thoughts_for_turn(conversation_id, "turn-th") == (
        "First, then the plan.",
    )

    service.apply_event(
        events.ToolStarted(
            conversation_id=conversation_id,
            turn_id="turn-th",
            tool_run_id="run-1",
            tool_name="calc",
        )
    )
    assert state.thought_segments["turn-th"] == ("First, then the plan.",)
    assert "turn-th" not in state.open_thought

    service.apply_event(
        events.AssistantThought(
            conversation_id=conversation_id, turn_id="turn-th", text="Second leg thinking."
        )
    )
    assert service.thoughts_for_turn(conversation_id, "turn-th") == (
        "First, then the plan.",
        "Second leg thinking.",
    )


def test_thought_segments_stay_bounded(tmp_path):
    from zara.desktop.conversation.service import MAX_THOUGHT_SEGMENTS, MAX_THOUGHT_SEGMENT_CHARS

    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "flood", "req-fl", "turn-fl")

    for index in range(MAX_THOUGHT_SEGMENTS + 4):
        service.apply_event(
            events.ToolStarted(
                conversation_id=conversation_id,
                turn_id="turn-fl",
                tool_run_id=f"run-{index}",
                tool_name="calc",
            )
        )
        service.apply_event(
            events.AssistantThought(
                conversation_id=conversation_id,
                turn_id="turn-fl",
                text="y" * (MAX_THOUGHT_SEGMENT_CHARS + 10) + str(index),
            )
        )

    assert len(state.thought_segments["turn-fl"]) == MAX_THOUGHT_SEGMENTS
    segments = service.thoughts_for_turn(conversation_id, "turn-fl")
    assert len(segments) <= MAX_THOUGHT_SEGMENTS + 1
    assert all(len(segment) <= MAX_THOUGHT_SEGMENT_CHARS for segment in segments)


def test_turn_terminal_closes_the_open_thought_segment(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "tail", "req-tl", "turn-tl")

    service.apply_event(
        events.AssistantThought(
            conversation_id=conversation_id, turn_id="turn-tl", text="Trailing reasoning."
        )
    )
    assert state.thought_segments.get("turn-tl") == ()

    service.apply_event(
        events.AgentCompleted(conversation_id=conversation_id, turn_id="turn-tl", success=True)
    )
    assert state.thought_segments["turn-tl"] == ("Trailing reasoning.",)
    assert "turn-tl" not in state.open_thought


def test_thoughts_are_process_local_and_never_persisted(tmp_path):
    service, state = make_service(tmp_path)
    conversation_id = state.conversation.id
    start_bound_turn(service, state, conversation_id, "volatile", "req-vl", "turn-vl")

    service.apply_event(
        events.AssistantThought(
            conversation_id=conversation_id, turn_id="turn-vl", text="ephemeral"
        )
    )
    assert service.thoughts_for_turn(conversation_id, "turn-vl") == ("ephemeral",)

    reloaded = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "turn-stream.db"))
    )
    restored = reloaded.get_state(conversation_id)
    assert restored.thought_segments.get("turn-vl") is None
    assert restored.open_thought.get("turn-vl") is None
