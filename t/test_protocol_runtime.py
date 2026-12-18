from __future__ import annotations

import dataclasses
import json

import pytest

from zara import protocol as zara_protocol
from zara.protocol import (
    ProtocolMessage,
    ProtocolValidationError,
    decode_message,
    encode_message,
)
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    protocol_error_from_exception,
    runtime_event_to_message,
)
from zara.runtime import events
from zara.runtime.bridge import EventEnvelope
from zara.runtime.commands import (
    AllowToolAlways,
    ApproveTool,
    ApprovalInputsReceipt,
    ApprovalPolicyReceipt,
    CancelTurn,
    ClearToolAlways,
    FetchApprovalInputs,
    FetchChatApprovalPolicy,
    FetchFileAccess,
    RejectTool,
    RunPrologQuery,
    SetChatApprovalPolicy,
    SetFileAccess,
    SubmitTurn,
)


def protocol_message(message_type: str, **overrides) -> ProtocolMessage:
    values = {
        "type": message_type,
        "id": "req-123",
        "timestamp_ns": 100,
        "payload_count": 0,
    }
    values.update(overrides)
    return ProtocolMessage(**values)


def envelope(event: events.RuntimeEvent, *, sequence: int = 7) -> EventEnvelope:
    return EventEnvelope(sequence=sequence, occurred_at=12.5, event=event)


def test_turn_submit_maps_to_existing_runtime_command_and_preserves_ids():
    message = protocol_message(
        "turn.submit",
        conversation_id="conv-9",
        trace_id="trace-4",
        flags={"idempotent": True},
        body={"text": "hello", "context_ids": ["ctx-a", "ctx-b"]},
    )

    command = command_from_message(message)

    assert command == SubmitTurn(
        request_id="req-123",
        text="hello",
        conversation_id="conv-9",
        context_ids=("ctx-a", "ctx-b"),
    )


def test_turn_submit_regenerate_field_is_optional_and_parsed():
    message = protocol_message(
        "turn.submit",
        conversation_id="conv-9",
        body={"text": "retry me", "regenerate_of_turn": "turn-41"},
    )
    command = command_from_message(message)
    assert command == SubmitTurn(
        request_id="req-123",
        text="retry me",
        conversation_id="conv-9",
        regenerate_of_turn="turn-41",
    )


def test_turn_submit_regenerate_field_is_rejected_when_malformed():
    for body in (
        {"text": "ok", "regenerate_of_turn": ""},
        {"text": "ok", "regenerate_of_turn": 7},
    ):
        with pytest.raises(RuntimeCodecError):
            command_from_message(protocol_message("turn.submit", body=body))


def test_turn_cancel_preserves_canonical_turn_id():
    command = command_from_message(
        protocol_message("turn.cancel", turn_id="turn-canonical")
    )
    assert command == CancelTurn(
        request_id="req-123",
        turn_id="turn-canonical",
    )


def test_prolog_query_maps_to_bounded_runtime_command():
    command = command_from_message(
        protocol_message(
            "prolog.query",
            body={"goal": "member(X, [a,b])", "max_solutions": 12},
        )
    )

    assert command == RunPrologQuery(
        request_id="req-123",
        goal="member(X, [a,b])",
        max_solutions=12,
    )


@pytest.mark.parametrize(
    ("message_type", "body", "expected"),
    [
        (
            "tool.approve",
            {"tool_run_id": "tool-call-1"},
            ApproveTool(request_id="req-123", tool_run_id="tool-call-1"),
        ),
        (
            "tool.reject",
            {"tool_run_id": "tool-call-1", "reason": "not now"},
            RejectTool(
                request_id="req-123",
                tool_run_id="tool-call-1",
                reason="not now",
            ),
        ),
    ],
)
def test_tool_decisions_map_to_existing_runtime_commands(message_type, body, expected):
    command = command_from_message(
        protocol_message(message_type, session_id="session-1", body=body)
    )

    assert command == expected


@pytest.mark.parametrize(
    "message",
    [
        protocol_message("ping"),
        protocol_message("turn.submit", body=None),
        protocol_message("turn.submit", body={"text": ""}),
        protocol_message("turn.submit", body={"text": "ok", "context_ids": "ctx"}),
        protocol_message("turn.submit", body={"text": "ok", "context_ids": ["ctx", 3]}),
        protocol_message("turn.cancel"),
        protocol_message("prolog.query", body={"goal": "", "max_solutions": 1}),
        protocol_message("prolog.query", body={"goal": "true", "max_solutions": 0}),
        protocol_message("prolog.query", body={"goal": "true", "max_solutions": 101}),
    ],
)
def test_runtime_command_codec_fails_closed_on_unsupported_or_invalid_messages(message):
    with pytest.raises(RuntimeCodecError):
        command_from_message(message)


@pytest.mark.parametrize(
    ("event", "expected_type", "expected_body"),
    [
        (events.TurnStarted(turn_id="t1", conversation_id="c1"), "turn.started", {}),
        (
            events.TurnCancelled(turn_id="t1", conversation_id="c1", reason="user"),
            "turn.cancelled",
            {"reason": "user"},
        ),
        (
            events.AgentCompleted(turn_id="t1", conversation_id="c1", success=True),
            "turn.completed",
            {"success": True},
        ),
        (
            events.AgentFailed(
                turn_id="t1",
                conversation_id="c1",
                reason="rate limit reached",
            ),
            "turn.completed",
            {"success": False, "reason": "rate limit reached"},
        ),
        (
            events.TurnFailed(
                turn_id="t1",
                conversation_id="c1",
                reason="provider context exceeds configured budget",
            ),
            "turn.completed",
            {"success": False, "reason": "provider context exceeds configured budget"},
        ),
        (
            events.AgentFailed(turn_id="t1", conversation_id="c1"),
            "turn.completed",
            {"success": False},
        ),
        (events.AssistantStarted(turn_id="t1", conversation_id="c1"), "assistant.started", {}),
        (
            events.AssistantDelta(turn_id="t1", conversation_id="c1", text="delta"),
            "assistant.delta",
            {"text": "delta"},
        ),
        (
            events.AssistantComplete(
                turn_id="t1",
                conversation_id="c1",
                text="done",
                success=True,
            ),
            "assistant.completed",
            {"text": "done", "success": True},
        ),
        (
            events.ResponseText(
                turn_id="t1",
                conversation_id="c1",
                text="answer",
                truncated=False,
            ),
            "assistant.response",
            {"text": "answer", "truncated": False},
        ),
        (
            events.RuntimeError(
                turn_id="t1",
                conversation_id="c1",
                reason="backend unavailable",
                fatal=False,
            ),
            "runtime.error",
            {"reason": "backend unavailable", "fatal": False},
        ),
        (
            events.RuntimeStopped(reason="shutdown"),
            "runtime.stopped",
            {"reason": "shutdown"},
        ),
    ],
)
def test_runtime_events_have_explicit_allowlisted_wire_mapping(event, expected_type, expected_body):
    message = runtime_event_to_message(
        envelope(event),
        message_id="evt-1",
        timestamp_ns=999,
        negotiated_version=3,
    )

    assert message.type == expected_type
    assert message.id == "evt-1"
    assert message.timestamp_ns == 999
    assert message.payload_count == 0
    assert message.turn_id == event.turn_id
    assert message.conversation_id == event.conversation_id
    assert message.seq == 7
    assert message.body == expected_body

    frames = encode_message(message)
    assert frames[0] == b"ZARA/1"
    assert len(frames) == 2


@pytest.mark.parametrize(
    ("event", "expected_type", "expected_body"),
    [
        (
            events.ToolQueued(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
            ),
            "tool.queued",
            {"tool_run_id": "tool-call-1", "tool_name": "reviewed_effect"},
        ),
        (
            events.ToolWaitingForUser(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                prompt="Approve reviewed_effect?",
            ),
            "tool.waiting",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "kind": "approval",
                "prompt": "Approve reviewed_effect?",
            },
        ),
        (
            events.ToolStarted(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
            ),
            "tool.started",
            {"tool_run_id": "tool-call-1", "tool_name": "reviewed_effect"},
        ),
        (
            events.ToolCompleted(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                success=True,
            ),
            "tool.completed",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "success": True,
                "result": "",
            },
        ),
        (
            events.ToolCompleted(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                success=True,
                result="42\nlines survive",
            ),
            "tool.completed",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "success": True,
                "result": "42\nlines survive",
            },
        ),
        (
            events.ToolFailed(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                reason="tool execution failed",
            ),
            "tool.failed",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "reason": "tool execution failed",
                "result": "",
            },
        ),
        (
            events.ToolFailed(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                reason="tool execution failed",
                result="boom detail",
            ),
            "tool.failed",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "reason": "tool execution failed",
                "result": "boom detail",
            },
        ),
        (
            events.ToolCancelled(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
                reason="tool rejected",
            ),
            "tool.cancelled",
            {
                "tool_run_id": "tool-call-1",
                "tool_name": "reviewed_effect",
                "reason": "tool rejected",
            },
        ),
    ],
)
def test_tool_events_have_closed_wire_mapping(event, expected_type, expected_body):
    message = runtime_event_to_message(
        envelope(event, sequence=12),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=3,
    )

    assert message.type == expected_type
    assert message.turn_id == "turn-1"
    assert message.conversation_id == "conversation-1"
    assert message.seq == 12
    assert message.body == expected_body
    assert "arguments" not in repr(message)


def _v4_tool_event_message(event, *, sequence: int = 12) -> ProtocolMessage:
    return runtime_event_to_message(
        envelope(event, sequence=sequence),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=4,
    )


def test_tool_started_inputs_are_v4_only_and_bounded():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="path=notes.txt, content=hello",
    )
    message = _v4_tool_event_message(event)

    assert message.type == "tool.started"
    assert message.body == {
        "tool_run_id": "tool-call-1",
        "tool_name": "write_file",
        "inputs": "path=notes.txt, content=hello",
    }


def test_tool_started_without_inputs_keeps_the_closed_shape_on_v4():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="web_search",
    )
    message = _v4_tool_event_message(event)

    assert message.body == {
        "tool_run_id": "tool-call-1",
        "tool_name": "web_search",
    }


def test_tool_started_inputs_never_reach_v3_floor_peers():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="path=notes.txt",
    )
    message = runtime_event_to_message(
        envelope(event),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=3,
    )

    assert message.body == {
        "tool_run_id": "tool-call-1",
        "tool_name": "write_file",
    }


def test_tool_completed_diff_is_v4_only_multiline_and_bounded():
    diff_text = "\n".join(
        ["--- a/notes.txt", "+++ b/notes.txt", "@@ -1,1 +1,1 @@", "-old", "+new"]
    )
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="edit_file",
        success=True,
        result="Edited notes.txt",
        diff=diff_text,
    )
    message = _v4_tool_event_message(event)

    assert message.type == "tool.completed"
    assert message.body["diff"] == diff_text


def test_tool_completed_without_diff_keeps_the_closed_shape_on_v4():
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="web_search",
        success=True,
        result="42",
    )
    message = _v4_tool_event_message(event)

    assert "diff" not in message.body


def test_tool_completed_diff_never_reaches_v3_floor_peers():
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="edit_file",
        success=True,
        diff="-old\n+new",
    )
    message = runtime_event_to_message(
        envelope(event),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=3,
    )

    assert "diff" not in message.body


def test_assistant_thought_maps_to_a_v4_turn_scoped_delta():
    event = events.ReasoningDelta(
        turn_id="turn-1",
        conversation_id="conversation-1",
        text="Weighing the file layout first.",
    )
    message = runtime_event_to_message(
        envelope(event, sequence=14),
        message_id="thought-1",
        timestamp_ns=1002,
        negotiated_version=4,
    )

    assert message.type == "assistant.thought"
    assert message.turn_id == "turn-1"
    assert message.conversation_id == "conversation-1"
    assert message.seq == 14
    assert message.body == {"text": "Weighing the file layout first."}


def test_assistant_thought_is_carried_for_v3_peers_and_dropped_at_the_v2_floor():
    event = events.ReasoningDelta(
        turn_id="turn-1",
        conversation_id="conversation-1",
        text="hidden reasoning",
    )

    v3_message = runtime_event_to_message(
        envelope(event),
        message_id="thought-1",
        timestamp_ns=1002,
        negotiated_version=3,
    )
    assert v3_message.type == "assistant.thought"

    with pytest.raises(RuntimeCodecError):
        runtime_event_to_message(
            envelope(event),
            message_id="thought-1",
            timestamp_ns=1002,
            negotiated_version=2,
        )


def test_assistant_thought_delta_is_bounded_and_lenient():
    event = events.ReasoningDelta(
        turn_id="turn-1",
        conversation_id="conversation-1",
        text="x" * (events.MAX_THOUGHT_CHARS + 500),
    )
    message = _v4_tool_event_message(event)

    assert event.text == "x" * events.MAX_THOUGHT_CHARS
    assert message.body["text"] == "x" * events.MAX_THOUGHT_CHARS


def test_tool_started_inputs_and_completed_diff_are_bounded_by_the_events():
    oversized_inputs = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="x" * (events.MAX_TOOL_INPUTS_CHARS + 500),
    )
    oversized_diff = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="edit_file",
        success=True,
        diff="-" + "x" * (events.MAX_TOOL_DIFF_CHARS + 500),
    )

    assert oversized_inputs.inputs == "x" * events.MAX_TOOL_INPUTS_CHARS
    assert oversized_diff.diff == "-" + "x" * (events.MAX_TOOL_DIFF_CHARS - 1)


def _wire_round_trip(message):
    encoded = encode_message(message)
    decoded = decode_message(encoded)
    return decoded.message


def test_tool_started_cjk_inputs_reach_v4_peers_at_the_issue_repro():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="界" * 400,
    )
    message = dataclasses.replace(
        _v4_tool_event_message(event),
        session_id="session-1",
        conversation_id="conversation-1",
        turn_id="turn-1",
        seq=12,
    )

    assert message.body["inputs"] == "界" * 400
    assert _wire_round_trip(message).body["inputs"] == "界" * 400


def test_tool_started_cjk_inputs_at_the_producer_clamp_reach_v4_peers():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="界" * events.MAX_TOOL_INPUTS_CHARS,
    )
    message = dataclasses.replace(
        _v4_tool_event_message(event),
        session_id="session-1",
        conversation_id="conversation-1",
        turn_id="turn-1",
        seq=12,
    )

    assert message.body["inputs"] == "界" * events.MAX_TOOL_INPUTS_CHARS
    assert _wire_round_trip(message).body["inputs"] == "界" * events.MAX_TOOL_INPUTS_CHARS


def test_tool_started_inputs_one_char_past_the_clamp_are_clamped_not_dropped():
    event = events.ToolStarted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="write_file",
        inputs="界" * (events.MAX_TOOL_INPUTS_CHARS + 1),
    )
    message = dataclasses.replace(
        _v4_tool_event_message(event),
        session_id="session-1",
        conversation_id="conversation-1",
        turn_id="turn-1",
        seq=12,
    )

    assert message.body["inputs"] == "界" * events.MAX_TOOL_INPUTS_CHARS
    assert _wire_round_trip(message).body["inputs"] == "界" * events.MAX_TOOL_INPUTS_CHARS


def test_assistant_thought_multibyte_delta_at_the_clamp_reaches_v4_peers():
    event = events.ReasoningDelta(
        turn_id="turn-1",
        conversation_id="conversation-1",
        text="思" * events.MAX_THOUGHT_CHARS,
    )
    message = _v4_tool_event_message(event)

    assert message.body["text"] == "思" * events.MAX_THOUGHT_CHARS
    assert _wire_round_trip(message).body["text"] == "思" * events.MAX_THOUGHT_CHARS


def test_assistant_thought_one_char_past_the_clamp_is_clamped_not_dropped():
    event = events.ReasoningDelta(
        turn_id="turn-1",
        conversation_id="conversation-1",
        text="思" * (events.MAX_THOUGHT_CHARS + 1),
    )
    message = _v4_tool_event_message(event)

    assert message.body["text"] == "思" * events.MAX_THOUGHT_CHARS


def test_tool_completed_multibyte_diff_at_the_clamp_reaches_v4_peers():
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="edit_file",
        success=True,
        diff="-" + "界" * (events.MAX_TOOL_DIFF_CHARS - 1),
    )
    message = dataclasses.replace(
        _v4_tool_event_message(event),
        session_id="session-1",
        conversation_id="conversation-1",
        turn_id="turn-1",
        seq=12,
    )

    assert message.body["diff"] == "-" + "界" * (events.MAX_TOOL_DIFF_CHARS - 1)
    assert _wire_round_trip(message).body["diff"] == "-" + "界" * (events.MAX_TOOL_DIFF_CHARS - 1)


def test_wire_tool_diff_strips_control_characters_but_keeps_diff_whitespace():
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="edit_file",
        success=True,
        diff="-a\x0bb\nc\td",
    )
    message = _v4_tool_event_message(event)

    assert message.body["diff"] == "-ab\nc\td"


@pytest.mark.parametrize(
    "event",
    [
        events.ToolWaitingForUser(
            turn_id="turn-1",
            tool_run_id="tool call with spaces",
            tool_name="reviewed_effect",
            prompt="Approve reviewed_effect?",
        ),
        events.ToolWaitingForUser(
            turn_id="turn-1",
            tool_run_id="tool-call-1",
            tool_name="bad tool name",
            prompt="Approve it?",
        ),
        events.ToolWaitingForUser(
            turn_id="turn-1",
            tool_run_id="tool-call-1",
            tool_name="reviewed_effect",
            prompt="unsafe\nprompt",
        ),
        events.ToolCompleted(
            turn_id="turn-1",
            tool_run_id="tool-call-1",
            tool_name="reviewed_effect",
            success="yes",
        ),
        events.ToolFailed(
            turn_id="turn-1",
            tool_run_id="tool-call-1",
            tool_name="reviewed_effect",
            reason="private\nexception",
        ),
    ],
)
def test_invalid_tool_runtime_events_fail_before_transport(event):
    with pytest.raises(RuntimeCodecError):
        runtime_event_to_message(
            envelope(event),
            message_id="tool-event",
            timestamp_ns=1001,
            negotiated_version=3,
        )


@pytest.mark.parametrize(
    ("event", "expected_type", "expected_body"),
    [
        (
            events.VoiceSpeechStarted(
                conversation_id="voice-conversation",
                stream_id="mic-1",
                trace_id="trace-voice",
                pre_speech_samples=1024,
            ),
            "voice.speech.started",
            {"pre_speech_samples": 1024},
        ),
        (
            events.VoiceTranscriptPartial(
                conversation_id="voice-conversation",
                stream_id="mic-1",
                trace_id="trace-voice",
                text="hello wor",
            ),
            "voice.transcript.partial",
            {"text": "hello wor"},
        ),
        (
            events.VoiceSpeechEnded(
                conversation_id="voice-conversation",
                stream_id="mic-1",
                trace_id="trace-voice",
                reason="silence",
            ),
            "voice.speech.ended",
            {"reason": "silence"},
        ),
        (
            events.VoiceTranscriptFinal(
                conversation_id="voice-conversation",
                stream_id="mic-1",
                trace_id="trace-voice",
                text="hello world",
                provider="provider-secret-must-not-cross-wire",
            ),
            "voice.transcript.final",
            {"text": "hello world"},
        ),
    ],
)
def test_visible_stt_events_have_closed_wire_mapping_without_fake_turn_or_provider(
    event,
    expected_type,
    expected_body,
):
    message = runtime_event_to_message(
        envelope(event, sequence=17),
        message_id="voice-event",
        timestamp_ns=1003,
        negotiated_version=3,
    )

    assert message.type == expected_type
    assert message.turn_id is None
    assert message.conversation_id == "voice-conversation"
    assert message.stream_id == "mic-1"
    assert message.trace_id == "trace-voice"
    assert message.seq == 17
    assert message.body == expected_body
    assert "provider-secret-must-not-cross-wire" not in repr(message)

    frames = encode_message(message)
    assert frames[0] == b"ZARA/1"
    assert len(frames) == 2


def test_runtime_event_label_and_python_type_are_not_implicitly_serialized():
    event = events.AssistantDelta(
        turn_id="t1",
        conversation_id="c1",
        label="provider-secret-label",
        text="safe",
    )

    message = runtime_event_to_message(
        envelope(event),
        message_id="evt-2",
        timestamp_ns=1000,
        negotiated_version=3,
    )

    assert message.body == {"text": "safe"}
    assert "provider-secret-label" not in repr(message)
    assert "AssistantDelta" not in repr(message.body)


def test_unsupported_runtime_event_fails_closed_without_reflection_fallback():
    with pytest.raises(RuntimeCodecError, match="unsupported runtime event"):
        runtime_event_to_message(
            envelope(events.RuntimeStarted()),
            message_id="evt-3",
            timestamp_ns=1001,
            negotiated_version=3,
        )


def test_internal_exception_wire_error_is_sanitized():
    error = RuntimeError(
        "secret token=abc123 route=\\xff\\x00 path=/home/unseen/private/config.toml"
    )

    message = protocol_error_from_exception(
        error,
        message_id="err-1",
        reply_to="req-123",
        timestamp_ns=1002,
    )

    assert message.type == "protocol.error"
    assert message.reply_to == "req-123"
    assert message.body == {
        "code": "internal_error",
        "message": "internal server error",
        "retryable": False,
    }
    serialized = repr(message)
    assert "abc123" not in serialized
    assert "/home/unseen" not in serialized
    assert "\\xff" not in serialized


def tool_event_message(event: events.RuntimeEvent) -> ProtocolMessage:
    message = runtime_event_to_message(
        envelope(event, sequence=12),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=3,
    )
    return dataclasses.replace(
        message,
        session_id="session-1",
        turn_id=message.turn_id or "turn-1",
    )


def test_max_tool_result_chars_is_pinned_identically_across_protocol_layers():
    assert zara_protocol.MAX_TOOL_RESULT_CHARS == 280
    assert zara_protocol.MAX_TOOL_RESULT_CHARS == events.MAX_TOOL_RESULT_CHARS


@pytest.mark.parametrize(
    "event",
    [
        events.ToolCompleted(
            turn_id="turn-1",
            conversation_id="conversation-1",
            tool_run_id="tool-call-1",
            tool_name="reviewed_effect",
            success=True,
            result="result-1\nsecond line",
        ),
        events.ToolFailed(
            turn_id="turn-1",
            conversation_id="conversation-1",
            tool_run_id="tool-call-1",
            tool_name="reviewed_effect",
            reason="tool execution failed",
            result="failure-1\nsecond line",
        ),
    ],
)
def test_tool_result_payload_survives_full_wire_round_trip(event):
    frames = encode_message(tool_event_message(event))
    decoded = decode_message(frames)

    assert decoded.message.body["result"] == event.result

    republished = dataclasses.replace(
        event, result=decoded.message.body["result"]
    )
    assert republished == event


def test_tool_result_payload_truncates_at_the_in_process_bound_when_encoded():
    event = events.ToolCompleted(
        turn_id="turn-1",
        conversation_id="conversation-1",
        tool_run_id="tool-call-1",
        tool_name="reviewed_effect",
        success=True,
        result="x" * (events.MAX_TOOL_RESULT_CHARS + 500),
    )
    message = runtime_event_to_message(
        envelope(event),
        message_id="tool-event",
        timestamp_ns=1001,
        negotiated_version=3,
    )

    assert event.result == "x" * events.MAX_TOOL_RESULT_CHARS
    assert message.body["result"] == "x" * events.MAX_TOOL_RESULT_CHARS


def test_old_format_tool_frames_without_result_still_validate():
    old_completed_body = {
        "type": "tool.completed",
        "id": "evt-old-1",
        "timestamp_ns": 1,
        "payload_count": 0,
        "session_id": "session-1",
        "conversation_id": "conversation-1",
        "turn_id": "turn-1",
        "seq": 4,
        "body": {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "success": True,
        },
    }
    old_failed_body = {
        "type": "tool.failed",
        "id": "evt-old-2",
        "timestamp_ns": 2,
        "payload_count": 0,
        "session_id": "session-1",
        "conversation_id": "conversation-1",
        "turn_id": "turn-1",
        "seq": 5,
        "body": {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "reason": "tool execution failed",
        },
    }

    completed = decode_message([b"ZARA/1", json.dumps(old_completed_body).encode("utf-8")])
    failed = decode_message([b"ZARA/1", json.dumps(old_failed_body).encode("utf-8")])

    assert completed.message.body == old_completed_body["body"]
    assert failed.message.body == old_failed_body["body"]


@pytest.mark.parametrize(
    "body",
    [
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "success": True,
            "result": "x" * 281,
        },
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "success": True,
            "result": 7,
        },
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "success": True,
            "result": None,
        },
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "success": True,
            "arguments": {"secret": "value"},
        },
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "reason": "tool execution failed",
            "result": "y" * 281,
        },
        {
            "tool_run_id": "tool-call-1",
            "tool_name": "reviewed_effect",
            "reason": "tool execution failed",
            "result": ["not", "a", "string"],
        },
    ],
)
def test_wire_rejects_oversized_non_string_or_unknown_tool_result_fields(body):
    message_type = "tool.completed" if "success" in body else "tool.failed"
    message = dataclasses.replace(
        tool_event_message(
            events.ToolCompleted(
                turn_id="turn-1",
                conversation_id="conversation-1",
                tool_run_id="tool-call-1",
                tool_name="reviewed_effect",
            )
        ),
        type=message_type,
        body=body,
    )

    with pytest.raises(ProtocolValidationError):
        encode_message(message)


def test_approval_policy_fetch_maps_without_body_policy():
    message = protocol_message(
        "approval.policy",
        conversation_id="conv-11",
        body={},
    )

    command = command_from_message(message)

    assert command == FetchChatApprovalPolicy(
        request_id="req-123",
        conversation_id="conv-11",
    )


def test_approval_policy_set_maps_and_preserves_ids():
    message = protocol_message(
        "approval.policy",
        conversation_id="conv-11",
        body={"policy": "allow_all"},
    )

    command = command_from_message(message)

    assert command == SetChatApprovalPolicy(
        request_id="req-123",
        conversation_id="conv-11",
        policy="allow_all",
    )


@pytest.mark.parametrize("body", [{"policy": "chaos"}, {"policy": 3}, {"policy": None, "extra": 1}])
def test_approval_policy_rejects_malformed_bodies(body):
    message = protocol_message(
        "approval.policy",
        conversation_id="conv-11",
        body=body,
    )

    with pytest.raises(RuntimeCodecError):
        command_from_message(message)


def test_approval_policy_requires_conversation_id():
    message = protocol_message("approval.policy", body={})

    with pytest.raises(RuntimeCodecError):
        command_from_message(message)


def test_approval_allow_always_maps_with_optional_run_id():
    message = protocol_message(
        "approval.always",
        conversation_id="conv-12",
        body={"tool_name": "bash", "tool_run_id": "call-7"},
    )

    command = command_from_message(message)

    assert command == AllowToolAlways(
        request_id="req-123",
        conversation_id="conv-12",
        tool_name="bash",
        tool_run_id="call-7",
    )

    minimal = command_from_message(
        protocol_message("approval.always", conversation_id="conv-12", body={"tool_name": "bash"})
    )
    assert minimal == AllowToolAlways(
        request_id="req-123",
        conversation_id="conv-12",
        tool_name="bash",
        tool_run_id=None,
    )


def test_approval_allow_always_requires_conversation_and_tool_names():
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("approval.always", body={"tool_name": "bash"})
        )
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message("approval.always", conversation_id="conv-12", body={})
        )


def test_approval_always_clear_maps_to_revocation_command():
    message = protocol_message(
        "approval.always.clear",
        conversation_id="conv-12",
        body={"tool_name": "bash"},
    )

    command = command_from_message(message)

    assert command == ClearToolAlways(
        request_id="req-123",
        conversation_id="conv-12",
        tool_name="bash",
    )


def test_approval_always_clear_requires_conversation_and_tool_names():
    with pytest.raises(RuntimeCodecError, match="conversation_id"):
        command_from_message(
            protocol_message("approval.always.clear", body={"tool_name": "bash"})
        )
    with pytest.raises(RuntimeCodecError, match="missing required fields"):
        command_from_message(
            protocol_message("approval.always.clear", conversation_id="conv-12", body={})
        )
    with pytest.raises(RuntimeCodecError, match="tool_name"):
        command_from_message(
            protocol_message(
                "approval.always.clear", conversation_id="conv-12", body={"tool_name": "  "}
            )
        )


def test_approval_always_clear_rejects_unknown_body_fields():
    with pytest.raises(RuntimeCodecError, match="contains unknown fields"):
        command_from_message(
            protocol_message(
                "approval.always.clear",
                conversation_id="conv-12",
                body={"tool_name": "bash", "tool_run_id": "call-7"},
            )
        )


def test_approval_inputs_maps_to_fetch_command():
    message = protocol_message("approval.inputs", body={"tool_run_id": "call-9"})

    command = command_from_message(message)

    assert command == FetchApprovalInputs(request_id="req-123", tool_run_id="call-9")
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("approval.inputs", body={}))


def test_file_access_fetch_maps_without_body_mode():
    message = protocol_message("file.access", conversation_id="conv-21", body={})

    command = command_from_message(message)

    assert command == FetchFileAccess(request_id="req-123", conversation_id="conv-21")


def test_file_access_set_maps_and_validates_mode():
    message = protocol_message("file.access", conversation_id="conv-21", body={"mode": "readonly"})

    command = command_from_message(message)

    assert command == SetFileAccess(request_id="req-123", conversation_id="conv-21", mode="readonly")
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("file.access", conversation_id="conv-21", body={"mode": "chaos"}))
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("file.access", body={"mode": "ask"}))
