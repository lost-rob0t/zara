from __future__ import annotations

import dataclasses
import queue

import pytest
import zmq

from zara.protocol import ProtocolMessage, decode_message, encode_message
from zara.protocol_runtime import runtime_event_to_message
from zara.runtime import events
from zara.runtime.bridge import EventEnvelope
from zara.zmq_transport import TransportConfig, ZmqZaraClient

SESSION_ID = "session-1"
TURN_ID = "turn-1"
CONVERSATION_ID = "conversation-1"
TOOL_RUN_ID = "tool-call-1"
TOOL_NAME = "reviewed_effect"


def envelope(event: events.RuntimeEvent, *, sequence: int = 7) -> EventEnvelope:
    return EventEnvelope(sequence=sequence, occurred_at=12.5, event=event)


def wire_message(event: events.RuntimeEvent) -> ProtocolMessage:
    message = runtime_event_to_message(
        envelope(event), message_id="event-1", timestamp_ns=1, negotiated_version=3
    )
    return dataclasses.replace(message, session_id=SESSION_ID)


def published_event(zmq_client: ZmqZaraClient, message: ProtocolMessage):
    subscription = zmq_client.subscribe(maxsize=1)
    try:
        zmq_client._publish_runtime_event(message)
        return subscription.get(timeout=0.05).event
    except queue.Empty:
        pytest.fail("ZmqZaraClient dropped the tool event instead of publishing it")


@pytest.mark.parametrize(
    ("message_type", "extra_body", "expected_event"),
    [
        (
            "tool.completed",
            {
                "tool_run_id": TOOL_RUN_ID,
                "tool_name": TOOL_NAME,
                "success": True,
                "result": "42\nmulti-line result",
            },
            events.ToolCompleted(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                success=True,
                result="42\nmulti-line result",
            ),
        ),
        (
            "tool.failed",
            {
                "tool_run_id": TOOL_RUN_ID,
                "tool_name": TOOL_NAME,
                "reason": "tool execution failed",
                "result": "boom detail",
            },
            events.ToolFailed(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                reason="tool execution failed",
                result="boom detail",
            ),
        ),
    ],
)
def test_result_payload_decode_carries_bounded_content(message_type, extra_body, expected_event):
    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type=message_type,
                id="event-1",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=9,
                body=extra_body,
            ),
        )
        assert event == expected_event
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


def test_inputs_preview_decode_carries_the_tool_started_preview():
    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type="tool.started",
                id="event-2",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=10,
                body={
                    "tool_run_id": TOOL_RUN_ID,
                    "tool_name": TOOL_NAME,
                    "inputs": "path=notes.txt, content=hello",
                },
            ),
        )
        assert event == events.ToolStarted(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            inputs="path=notes.txt, content=hello",
        )
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


def test_diff_decode_carries_the_tool_completed_diff():
    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type="tool.completed",
                id="event-3",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=11,
                body={
                    "tool_run_id": TOOL_RUN_ID,
                    "tool_name": TOOL_NAME,
                    "success": True,
                    "result": "Edited notes.txt",
                    "diff": "-old\n+new",
                },
            ),
        )
        assert event == events.ToolCompleted(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            success=True,
            result="Edited notes.txt",
            diff="-old\n+new",
        )
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


def test_assistant_thought_decode_carries_the_reasoning_delta():
    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type="assistant.thought",
                id="event-4",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=12,
                body={"text": "Considering the layout first."},
            ),
        )
        assert event == events.ReasoningDelta(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            text="Considering the layout first.",
        )
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


@pytest.mark.parametrize(
    "result_value",
    [
        pytest.param(None, id="none"),
        pytest.param(123, id="non-string"),
        pytest.param(["not", "a", "string"], id="list"),
    ],
)
@pytest.mark.parametrize("message_type", ["tool.completed", "tool.failed"])
def test_malformed_result_values_decode_to_the_in_process_default(message_type, result_value):
    base_body = {
        "tool_run_id": TOOL_RUN_ID,
        "tool_name": TOOL_NAME,
    }
    if message_type == "tool.completed":
        base_body["success"] = True
        expected = events.ToolCompleted(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            success=True,
        )
    else:
        base_body["reason"] = "tool execution failed"
        expected = events.ToolFailed(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            reason="tool execution failed",
        )
    base_body["result"] = result_value

    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type=message_type,
                id="event-1",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=9,
                body=base_body,
            ),
        )
        assert event == expected
        assert event.result == ""
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


@pytest.mark.parametrize("message_type", ["tool.completed", "tool.failed"])
def test_absent_result_field_from_an_old_peer_decodes_to_the_default(message_type):
    base_body = {
        "tool_run_id": TOOL_RUN_ID,
        "tool_name": TOOL_NAME,
    }
    if message_type == "tool.completed":
        base_body["success"] = True
        expected = events.ToolCompleted(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            success=True,
        )
    else:
        base_body["reason"] = "tool execution failed"
        expected = events.ToolFailed(
            turn_id=TURN_ID,
            conversation_id=CONVERSATION_ID,
            tool_run_id=TOOL_RUN_ID,
            tool_name=TOOL_NAME,
            reason="tool execution failed",
        )

    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type=message_type,
                id="event-1",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=9,
                body=base_body,
            ),
        )
        assert event == expected
        assert event.result == ""
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


@pytest.mark.parametrize("message_type", ["tool.completed", "tool.failed"])
def test_oversized_result_decode_truncates_to_the_shared_bound(message_type):
    oversized = "x" * (events.MAX_TOOL_RESULT_CHARS + 400)
    base_body = {
        "tool_run_id": TOOL_RUN_ID,
        "tool_name": TOOL_NAME,
        "result": oversized,
    }
    if message_type == "tool.completed":
        base_body["success"] = True
        expected_result = "x" * events.MAX_TOOL_RESULT_CHARS
    else:
        base_body["reason"] = "tool execution failed"
        expected_result = "x" * events.MAX_TOOL_RESULT_CHARS

    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        event = published_event(
            zmq_client,
            ProtocolMessage(
                type=message_type,
                id="event-1",
                timestamp_ns=1,
                payload_count=0,
                session_id=SESSION_ID,
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                seq=9,
                body=base_body,
            ),
        )
        assert event.result == expected_result
        assert len(event.result) == events.MAX_TOOL_RESULT_CHARS
    finally:
        zmq_client.close(timeout=0.1)
        context.term()


@pytest.mark.parametrize(
    ("event", "expected_event"),
    [
        (
            events.ToolCompleted(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                success=True,
                result="round trip payload\nwith newline",
            ),
            events.ToolCompleted(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                success=True,
                result="round trip payload\nwith newline",
            ),
        ),
        (
            events.ToolFailed(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                reason="tool execution failed",
                result="failure payload",
            ),
            events.ToolFailed(
                turn_id=TURN_ID,
                conversation_id=CONVERSATION_ID,
                tool_run_id=TOOL_RUN_ID,
                tool_name=TOOL_NAME,
                reason="tool execution failed",
                result="failure payload",
            ),
        ),
    ],
)
def test_full_encode_decode_publish_round_trip_preserves_result(event, expected_event):
    context = zmq.Context()
    zmq_client = ZmqZaraClient(
        "inproc://tool-result-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    try:
        frames = encode_message(wire_message(event))
        decoded = decode_message(frames)

        published = published_event(zmq_client, decoded.message)

        assert published == expected_event
        assert published.result == event.result
    finally:
        zmq_client.close(timeout=0.1)
        context.term()
