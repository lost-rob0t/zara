from __future__ import annotations

import queue

import pytest
import zmq

from zara.protocol import ProtocolMessage
from zara.protocol_runtime import runtime_event_to_message
from zara.runtime import events
from zara.runtime.bridge import EventEnvelope
from zara.zmq_transport import TransportConfig, ZmqZaraClient


def test_client_publishes_turn_completed_as_agent_completed_event():
    context = zmq.Context()
    client = ZmqZaraClient(
        "inproc://turn-completed-client-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=1)

    try:
        client._publish_runtime_event(
            ProtocolMessage(
                type="turn.completed",
                id="event-1",
                timestamp_ns=1,
                payload_count=0,
                turn_id="turn-1",
                conversation_id="conversation-1",
                seq=9,
                body={"success": True},
            )
        )

        envelope = subscription.get(timeout=0.05)
        assert envelope.event == events.AgentCompleted(
            turn_id="turn-1",
            conversation_id="conversation-1",
            success=True,
        )
    except queue.Empty:
        pytest.fail("ZmqZaraClient dropped turn.completed instead of publishing AgentCompleted")
    finally:
        client.close(timeout=0.1)
        context.term()


def test_client_publishes_failure_completion_reason_as_agent_failed_reason():
    context = zmq.Context()
    client = ZmqZaraClient(
        "inproc://turn-completed-failure-reason-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=1)

    try:
        client._publish_runtime_event(
            ProtocolMessage(
                type="turn.completed",
                id="event-2",
                timestamp_ns=1,
                payload_count=0,
                turn_id="turn-2",
                conversation_id="conversation-1",
                seq=9,
                body={"success": False, "reason": "rate limit reached"},
            )
        )

        envelope = subscription.get(timeout=0.05)
        assert envelope.event == events.AgentFailed(
            turn_id="turn-2",
            conversation_id="conversation-1",
            reason="rate limit reached",
        )
    except queue.Empty:
        pytest.fail("ZmqZaraClient dropped turn.completed instead of publishing AgentFailed")
    finally:
        client.close(timeout=0.1)
        context.term()


def test_legacy_failure_completion_without_reason_still_decodes():
    context = zmq.Context()
    client = ZmqZaraClient(
        "inproc://turn-completed-legacy-failure-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=1)

    try:
        client._publish_runtime_event(
            ProtocolMessage(
                type="turn.completed",
                id="event-3",
                timestamp_ns=1,
                payload_count=0,
                turn_id="turn-3",
                conversation_id="conversation-3",
                seq=9,
                body={"success": False},
            )
        )

        envelope = subscription.get(timeout=0.05)
        assert envelope.event == events.AgentFailed(
            turn_id="turn-3",
            conversation_id="conversation-3",
            reason="",
        )
    except queue.Empty:
        pytest.fail("ZmqZaraClient dropped turn.completed instead of publishing AgentFailed")
    finally:
        client.close(timeout=0.1)
        context.term()


def test_failure_reason_survives_the_full_wire_round_trip():
    message = runtime_event_to_message(
        EventEnvelope(
            sequence=7,
            occurred_at=12.5,
            event=events.AgentFailed(
                turn_id="turn-4",
                conversation_id="conversation-4",
                reason="rate limit reached",
            ),
        ),
        message_id="evt-4",
        timestamp_ns=999,
        negotiated_version=3,
    )
    assert message.type == "turn.completed"
    assert message.body == {"success": False, "reason": "rate limit reached"}

    context = zmq.Context()
    client = ZmqZaraClient(
        "inproc://turn-completed-round-trip-test",
        context=context,
        config=TransportConfig(linger_ms=0, request_timeout=0.1),
    )
    subscription = client.subscribe(maxsize=1)

    try:
        client._publish_runtime_event(message)

        envelope = subscription.get(timeout=0.05)
        assert envelope.event == events.AgentFailed(
            turn_id="turn-4",
            conversation_id="conversation-4",
            reason="rate limit reached",
        )
    except queue.Empty:
        pytest.fail("ZmqZaraClient dropped turn.completed instead of publishing AgentFailed")
    finally:
        client.close(timeout=0.1)
        context.term()
