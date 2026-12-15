from __future__ import annotations

import json

import pytest

from zara.agent.context import ContextUsageSnapshot
from zara.protocol import (
    CLIENT_MESSAGE_TYPES,
    ProtocolMessage,
    ProtocolValidationError,
    SERVER_MESSAGE_TYPES,
    decode_message,
    encode_message,
)
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    context_usage_body,
    context_usage_from_wire,
)
from zara.runtime.commands import (
    CompactContext,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchContextUsage,
    SetContextAutoCompact,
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


SNAPSHOT = ContextUsageSnapshot(
    used_tokens=1234,
    budget_tokens=8000,
    auto_compact=True,
    auto_compact_threshold=0.5,
    compaction_supported=True,
    active_conversation_id="conv-7",
)


def test_context_usage_message_types_are_registered_on_the_closed_sets():
    assert {"context.usage", "context.compact", "context.compaction"} <= CLIENT_MESSAGE_TYPES
    assert {
        "context.usage.ok",
        "context.compact.ok",
        "context.compaction.ok",
    } <= SERVER_MESSAGE_TYPES


def test_context_usage_request_round_trips_with_session_correlation_only():
    message = protocol_message("context.usage", session_id="session-1")
    decoded = decode_message(encode_message(message))
    assert decoded.message.type == "context.usage"
    assert decoded.message.session_id == "session-1"
    assert decoded.message.body is None


def test_context_compact_requires_conversation_correlation():
    decode_message(encode_message(
        protocol_message("context.compact", session_id="session-1", conversation_id="conv-7")
    ))
    with pytest.raises(ProtocolValidationError):
        encode_message(protocol_message("context.compact", session_id="session-1"))


def test_context_compaction_rejects_invalid_bodies_and_correlation():
    encode_message(protocol_message(
        "context.compaction", session_id="session-1", body={"auto_compact": True}
    ))
    with pytest.raises(ProtocolValidationError):
        encode_message(protocol_message(
            "context.compaction",
            session_id="session-1",
            body={"auto_compact": True, "chaos": 1},
        ))
    with pytest.raises(ProtocolValidationError):
        encode_message(protocol_message(
            "context.compaction", session_id="session-1", body={"auto_compact": "yes"}
        ))
    with pytest.raises(ProtocolValidationError):
        encode_message(protocol_message(
            "context.compaction",
            session_id="session-1",
            conversation_id="conv-7",
            body={"auto_compact": True},
        ))


def _snapshot_body() -> dict:
    return {
        "used_tokens": 1234,
        "budget_tokens": 8000,
        "auto_compact": True,
        "auto_compact_threshold_pct": 50,
        "compaction_supported": True,
        "active_conversation_id": "conv-7",
    }


def test_context_usage_ok_response_body_is_closed_and_bounded():
    encode_message(protocol_message(
        "context.usage.ok",
        session_id="session-1",
        reply_to="req-123",
        body=_snapshot_body(),
    ))
    for mutation in (
        {"used_tokens": -1},
        {"budget_tokens": True},
        {"auto_compact_threshold_pct": 150},
        {"auto_compact_threshold_pct": "half"},
        {"compaction_supported": 1},
        {"active_conversation_id": "x" * 200},
        {"chaos": 1},
    ):
        body = _snapshot_body()
        body.update(mutation)
        with pytest.raises(ProtocolValidationError):
            encode_message(protocol_message(
                "context.usage.ok",
                session_id="session-1",
                reply_to="req-123",
                body=body,
            ))


def test_context_compact_ok_response_requires_reply_and_change_counts():
    body = _snapshot_body()
    body.update({"changed": True, "before_tokens": 9000, "after_tokens": 1234})
    encode_message(protocol_message(
        "context.compact.ok",
        session_id="session-1",
        reply_to="req-123",
        conversation_id="conv-7",
        body=body,
    ))
    with pytest.raises(ProtocolValidationError):
        encode_message(protocol_message(
            "context.compact.ok",
            session_id="session-1",
            reply_to="req-123",
            body=body,
        ))


@pytest.mark.parametrize(
    "message_type,kwargs,expected",
    [
        (
            "context.usage",
            {"conversation_id": "conv-7"},
            FetchContextUsage(request_id="req-123", conversation_id="conv-7"),
        ),
        (
            "context.usage",
            {},
            FetchContextUsage(request_id="req-123", conversation_id=None),
        ),
        (
            "context.compact",
            {"conversation_id": "conv-7"},
            CompactContext(request_id="req-123", conversation_id="conv-7"),
        ),
        (
            "context.compaction",
            {"body": {"auto_compact": False}},
            SetContextAutoCompact(request_id="req-123", enabled=False),
        ),
    ],
)
def test_context_commands_map_onto_the_runtime_vocabulary(message_type, kwargs, expected):
    message = protocol_message(message_type, session_id="session-1", **kwargs)
    assert command_from_message(message) == expected


@pytest.mark.parametrize(
    "message_type,kwargs",
    [
        ("context.compact", {}),
        ("context.compact", {"conversation_id": "   "}),
        ("context.compaction", {"body": {}}),
        ("context.compaction", {"body": {"auto_compact": 1}}),
        ("context.usage", {"body": {"chaos": 1}}),
    ],
)
def test_context_commands_fail_closed_on_invalid_input(message_type, kwargs):
    message = protocol_message(message_type, session_id="session-1", **kwargs)
    with pytest.raises((RuntimeCodecError, ProtocolValidationError, ValueError)):
        command_from_message(message)


def test_usage_receipt_projects_to_the_closed_wire_body():
    receipt = ContextUsageReceipt(request_id="req-123", snapshot=SNAPSHOT)
    body = context_usage_body(receipt)
    assert body == _snapshot_body()
    assert context_usage_from_wire(body) == SNAPSHOT


def test_compacted_receipt_projects_change_counts():
    receipt = ContextCompactedReceipt(
        request_id="req-123",
        snapshot=SNAPSHOT,
        changed=True,
        before_tokens=9000,
        after_tokens=1234,
    )
    body = context_usage_body(receipt)
    assert body["changed"] is True
    assert body["before_tokens"] == 9000
    assert body["after_tokens"] == 1234
    assert context_usage_from_wire(body) == SNAPSHOT


def test_auto_compact_receipt_round_trips_the_snapshot():
    receipt = ContextAutoCompactReceipt(request_id="req-9", snapshot=SNAPSHOT)
    assert context_usage_from_wire(context_usage_body(receipt)) == SNAPSHOT


def test_wire_snapshot_reconstruction_rejects_bad_payloads():
    good = _snapshot_body()
    for mutation in (
        {"used_tokens": -5},
        {"auto_compact_threshold_pct": 200},
        {"compaction_supported": None},
        {"active_conversation_id": 12},
        {"extra": True},
    ):
        body = dict(good)
        body.update(mutation)
        with pytest.raises((RuntimeCodecError, ProtocolValidationError, ValueError)):
            context_usage_from_wire(body)
    with pytest.raises((RuntimeCodecError, ProtocolValidationError, ValueError)):
        context_usage_from_wire({})
    assert json.dumps(good)
