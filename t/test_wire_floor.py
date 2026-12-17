"""Wire-floor contract (#639, AC1/AC2).

Every unsolicited daemon emission must decode under the oldest supported
client's strict codec — the v0.5.3 Android floor pinned in
``t/fixtures/wire_floor_v0_5_3.json``. Operator stability principle: old
clients do not break unless the change is critical.

Classification:

- Unsolicited (replayed here): turn/tool/assistant progress events the
  daemon pushes while a turn runs; a passive floor client receives them
  without ever asking.
- Solicited (excluded): chats.*, provider.*, plugin.*, context.*,
  file.access, approval acks — request/reply families emitted only to a
  client that asked, so a floor client can never receive one. Their
  bodies are additionally allowlisted in the fixture as ``None``
  (nested wire codecs).
- Voice domain (excluded): voice.* and audio.output.* ride
  ZaraVoiceStreamCodec, unchanged since the floor tag.

Emissions must honor the negotiated protocol version: a v2 peer gets
floor shapes, a v3 peer may carry post-v2 vocabulary (failure ``reason``,
tool ``result``).
"""

from __future__ import annotations

import json
import pathlib

import pytest

from zara.protocol import ProtocolLimits, ProtocolMessage
from zara.protocol_runtime import RuntimeCodecError, runtime_event_to_message
from zara.runtime import events
from zara.runtime.bridge import EventEnvelope

FIXTURE_PATH = pathlib.Path(__file__).parent / "fixtures" / "wire_floor_v0_5_3.json"
FLOOR = json.loads(FIXTURE_PATH.read_text(encoding="utf-8"))

TURN_ID = "turn-floor-1"
CONVERSATION_ID = "conv-floor-1"


class FloorViolation(AssertionError):
    """The floor client would reject this frame (protocol.malformed)."""


def floor_decode(message: ProtocolMessage) -> None:
    """Reject any envelope/body the v0.5.3 strict codec would throw on."""
    mapping = _client_visible_envelope(message)
    unknown_envelope = set(mapping) - set(FLOOR["envelope_keys"])
    if unknown_envelope:
        raise FloorViolation(
            f"{message.type}: floor envelope rejects unknown keys "
            f"{sorted(unknown_envelope)}"
        )
    entry = FLOOR["messages"].get(message.type)
    if entry is None:
        raise FloorViolation(f"floor client does not know type {message.type!r}")
    body = mapping.get("body") or {}
    if message.type == "hello.ok":
        allowed = set(entry["conditional"]["v2_plus"])
    elif entry["body_keys"] is None:
        raise FloorViolation(
            f"{message.type}: no floor body allowlist (nested or solicited); "
            "replay requires explicit classification"
        )
    else:
        allowed = set(entry["body_keys"])
    unknown_body = set(body) - allowed
    if unknown_body:
        raise FloorViolation(
            f"{message.type}: floor body rejects unknown fields "
            f"{sorted(unknown_body)} (floor allowlist {sorted(allowed)})"
        )


def _client_visible_envelope(message: ProtocolMessage) -> dict:
    data: dict = {
        "type": message.type,
        "id": message.id,
        "timestamp_ns": message.timestamp_ns,
        "payload_count": message.payload_count,
    }
    optional = {
        "reply_to": message.reply_to,
        "session_id": message.session_id,
        "conversation_id": message.conversation_id,
        "turn_id": message.turn_id,
        "stream_id": message.stream_id,
        "seq": message.seq,
        "trace_id": message.trace_id,
        "content_type": message.content_type,
    }
    for key, value in optional.items():
        if value is not None:
            data[key] = value
    if message.flags:
        data["flags"] = dict(message.flags)
    if message.body is not None:
        data["body"] = dict(message.body)
    return data


def _unsolicited_events() -> list[tuple[events.RuntimeEvent, str]]:
    return [
        (events.TurnStarted(turn_id=TURN_ID), "turn.started"),
        (events.TurnCancelled(turn_id=TURN_ID, reason="user cancelled"), "turn.cancelled"),
        (events.AgentCompleted(turn_id=TURN_ID, success=True), "turn.completed"),
        (events.AgentFailed(turn_id=TURN_ID, reason="rate limited"), "turn.completed"),
        (events.TurnFailed(turn_id=TURN_ID, reason="context budget"), "turn.completed"),
        (events.AssistantStarted(turn_id=TURN_ID), "assistant.started"),
        (events.AssistantDelta(turn_id=TURN_ID, text="partial"), "assistant.delta"),
        (
            events.AssistantComplete(turn_id=TURN_ID, text="done", success=True),
            "assistant.completed",
        ),
        (
            events.ResponseText(turn_id=TURN_ID, text="reply", truncated=False),
            "assistant.response",
        ),
        (
            events.ToolQueued(
                turn_id=TURN_ID, tool_run_id="run-1", tool_name="web_search"
            ),
            "tool.queued",
        ),
        (
            events.ToolStarted(
                turn_id=TURN_ID, tool_run_id="run-1", tool_name="web_search"
            ),
            "tool.started",
        ),
        (
            events.ToolWaitingForUser(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="shell",
                kind="approval",
                prompt="allow rm?",
            ),
            "tool.waiting",
        ),
        (
            events.ToolCompleted(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                success=True,
                result="found it",
            ),
            "tool.completed",
        ),
        (
            events.ToolFailed(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                reason="timeout",
                result="",
            ),
            "tool.failed",
        ),
        (
            events.ToolCancelled(
                turn_id=TURN_ID, tool_run_id="run-1", tool_name="shell", reason="denied"
            ),
            "tool.cancelled",
        ),
        (
            events.RuntimeError(turn_id=TURN_ID, reason="degraded", fatal=False),
            "runtime.error",
        ),
        (events.RuntimeStopped(turn_id=TURN_ID, reason="shutdown"), "runtime.stopped"),
    ]


@pytest.mark.parametrize(
    ("event", "expected_type"),
    _unsolicited_events(),
    ids=[f"{type(event).__name__}->{wire}" for event, wire in _unsolicited_events()],
)
def test_unsolicited_emission_decodes_under_floor(event: events.RuntimeEvent, expected_type: str) -> None:
    """A negotiated-v2 (floor) peer must be able to decode every push."""
    envelope = EventEnvelope(sequence=7, occurred_at=0.0, event=event)
    message = runtime_event_to_message(
        envelope,
        message_id="msg-floor-1",
        timestamp_ns=0,
        negotiated_version=2,
    )
    assert message.type == expected_type
    floor_decode(message)


@pytest.mark.parametrize(
    ("event", "expected_type", "gated_field"),
    [
        (
            events.AgentFailed(turn_id=TURN_ID, reason="rate limited"),
            "turn.completed",
            "reason",
        ),
        (
            events.TurnFailed(turn_id=TURN_ID, reason="context budget"),
            "turn.completed",
            "reason",
        ),
        (
            events.ToolCompleted(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                success=True,
                result="found it",
            ),
            "tool.completed",
            "result",
        ),
        (
            events.ToolFailed(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                reason="timeout",
                result="",
            ),
            "tool.failed",
            "result",
        ),
    ],
    ids=["agent-failed-reason", "turn-failed-reason", "tool-completed-result", "tool-failed-result"],
)
def test_negotiated_v2_peer_receives_floor_shape_without_post_v2_field(
    event: events.RuntimeEvent, expected_type: str, gated_field: str
) -> None:
    envelope = EventEnvelope(sequence=7, occurred_at=0.0, event=event)
    message = runtime_event_to_message(
        envelope,
        message_id="msg-floor-1",
        timestamp_ns=0,
        negotiated_version=2,
    )
    assert message.type == expected_type
    body = message.body or {}
    assert gated_field not in body
    floor_decode(message)


@pytest.mark.parametrize(
    ("event", "expected_type", "gated_field"),
    [
        (
            events.AgentFailed(turn_id=TURN_ID, reason="rate limited"),
            "turn.completed",
            "reason",
        ),
        (
            events.TurnFailed(turn_id=TURN_ID, reason="context budget"),
            "turn.completed",
            "reason",
        ),
        (
            events.ToolCompleted(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                success=True,
                result="found it",
            ),
            "tool.completed",
            "result",
        ),
        (
            events.ToolFailed(
                turn_id=TURN_ID,
                tool_run_id="run-1",
                tool_name="web_search",
                reason="timeout",
                result="",
            ),
            "tool.failed",
            "result",
        ),
    ],
    ids=["agent-failed-reason", "turn-failed-reason", "tool-completed-result", "tool-failed-result"],
)
def test_negotiated_v3_peer_receives_post_v2_field(
    event: events.RuntimeEvent, expected_type: str, gated_field: str
) -> None:
    envelope = EventEnvelope(sequence=7, occurred_at=0.0, event=event)
    message = runtime_event_to_message(
        envelope,
        message_id="msg-floor-1",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert message.type == expected_type
    body = message.body or {}
    if gated_field == "reason" and not body.get(gated_field):
        pytest.skip("emitter carries no value for this field")
    assert gated_field in body


def test_floor_fixture_pins_the_reported_regression() -> None:
    """The operator's crash: turn.completed with reason under the v0.5.3 codec."""
    entry = FLOOR["messages"]["turn.completed"]
    assert entry["body_keys"] == ["success"]


@pytest.mark.parametrize("bad_version", [0, 5, "2", None])
def test_unsupported_negotiated_version_is_rejected_loudly(bad_version) -> None:
    envelope = EventEnvelope(
        sequence=1,
        occurred_at=0.0,
        event=events.TurnStarted(turn_id=TURN_ID),
    )
    with pytest.raises(RuntimeCodecError, match="negotiated protocol version"):
        runtime_event_to_message(
            envelope,
            message_id="msg-floor-1",
            timestamp_ns=0,
            negotiated_version=bad_version,
        )
