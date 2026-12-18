"""Strict, transport-neutral ZARA/1 application framing.

This module deliberately knows nothing about ZeroMQ sockets, RuntimeHost, or
principal authentication. It validates the application multipart frames that
issue #129 places above ZMTP and fails closed on ambiguous input.
"""

from __future__ import annotations

import json
import re
from dataclasses import dataclass, field
from typing import Any, Mapping, Sequence

from zara import debug_trace


PROTOCOL_MARKER = b"ZARA/1"
# ZARA/1 hello negotiation. v2 added turn_event_wait_ms; v3 added the
# post-v0.5.3 unsolicited vocabulary (turn.completed reason, tool
# result payloads, turn.degraded, assistant.thought); v4 added the
# expandable-activity vocabulary (tool inputs/diff previews, #643).
# Vocabulary newer than a peer's negotiated version must stay off
# the wire (#639).
SUPPORTED_PROTOCOL_VERSIONS = (1, 2, 3, 4)
MAX_PROTOCOL_VERSION = 4
POST_V2_PROTOCOL_VERSION = 3
POST_V3_PROTOCOL_VERSION = 4
AUDIO_INPUT_CONTENT_TYPE = "audio/pcm;codec=pcm_s16le"
AUDIO_INPUT_CODEC = "pcm_s16le"
AUDIO_INPUT_SAMPLE_RATE = 16000
AUDIO_INPUT_CHANNELS = 1
AUDIO_INPUT_FRAME_SAMPLES = 512
AUDIO_INPUT_FRAME_BYTES = AUDIO_INPUT_FRAME_SAMPLES * 2
AUDIO_OUTPUT_CONTENT_TYPE = "audio/pcm;codec=pcm_s16le"
AUDIO_OUTPUT_CODEC = "pcm_s16le"
MAX_CONTEXT_WIRE_TEXT_BYTES = 8192
MAX_TOOL_RESULT_CHARS = 280
MAX_TOOL_INPUTS_CHARS = 1024
MAX_TOOL_INPUTS_BYTES = MAX_TOOL_INPUTS_CHARS * 4
MAX_TOOL_DIFF_CHARS = 4096
IMPORT_UPLOAD_ID_MAX_BYTES = 64
IMPORT_NAME_MAX_BYTES = 256
IMPORT_SHA256_HEX_LENGTH = 64
IMPORT_EXCLUDE_ID_MAX_BYTES = 256
IMPORT_MAX_EXCLUDE_IDS = 500
IMPORT_SOURCE_MAX_BYTES = 128
IMPORT_CHANNEL_ID_MAX_BYTES = 256
IMPORT_UPLOAD_CONTENT_TYPE = "application/octet-stream"
IMPORT_MAX_CHUNK_BYTES = 1024 * 1024
MAX_IMPORT_RESULT_JSON_BYTES = 56_000

IMPORT_CLIENT_MESSAGE_TYPES = frozenset(
    {
        "import.upload.begin",
        "import.upload.chunk",
        "import.upload.commit",
        "import.upload.cancel",
        "import.run",
        "import.forget",
    }
)

IMPORT_SERVER_MESSAGE_TYPES = frozenset(
    {
        "import.upload.accepted",
        "import.upload.chunk.accepted",
        "import.upload.committed",
        "import.upload.cancelled",
        "import.run.completed",
        "import.forget.completed",
    }
)

CLIENT_MESSAGE_TYPES = frozenset(
    {
        "hello",
        "ping",
        "runtime.status",
        "conversation.open",
        "turn.submit",
        "turn.cancel",
        "tool.approve",
        "tool.reject",
        "approval.policy",
        "approval.always",
        "approval.always.clear",
        "approval.inputs",
        "file.access",
        "prolog.query",
        "plugin.catalog",
        "chats.list",
        "chats.read",
        "context.text.acquire",
        "context.text.revoke",
        "context.usage",
        "context.compact",
        "context.compaction",
        "provider.catalog",
        "provider.select",
        "conversation.pin",
        "conversation.pin.fetch",
        "conversation.skills",
        "skill.catalog",
        "capability.snapshot",
        "device.action.accepted",
        "device.action.result",
        "device.action.error",
        *IMPORT_CLIENT_MESSAGE_TYPES,
    }
)

SERVER_MESSAGE_TYPES = frozenset(
    {
        "hello.ok",
        "pong",
        "runtime.status.ok",
        "conversation.opened",
        "turn.accepted",
        "turn.cancel.accepted",
        "turn.started",
        "turn.completed",
        "turn.cancelled",
        "turn.degraded",
        "tool.approve.accepted",
        "tool.reject.accepted",
        "approval.policy.accepted",
        "approval.always.accepted",
        "approval.always.clear.accepted",
        "approval.inputs.accepted",
        "file.access.accepted",
        "prolog.query.completed",
        "plugin.catalog.completed",
        "chats.list.completed",
        "chats.read.completed",
        "context.text.acquired",
        "context.text.revoked",
        "context.usage.ok",
        "context.compact.ok",
        "context.compaction.ok",
        "provider.catalog.completed",
        "provider.selected",
        "conversation.pinned",
        "conversation.pin.snapshot",
        "conversation.skills.accepted",
        "skill.catalog.completed",
        "tool.queued",
        "tool.waiting",
        "tool.started",
        "tool.completed",
        "tool.failed",
        "tool.cancelled",
        "capability.snapshot.ok",
        "device.action.request",
        "device.action.cancel",
        "assistant.started",
        "assistant.delta",
        "assistant.thought",
        "assistant.completed",
        "assistant.response",
        "voice.speech.started",
        "voice.transcript.partial",
        "voice.speech.ended",
        "voice.transcript.final",
        "audio.input.started",
        "audio.input.accepted",
        "audio.input.committed",
        "audio.input.cancelled",
        "audio.output.start",
        "audio.output.chunk",
        "audio.output.done",
        "runtime.error",
        "runtime.stopped",
        "protocol.error",
        *IMPORT_SERVER_MESSAGE_TYPES,
    }
)

RESERVED_MESSAGE_TYPES = frozenset(
    {
        "voice.start",
        "audio.input.start",
        "audio.input.chunk",
        "audio.input.commit",
        "audio.input.cancel",
        "audio.output.start",
        "audio.output.chunk",
        "audio.output.done",
    }
)

KNOWN_MESSAGE_TYPES = CLIENT_MESSAGE_TYPES | SERVER_MESSAGE_TYPES | RESERVED_MESSAGE_TYPES

_ALLOWED_ENVELOPE_KEYS = frozenset(
    {
        "type",
        "id",
        "reply_to",
        "session_id",
        "conversation_id",
        "turn_id",
        "stream_id",
        "seq",
        "timestamp_ns",
        "trace_id",
        "content_type",
        "payload_count",
        "flags",
        "body",
    }
)
_ALLOWED_FLAGS = frozenset({"idempotent", "resume"})
_TYPE_RE = re.compile(r"^[a-z][a-z0-9]*(?:\.[a-z0-9]+)*$")
_AUDIO_INPUT_START_BODY = {
    "codec": AUDIO_INPUT_CODEC,
    "sample_rate": AUDIO_INPUT_SAMPLE_RATE,
    "channels": AUDIO_INPUT_CHANNELS,
    "frame_samples": AUDIO_INPUT_FRAME_SAMPLES,
}
_AUDIO_OUTPUT_START_KEYS = frozenset({"codec", "sample_rate", "channels"})
_VISIBLE_STT_BODY_FIELDS = {
    "voice.speech.started": "pre_speech_samples",
    "voice.transcript.partial": "text",
    "voice.speech.ended": "reason",
    "voice.transcript.final": "text",
}
_TOOL_EVENT_BODY_FIELDS = {
    "tool.queued": frozenset({"tool_run_id", "tool_name"}),
    "tool.waiting": frozenset({"tool_run_id", "tool_name", "kind", "prompt"}),
    "tool.started": frozenset({"tool_run_id", "tool_name"}),
    "tool.completed": frozenset({"tool_run_id", "tool_name", "success"}),
    "tool.failed": frozenset({"tool_run_id", "tool_name", "reason"}),
    "tool.cancelled": frozenset({"tool_run_id", "tool_name", "reason"}),
}
_TOOL_EVENT_OPTIONAL_BODY_FIELDS = {
    "tool.started": frozenset({"inputs"}),
    "tool.completed": frozenset({"result", "diff"}),
    "tool.failed": frozenset({"result"}),
}
_TOOL_NAME_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")
DEVICE_CAPABILITIES = frozenset({"open_app", "open_uri"})
_DEVICE_CAPABILITY_LIMIT = 32
_DEVICE_ACTION_IDEMPOTENCY = frozenset({"at_most_once", "idempotent"})
_DEVICE_ACTION_ERROR_CODES = frozenset(
    {"permission_denied", "unavailable", "invalid_arguments", "failed", "cancelled"}
)


class ZaraProtocolError(ValueError):
    """Base class for local ZARA/1 framing failures."""


class ProtocolVersionError(ZaraProtocolError):
    """The application protocol marker is not the supported major version."""


class ProtocolValidationError(ZaraProtocolError):
    """The ZARA/1 envelope or payload violates the closed schema."""


@dataclass(frozen=True)
class ProtocolLimits:
    max_envelope_bytes: int = 64 * 1024
    max_payload_frames: int = 16
    max_payload_frame_bytes: int = 1024 * 1024
    max_payload_bytes: int = 4 * 1024 * 1024
    max_id_bytes: int = 128
    max_type_bytes: int = 64

    def __post_init__(self) -> None:
        integer_fields = (
            "max_envelope_bytes",
            "max_payload_frames",
            "max_payload_bytes",
            "max_payload_frame_bytes",
            "max_id_bytes",
            "max_type_bytes",
        )
        for name in integer_fields:
            value = getattr(self, name)
            if type(value) is not int or value < 0:
                raise ValueError(f"{name} must be a non-negative integer")
        if self.max_envelope_bytes == 0:
            raise ValueError("max_envelope_bytes must be greater than zero")
        if self.max_payload_frame_bytes == 0:
            raise ValueError("max_payload_frame_bytes must be greater than zero")
        if self.max_payload_bytes == 0:
            raise ValueError("max_payload_bytes must be greater than zero")
        if self.max_id_bytes == 0:
            raise ValueError("max_id_bytes must be greater than zero")
        if self.max_type_bytes == 0:
            raise ValueError("max_type_bytes must be greater than zero")


@dataclass(frozen=True)
class ProtocolMessage:
    type: str
    id: str
    timestamp_ns: int
    payload_count: int
    reply_to: str | None = None
    session_id: str | None = None
    conversation_id: str | None = None
    turn_id: str | None = None
    stream_id: str | None = None
    seq: int | None = None
    trace_id: str | None = None
    content_type: str | None = None
    flags: Mapping[str, bool] = field(default_factory=dict)
    body: Mapping[str, Any] | None = None


@dataclass(frozen=True)
class DecodedMessage:
    message: ProtocolMessage
    payloads: tuple[bytes, ...]


def _reject_constant(value: str) -> None:
    raise ProtocolValidationError(f"non-finite JSON constant is not allowed: {value}")


def _strict_object(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    for key, value in pairs:
        if key in result:
            raise ProtocolValidationError(f"duplicate JSON key: {key}")
        result[key] = value
    return result


def _load_envelope(frame: bytes, limits: ProtocolLimits) -> dict[str, Any]:
    if not isinstance(frame, bytes):
        raise ProtocolValidationError("envelope frame must be bytes")
    if len(frame) > limits.max_envelope_bytes:
        raise ProtocolValidationError("envelope exceeds byte limit")
    try:
        text = frame.decode("utf-8", errors="strict")
    except UnicodeDecodeError as error:
        raise ProtocolValidationError("envelope is not valid UTF-8") from error
    try:
        value = json.loads(
            text,
            object_pairs_hook=_strict_object,
            parse_constant=_reject_constant,
        )
    except ProtocolValidationError:
        raise
    except (TypeError, ValueError, json.JSONDecodeError) as error:
        raise ProtocolValidationError("envelope is not valid strict JSON") from error
    if not isinstance(value, dict):
        raise ProtocolValidationError("envelope must be a JSON object")
    return value


def _validate_ascii_token(
    name: str,
    value: Any,
    *,
    max_bytes: int,
    allow_dot_type: bool = False,
) -> str:
    if not isinstance(value, str) or not value:
        raise ProtocolValidationError(f"{name} must be a non-empty string")
    try:
        encoded = value.encode("ascii")
    except UnicodeEncodeError as error:
        raise ProtocolValidationError(f"{name} must be printable ASCII") from error
    if len(encoded) > max_bytes:
        raise ProtocolValidationError(f"{name} exceeds byte limit")
    if allow_dot_type:
        if _TYPE_RE.fullmatch(value) is None:
            raise ProtocolValidationError(f"invalid message type: {value!r}")
    elif any(byte < 0x21 or byte > 0x7E for byte in encoded):
        raise ProtocolValidationError(f"{name} must be printable ASCII without whitespace")
    return value


def _validate_nonnegative_int(name: str, value: Any) -> int:
    if type(value) is not int or value < 0:
        raise ProtocolValidationError(f"{name} must be a non-negative integer")
    return value


def _validate_optional_id(name: str, value: Any, limits: ProtocolLimits) -> str | None:
    if value is None:
        return None
    return _validate_ascii_token(name, value, max_bytes=limits.max_id_bytes)


def _validate_content_type(value: Any) -> str | None:
    if value is None:
        return None
    if not isinstance(value, str) or not value:
        raise ProtocolValidationError("content_type must be a non-empty string")
    try:
        encoded = value.encode("ascii")
    except UnicodeEncodeError as error:
        raise ProtocolValidationError("content_type must be printable ASCII") from error
    if len(encoded) > 128 or any(byte < 0x21 or byte > 0x7E for byte in encoded):
        raise ProtocolValidationError("content_type must be bounded printable ASCII")
    return value


def _validate_flags(value: Any) -> dict[str, bool]:
    if value is None:
        return {}
    if not isinstance(value, dict):
        raise ProtocolValidationError("flags must be a JSON object")
    unknown = set(value) - _ALLOWED_FLAGS
    if unknown:
        raise ProtocolValidationError(f"flags contain unknown keys: {sorted(unknown)!r}")
    result: dict[str, bool] = {}
    for key, item in value.items():
        if type(item) is not bool:
            raise ProtocolValidationError("flags values must be boolean")
        result[key] = item
    return result


def _validate_body(value: Any) -> dict[str, Any] | None:
    if value is None:
        return None
    if not isinstance(value, dict):
        raise ProtocolValidationError("body must be a JSON object")
    return value


def _validate_audio_input_envelope(message: ProtocolMessage) -> None:
    if message.type not in {
        "audio.input.start",
        "audio.input.chunk",
        "audio.input.commit",
        "audio.input.cancel",
    }:
        return

    if message.stream_id is None:
        raise ProtocolValidationError(f"{message.type} requires stream_id")

    if message.type == "audio.input.start":
        if message.payload_count != 0:
            raise ProtocolValidationError("audio.input.start does not accept payload frames")
        if message.seq is not None:
            raise ProtocolValidationError("audio.input.start does not accept seq")
        if message.content_type is not None:
            raise ProtocolValidationError("audio.input.start does not accept content_type")
        if dict(message.body or {}) != _AUDIO_INPUT_START_BODY:
            raise ProtocolValidationError(
                "audio.input.start requires pcm_s16le mono 16000 Hz 512-sample geometry"
            )
        return

    if message.type == "audio.input.chunk":
        if message.seq is None:
            raise ProtocolValidationError("audio.input.chunk requires seq")
        if message.content_type != AUDIO_INPUT_CONTENT_TYPE:
            raise ProtocolValidationError(
                f"audio.input.chunk content_type must be {AUDIO_INPUT_CONTENT_TYPE!r}"
            )
        if message.payload_count != 1:
            raise ProtocolValidationError("audio.input.chunk requires exactly one payload frame")
        if message.body is not None:
            raise ProtocolValidationError("audio.input.chunk does not accept body")
        return

    if message.seq is not None:
        raise ProtocolValidationError(f"{message.type} does not accept seq")
    if message.payload_count != 0:
        raise ProtocolValidationError(f"{message.type} does not accept payload frames")
    if message.content_type is not None:
        raise ProtocolValidationError(f"{message.type} does not accept content_type")
    if message.body is not None:
        raise ProtocolValidationError(f"{message.type} does not accept body")


def _validate_audio_input_payloads(
    message: ProtocolMessage,
    payloads: Sequence[bytes],
) -> None:
    if message.type != "audio.input.chunk":
        return
    if len(payloads) != 1 or len(payloads[0]) != AUDIO_INPUT_FRAME_BYTES:
        raise ProtocolValidationError(
            f"audio.input.chunk payload must be exactly {AUDIO_INPUT_FRAME_BYTES} bytes"
        )


def _validate_audio_output_envelope(message: ProtocolMessage) -> None:
    if message.type not in {
        "audio.output.start",
        "audio.output.chunk",
        "audio.output.done",
    }:
        return

    if message.turn_id is None:
        raise ProtocolValidationError(f"{message.type} requires turn_id")
    if message.stream_id is None:
        raise ProtocolValidationError(f"{message.type} requires stream_id")

    if message.type == "audio.output.start":
        if message.payload_count != 0:
            raise ProtocolValidationError("audio.output.start does not accept payload frames")
        if message.seq is not None:
            raise ProtocolValidationError("audio.output.start does not accept seq")
        if message.content_type is not None:
            raise ProtocolValidationError("audio.output.start does not accept content_type")
        body = dict(message.body or {})
        if set(body) != _AUDIO_OUTPUT_START_KEYS:
            raise ProtocolValidationError(
                "audio.output.start requires codec, sample_rate, and channels"
            )
        if body.get("codec") != AUDIO_OUTPUT_CODEC:
            raise ProtocolValidationError("audio.output.start requires pcm_s16le codec")
        sample_rate = body.get("sample_rate")
        channels = body.get("channels")
        if type(sample_rate) is not int or sample_rate <= 0:
            raise ProtocolValidationError("audio.output.start sample_rate must be positive")
        if type(channels) is not int or channels <= 0:
            raise ProtocolValidationError("audio.output.start channels must be positive")
        return

    if message.type == "audio.output.chunk":
        if message.seq is None:
            raise ProtocolValidationError("audio.output.chunk requires seq")
        if message.content_type != AUDIO_OUTPUT_CONTENT_TYPE:
            raise ProtocolValidationError(
                f"audio.output.chunk content_type must be {AUDIO_OUTPUT_CONTENT_TYPE!r}"
            )
        if message.payload_count != 1:
            raise ProtocolValidationError("audio.output.chunk requires exactly one payload frame")
        if message.body is not None:
            raise ProtocolValidationError("audio.output.chunk does not accept body")
        return

    if message.seq is not None:
        raise ProtocolValidationError("audio.output.done does not accept seq")
    if message.payload_count != 0:
        raise ProtocolValidationError("audio.output.done does not accept payload frames")
    if message.content_type is not None:
        raise ProtocolValidationError("audio.output.done does not accept content_type")
    if message.body is not None:
        raise ProtocolValidationError("audio.output.done does not accept body")


def _validate_audio_output_payloads(
    message: ProtocolMessage,
    payloads: Sequence[bytes],
) -> None:
    if message.type != "audio.output.chunk":
        return
    if len(payloads) != 1 or not payloads[0] or len(payloads[0]) % 2:
        raise ProtocolValidationError(
            "audio.output.chunk payload must contain whole pcm_s16le samples"
        )


def _validate_visible_stt_envelope(message: ProtocolMessage) -> None:
    field = _VISIBLE_STT_BODY_FIELDS.get(message.type)
    if field is None:
        return
    if message.conversation_id is None:
        raise ProtocolValidationError(f"{message.type} requires conversation_id")
    if message.stream_id is None:
        raise ProtocolValidationError(f"{message.type} requires stream_id")
    if message.seq is None:
        raise ProtocolValidationError(f"{message.type} requires seq")
    if message.turn_id is not None:
        raise ProtocolValidationError(f"{message.type} does not accept turn_id")
    if message.payload_count != 0:
        raise ProtocolValidationError(f"{message.type} does not accept payload frames")
    if message.content_type is not None:
        raise ProtocolValidationError(f"{message.type} does not accept content_type")
    body = dict(message.body or {})
    if set(body) != {field}:
        raise ProtocolValidationError(f"{message.type} requires only {field}")
    value = body[field]
    if field == "pre_speech_samples":
        if type(value) is not int or value < 0:
            raise ProtocolValidationError(
                "voice.speech.started pre_speech_samples must be non-negative"
            )
    elif not isinstance(value, str):
        raise ProtocolValidationError(f"{message.type} {field} must be a string")


def _bounded_safe_text(name: str, value: Any, *, max_bytes: int) -> str:
    if not isinstance(value, str):
        raise ProtocolValidationError(f"{name} must be a string")
    try:
        size = len(value.encode("utf-8"))
    except UnicodeError:
        raise ProtocolValidationError(f"{name} must contain valid UTF-8") from None
    if size > max_bytes:
        raise ProtocolValidationError(f"{name} exceeds byte limit")
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        raise ProtocolValidationError(f"{name} contains control characters")
    return value


def _validate_tool_run_id(value: Any) -> str:
    return _validate_ascii_token("tool_run_id", value, max_bytes=256)


def _validate_tool_name(value: Any) -> str:
    name = _validate_ascii_token("tool_name", value, max_bytes=128)
    if _TOOL_NAME_RE.fullmatch(name) is None:
        raise ProtocolValidationError("tool_name is invalid")
    return name


def _validate_tool_result(value: Any) -> str:
    if not isinstance(value, str):
        raise ProtocolValidationError("tool result must be a string")
    if len(value) > MAX_TOOL_RESULT_CHARS:
        raise ProtocolValidationError("tool result exceeds character limit")
    return value


def _validate_tool_inputs(value: Any) -> str:
    if not isinstance(value, str):
        raise ProtocolValidationError("tool inputs preview must be a string")
    if len(value) > MAX_TOOL_INPUTS_CHARS:
        raise ProtocolValidationError("tool inputs preview exceeds character limit")
    return _bounded_safe_text("tool inputs preview", value, max_bytes=MAX_TOOL_INPUTS_BYTES)


def _validate_tool_diff(value: Any) -> str:
    if not isinstance(value, str):
        raise ProtocolValidationError("tool diff must be a string")
    if len(value) > MAX_TOOL_DIFF_CHARS:
        raise ProtocolValidationError("tool diff exceeds character limit")
    return value


def _validate_tool_common(message: ProtocolMessage) -> None:
    if message.payload_count != 0:
        raise ProtocolValidationError(f"{message.type} does not accept payload frames")
    if message.stream_id is not None or message.content_type is not None:
        raise ProtocolValidationError(f"{message.type} does not accept stream payload fields")
    if message.trace_id is not None or message.flags:
        raise ProtocolValidationError(f"{message.type} does not accept trace or flags")


def _validate_tool_envelope(message: ProtocolMessage) -> None:
    if message.type in {"tool.approve", "tool.reject"}:
        _validate_tool_common(message)
        if message.session_id is None:
            raise ProtocolValidationError(f"{message.type} requires session_id")
        if message.reply_to is not None or message.conversation_id is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        if message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        allowed = {"tool_run_id"} if message.type == "tool.approve" else {"tool_run_id", "reason"}
        if set(body) - allowed or "tool_run_id" not in body:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        _validate_tool_run_id(body["tool_run_id"])
        if "reason" in body:
            _bounded_safe_text("reason", body["reason"], max_bytes=256)
        return

    if message.type in {"tool.approve.accepted", "tool.reject.accepted"}:
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if any(
            value is not None
            for value in (message.conversation_id, message.turn_id, message.seq)
        ) or message.body is not None:
            raise ProtocolValidationError(f"{message.type} has invalid fields")
        return

    if message.type == "approval.policy":
        _validate_tool_common(message)
        if message.session_id is None or not message.conversation_id:
            raise ProtocolValidationError(f"{message.type} requires session and conversation correlation")
        if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        if set(body) - {"policy"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        if "policy" in body and (
            not isinstance(body["policy"], str) or body["policy"] not in {"ask", "allow_all"}
        ):
            raise ProtocolValidationError(f"{message.type} policy must be ask or allow_all")
        return

    if message.type == "approval.always":
        _validate_tool_common(message)
        if message.session_id is None or not message.conversation_id:
            raise ProtocolValidationError(f"{message.type} requires session and conversation correlation")
        if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        if set(body) - {"tool_name", "tool_run_id"} or "tool_name" not in body:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        _bounded_safe_text("tool_name", body["tool_name"], max_bytes=256)
        if "tool_run_id" in body:
            _validate_tool_run_id(body["tool_run_id"])
        return

    if message.type == "approval.always.clear":
        _validate_tool_common(message)
        if message.session_id is None or not message.conversation_id:
            raise ProtocolValidationError(f"{message.type} requires session and conversation correlation")
        if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        if set(body) != {"tool_name"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        _bounded_safe_text("tool_name", body["tool_name"], max_bytes=256)
        return

    if message.type == "approval.inputs":
        _validate_tool_common(message)
        if message.session_id is None or message.conversation_id is not None:
            raise ProtocolValidationError(f"{message.type} requires session correlation only")
        if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        if set(body) != {"tool_run_id"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        _validate_tool_run_id(body["tool_run_id"])
        return

    if message.type == "approval.policy.accepted":
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only reply correlation")
        body = dict(message.body or {})
        if set(body) != {"conversation_id", "policy", "allowed_tools"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        if not isinstance(body["conversation_id"], str) or not body["conversation_id"]:
            raise ProtocolValidationError(f"{message.type} conversation_id must be a non-empty string")
        if not isinstance(body["policy"], str) or body["policy"] not in {"ask", "allow_all"}:
            raise ProtocolValidationError(f"{message.type} policy must be ask or allow_all")
        allowed_tools = body["allowed_tools"]
        if not isinstance(allowed_tools, list) or len(allowed_tools) > 64:
            raise ProtocolValidationError(f"{message.type} allowed_tools must be a bounded list")
        for tool_name in allowed_tools:
            if not isinstance(tool_name, str) or not tool_name:
                raise ProtocolValidationError(f"{message.type} allowed_tools entries must be non-empty strings")
            _bounded_safe_text("allowed_tools entry", tool_name, max_bytes=256)
        return

    if message.type == "approval.always.accepted":
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only reply correlation")
        if message.body is not None:
            raise ProtocolValidationError(f"{message.type} does not accept a body")
        return

    if message.type == "approval.always.clear.accepted":
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only reply correlation")
        body = dict(message.body or {})
        if set(body) != {"conversation_id", "policy", "allowed_tools", "revoked"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        if not isinstance(body["conversation_id"], str) or not body["conversation_id"]:
            raise ProtocolValidationError(f"{message.type} conversation_id must be a non-empty string")
        if not isinstance(body["policy"], str) or body["policy"] not in {"ask", "allow_all"}:
            raise ProtocolValidationError(f"{message.type} policy must be ask or allow_all")
        allowed_tools = body["allowed_tools"]
        if not isinstance(allowed_tools, list) or len(allowed_tools) > 64:
            raise ProtocolValidationError(f"{message.type} allowed_tools must be a bounded list")
        for tool_name in allowed_tools:
            if not isinstance(tool_name, str) or not tool_name:
                raise ProtocolValidationError(f"{message.type} allowed_tools entries must be non-empty strings")
            _bounded_safe_text("allowed_tools entry", tool_name, max_bytes=256)
        if type(body["revoked"]) is not bool:
            raise ProtocolValidationError(f"{message.type} revoked must be boolean")
        return

    if message.type == "approval.inputs.accepted":
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if message.conversation_id is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only reply correlation")
        body = dict(message.body or {})
        if set(body) != {"tool_name", "inputs"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        _bounded_safe_text("tool_name", body["tool_name"], max_bytes=256)
        _bounded_safe_text("inputs", body["inputs"], max_bytes=1024)
        return

    if message.type == "file.access":
        _validate_tool_common(message)
        if message.session_id is None or not message.conversation_id:
            raise ProtocolValidationError(f"{message.type} requires session and conversation correlation")
        if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        body = dict(message.body or {})
        if set(body) - {"mode"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        if "mode" in body and (
            not isinstance(body["mode"], str)
            or body["mode"] not in {"readonly", "ask", "sandbox", "full"}
        ):
            raise ProtocolValidationError(f"{message.type} mode must be one of readonly, ask, sandbox, full")
        return

    if message.type == "file.access.accepted":
        _validate_tool_common(message)
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if message.turn_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} accepts only reply correlation")
        body = dict(message.body or {})
        if set(body) != {"conversation_id", "mode", "revision"}:
            raise ProtocolValidationError(f"{message.type} body has invalid fields")
        if not isinstance(body["conversation_id"], str) or not body["conversation_id"]:
            raise ProtocolValidationError(f"{message.type} conversation_id must be a non-empty string")
        if not isinstance(body["mode"], str) or body["mode"] not in {"readonly", "ask", "sandbox", "full"}:
            raise ProtocolValidationError(f"{message.type} mode must be one of readonly, ask, sandbox, full")
        revision = body["revision"]
        if isinstance(revision, bool) or not isinstance(revision, int) or revision < 0:
            raise ProtocolValidationError(f"{message.type} revision must be a non-negative integer")
        return

    required_body = _TOOL_EVENT_BODY_FIELDS.get(message.type)
    if required_body is None:
        return
    _validate_tool_common(message)
    if message.session_id is None or message.turn_id is None or message.seq is None:
        raise ProtocolValidationError(f"{message.type} requires session, turn and sequence")
    if message.reply_to is not None:
        raise ProtocolValidationError(f"{message.type} does not accept reply_to")
    body = dict(message.body or {})
    optional = _TOOL_EVENT_OPTIONAL_BODY_FIELDS.get(message.type, frozenset())
    unknown = set(body) - required_body - optional
    missing = required_body - set(body)
    if unknown or missing:
        raise ProtocolValidationError(f"{message.type} body has invalid fields")
    _validate_tool_run_id(body["tool_run_id"])
    _validate_tool_name(body["tool_name"])
    if "result" in body:
        _validate_tool_result(body["result"])
    if "inputs" in body:
        _validate_tool_inputs(body["inputs"])
    if "diff" in body:
        _validate_tool_diff(body["diff"])
    if message.type == "tool.waiting":
        if body["kind"] != "approval":
            raise ProtocolValidationError("tool.waiting kind must be approval")
        _bounded_safe_text("prompt", body["prompt"], max_bytes=256)
    elif message.type == "tool.completed":
        if type(body["success"]) is not bool:
            raise ProtocolValidationError("tool.completed success must be boolean")
    elif message.type in {"tool.failed", "tool.cancelled"}:
        _bounded_safe_text("reason", body["reason"], max_bytes=256)


def _validate_device_capability_id(value: Any) -> str:
    capability = _validate_ascii_token("capability", value, max_bytes=64)
    if capability not in DEVICE_CAPABILITIES:
        raise ProtocolValidationError("unknown device capability")
    return capability


def _validate_capability_snapshot(body: Mapping[str, Any]) -> None:
    if set(body) != {"capabilities"}:
        raise ProtocolValidationError("capability snapshot body has invalid fields")
    capabilities = body["capabilities"]
    if not isinstance(capabilities, list):
        raise ProtocolValidationError("capabilities must be a list")
    if len(capabilities) > _DEVICE_CAPABILITY_LIMIT:
        raise ProtocolValidationError("capability count exceeds limit")
    seen: set[str] = set()
    for entry in capabilities:
        if not isinstance(entry, dict) or set(entry) != {"id", "version"}:
            raise ProtocolValidationError("capability entry has invalid fields")
        capability = _validate_device_capability_id(entry["id"])
        if entry["version"] != 1:
            raise ProtocolValidationError("unsupported device capability version")
        if capability in seen:
            raise ProtocolValidationError("duplicate device capability")
        seen.add(capability)


def _validate_context_envelope(message: ProtocolMessage) -> None:
    if message.type not in {
        "context.text.acquire", "context.text.revoke",
        "context.text.acquired", "context.text.revoked",
    }:
        return
    response = message.type in {"context.text.acquired", "context.text.revoked"}
    if (message.session_id is None or message.conversation_id is None
            or (message.reply_to is not None) != response):
        raise ProtocolValidationError("context message requires session and conversation correlation")
    if (any(value is not None for value in (
            message.turn_id, message.stream_id, message.seq, message.trace_id, message.content_type,
        )) or message.flags or message.payload_count != 0):
        raise ProtocolValidationError("context message has invalid fields")
    body = dict(message.body or {})
    expected = {
        "context.text.acquire": {"text", "display_name", "sensitivity"},
        "context.text.revoke": {"context_id"},
        "context.text.acquired": {"context_id"},
        "context.text.revoked": {"context_id", "revoked"},
    }[message.type]
    if set(body) != expected:
        raise ProtocolValidationError("context message body has invalid fields")
    if message.type == "context.text.acquire":
        text = body["text"]
        try:
            valid = isinstance(text, str) and bool(text.strip()) and len(text.encode("utf-8")) <= MAX_CONTEXT_WIRE_TEXT_BYTES
        except UnicodeError:
            valid = False
        if not valid:
            raise ProtocolValidationError("context text must contain 1..8192 UTF-8 bytes")
        name = _bounded_safe_text("context display name", body["display_name"], max_bytes=256)
        if not name or name.strip() != name or body["sensitivity"] not in ("public", "private", "secret"):
            raise ProtocolValidationError("context metadata is invalid")
    else:
        reference = _bounded_safe_text("context reference", body["context_id"], max_bytes=128)
        if not reference or reference.strip() != reference:
            raise ProtocolValidationError("context reference is invalid")
    if message.type == "context.text.revoked" and type(body["revoked"]) is not bool:
        raise ProtocolValidationError("context revoked must be boolean")


_MAX_CONTEXT_USAGE_TOKENS = 1_000_000_000_000
_CONTEXT_USAGE_SNAPSHOT_BODY = {
    "used_tokens",
    "budget_tokens",
    "auto_compact",
    "auto_compact_threshold_pct",
    "compaction_supported",
    "active_conversation_id",
}


def _validate_context_usage_snapshot_body(
    message: ProtocolMessage,
    body: dict,
    *,
    extra_fields: frozenset = frozenset(),
) -> None:
    expected = _CONTEXT_USAGE_SNAPSHOT_BODY | extra_fields
    if set(body) != expected:
        raise ProtocolValidationError(f"{message.type} body has invalid fields")
    for field in ("used_tokens", "budget_tokens"):
        value = body[field]
        if isinstance(value, bool) or not isinstance(value, int) or not 0 <= value <= _MAX_CONTEXT_USAGE_TOKENS:
            raise ProtocolValidationError(f"{message.type} {field} must be a bounded non-negative integer")
    for field in ("auto_compact", "compaction_supported"):
        if type(body[field]) is not bool:
            raise ProtocolValidationError(f"{message.type} {field} must be boolean")
    threshold_pct = body["auto_compact_threshold_pct"]
    if isinstance(threshold_pct, bool) or not isinstance(threshold_pct, int) or not 0 <= threshold_pct <= 100:
        raise ProtocolValidationError(f"{message.type} auto_compact_threshold_pct must be a percentage from 0 to 100")
    reference = _bounded_safe_text(
        "active_conversation_id", body["active_conversation_id"], max_bytes=128
    )
    if reference.strip() != reference:
        raise ProtocolValidationError(f"{message.type} active_conversation_id is invalid")


def _validate_context_compaction_envelope(message: ProtocolMessage) -> None:
    if message.type in {"context.usage", "context.compact", "context.compaction"}:
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError(f"{message.type} requires session correlation")
        if any(
            value is not None
            for value in (
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError(f"{message.type} has invalid fields")
        if message.type == "context.compact":
            if not message.conversation_id:
                raise ProtocolValidationError("context.compact requires conversation_id")
            if message.body is not None:
                raise ProtocolValidationError("context.compact does not accept a body")
            return
        if message.type == "context.usage":
            if message.body is not None:
                raise ProtocolValidationError("context.usage does not accept a body")
            return
        if message.conversation_id is not None:
            raise ProtocolValidationError("context.compaction accepts only session correlation")
        body = dict(message.body or {})
        if set(body) != {"auto_compact"} or type(body["auto_compact"]) is not bool:
            raise ProtocolValidationError("context.compaction requires auto_compact")
        return

    if message.type in {"context.usage.ok", "context.compaction.ok", "context.compact.ok"}:
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(f"{message.type} requires reply and session correlation")
        if any(
            value is not None
            for value in (
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError(f"{message.type} has invalid fields")
        if message.body is None:
            raise ProtocolValidationError(f"{message.type} requires a body")
        body = dict(message.body)
        extra_fields = (
            frozenset({"changed", "before_tokens", "after_tokens"})
            if message.type == "context.compact.ok"
            else frozenset()
        )
        _validate_context_usage_snapshot_body(message, body, extra_fields=extra_fields)
        if message.type == "context.compact.ok":
            if not message.conversation_id:
                raise ProtocolValidationError("context.compact.ok requires conversation_id")
            if type(body["changed"]) is not bool:
                raise ProtocolValidationError(f"{message.type} changed must be boolean")
            for field in ("before_tokens", "after_tokens"):
                value = body[field]
                if (
                    isinstance(value, bool)
                    or not isinstance(value, int)
                    or not 0 <= value <= _MAX_CONTEXT_USAGE_TOKENS
                ):
                    raise ProtocolValidationError(
                        f"{message.type} {field} must be a bounded non-negative integer"
                    )
        return


def _validate_prolog_envelope(message: ProtocolMessage) -> None:
    if message.type == "prolog.query":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("prolog.query requires only session correlation")
        if any(
            value is not None
            for value in (
                message.conversation_id,
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError("prolog.query has invalid fields")
        body = dict(message.body or {})
        if set(body) != {"goal", "max_solutions"}:
            raise ProtocolValidationError("prolog.query body has invalid fields")
        goal = body["goal"]
        if (
            not isinstance(goal, str)
            or not goal.strip()
            or "\x00" in goal
            or len(goal.encode("utf-8")) > 4096
        ):
            raise ProtocolValidationError("prolog.query goal is invalid")
        limit = body["max_solutions"]
        if type(limit) is not int or not 1 <= limit <= 100:
            raise ProtocolValidationError("prolog.query max_solutions is invalid")
        return

    if message.type == "prolog.query.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                "prolog.query.completed requires reply and session correlation"
            )
        if any(
            value is not None
            for value in (
                message.conversation_id,
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError("prolog.query.completed has invalid fields")
        body = dict(message.body or {})
        solutions = body.get("solutions")
        if set(body) != {"solutions"} or not isinstance(solutions, list):
            raise ProtocolValidationError("prolog.query.completed body is invalid")
        if len(solutions) > 100 or any(
            not isinstance(solution, dict) for solution in solutions
        ):
            raise ProtocolValidationError("prolog.query.completed solutions are invalid")


_PLUGIN_CATALOG_HEALTH_VALUES = ("ready", "disabled", "unavailable", "degraded", "error")
_MAX_PLUGIN_CATALOG_ENTRIES = 256
_MAX_PLUGIN_CAPABILITIES = 32

_IMPORT_UPLOAD_ID_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")
_IMPORT_SHA256_RE = re.compile(r"^[0-9a-f]{64}$")
_IMPORT_PROVIDER_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")


def _import_upload_id(value: Any) -> str:
    if not isinstance(value, str) or not value:
        raise ProtocolValidationError("upload_id must be a non-empty string")
    try:
        encoded = value.encode("ascii")
    except UnicodeEncodeError as error:
        raise ProtocolValidationError("upload_id must be printable ASCII") from error
    if len(encoded) > IMPORT_UPLOAD_ID_MAX_BYTES:
        raise ProtocolValidationError("upload_id exceeds byte limit")
    if _IMPORT_UPLOAD_ID_RE.fullmatch(value) is None:
        raise ProtocolValidationError("upload_id has invalid characters")
    return value


def _import_bounded_text(name: str, value: Any, *, max_bytes: int, allow_empty: bool = False) -> str:
    if not isinstance(value, str):
        raise ProtocolValidationError(f"{name} must be a string")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ProtocolValidationError(f"{name} must contain valid UTF-8") from None
    if not allow_empty and not encoded:
        raise ProtocolValidationError(f"{name} must not be empty")
    if len(encoded) > max_bytes:
        raise ProtocolValidationError(f"{name} exceeds byte limit")
    return value


def _validate_import_envelope(message: ProtocolMessage) -> None:
    if message.type in IMPORT_CLIENT_MESSAGE_TYPES:
        if message.session_id is None:
            raise ProtocolValidationError(f"{message.type} requires session_id")
        if message.reply_to is not None or message.conversation_id is not None:
            raise ProtocolValidationError(f"{message.type} accepts only session correlation")
        if message.turn_id is not None or message.trace_id is not None or message.flags:
            raise ProtocolValidationError(f"{message.type} has invalid correlation fields")
        if message.type == "import.upload.chunk":
            if message.stream_id is None:
                raise ProtocolValidationError("import.upload.chunk requires stream_id")
            _import_upload_id(message.stream_id)
            if message.seq is None:
                raise ProtocolValidationError("import.upload.chunk requires seq")
            if message.seq < 1:
                raise ProtocolValidationError("import.upload.chunk seq must start at 1")
            if message.content_type != IMPORT_UPLOAD_CONTENT_TYPE:
                raise ProtocolValidationError(
                    f"import.upload.chunk content_type must be {IMPORT_UPLOAD_CONTENT_TYPE!r}"
                )
            if message.payload_count != 1:
                raise ProtocolValidationError(
                    "import.upload.chunk requires exactly one payload frame"
                )
            if message.body is not None:
                raise ProtocolValidationError("import.upload.chunk does not accept body")
            return
        if message.seq is not None or message.stream_id is not None or message.content_type is not None:
            raise ProtocolValidationError(f"{message.type} has invalid stream fields")
        if message.payload_count != 0:
            raise ProtocolValidationError(f"{message.type} does not accept payload frames")
        body = dict(message.body or {})
        if message.type == "import.upload.begin":
            if set(body) != {"name", "size_bytes", "upload_id"}:
                raise ProtocolValidationError("import.upload.begin body has invalid fields")
            _import_bounded_text(
                "name", body["name"], max_bytes=IMPORT_NAME_MAX_BYTES
            )
            if type(body["size_bytes"]) is not int or body["size_bytes"] < 0:
                raise ProtocolValidationError("import.upload.begin size_bytes must be a non-negative integer")
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.upload.commit":
            if set(body) != {"sha256", "upload_id"}:
                raise ProtocolValidationError("import.upload.commit body has invalid fields")
            sha256 = body["sha256"]
            if not isinstance(sha256, str) or _IMPORT_SHA256_RE.fullmatch(sha256) is None:
                raise ProtocolValidationError("import.upload.commit sha256 must be 64 lowercase hex characters")
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.upload.cancel":
            if set(body) != {"upload_id"}:
                raise ProtocolValidationError("import.upload.cancel body has invalid fields")
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.run":
            if set(body) != {
                "consent",
                "dry_run",
                "exclude_conversation_ids",
                "provider",
                "upload_id",
            }:
                raise ProtocolValidationError("import.run body has invalid fields")
            if type(body["consent"]) is not bool or type(body["dry_run"]) is not bool:
                raise ProtocolValidationError("import.run consent and dry_run must be booleans")
            exclusions = body["exclude_conversation_ids"]
            if not isinstance(exclusions, list):
                raise ProtocolValidationError(
                    "import.run exclude_conversation_ids must be a proper list"
                )
            if len(exclusions) > IMPORT_MAX_EXCLUDE_IDS:
                raise ProtocolValidationError("import.run exclusion list exceeds limit")
            for exclusion in exclusions:
                _import_bounded_text(
                    "exclude_conversation_ids entry",
                    exclusion,
                    max_bytes=IMPORT_EXCLUDE_ID_MAX_BYTES,
                )
            provider = body["provider"]
            if not isinstance(provider, str) or not provider:
                raise ProtocolValidationError("import.run provider must be a non-empty string")
            if provider != "auto":
                _import_bounded_text("provider", provider, max_bytes=128)
                if _IMPORT_PROVIDER_RE.fullmatch(provider) is None:
                    raise ProtocolValidationError("import.run provider must be auto or a provider id")
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.forget":
            if set(body) not in ({"consent", "source"}, {"consent", "source", "channel_id"}):
                raise ProtocolValidationError("import.forget body has invalid fields")
            if type(body["consent"]) is not bool:
                raise ProtocolValidationError("import.forget consent must be a boolean")
            _import_bounded_text(
                "source", body["source"], max_bytes=IMPORT_SOURCE_MAX_BYTES
            )
            if "channel_id" in body:
                _import_bounded_text(
                    "channel_id",
                    body["channel_id"],
                    max_bytes=IMPORT_CHANNEL_ID_MAX_BYTES,
                )
            return

    if message.type in IMPORT_SERVER_MESSAGE_TYPES:
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                f"{message.type} requires reply and session correlation"
            )
        if message.conversation_id is not None or message.turn_id is not None:
            raise ProtocolValidationError(f"{message.type} has invalid correlation fields")
        if message.stream_id is not None or message.seq is not None:
            raise ProtocolValidationError(f"{message.type} has invalid stream fields")
        if message.trace_id is not None or message.content_type is not None or message.flags:
            raise ProtocolValidationError(f"{message.type} has invalid correlation fields")
        if message.payload_count != 0:
            raise ProtocolValidationError(f"{message.type} does not accept payload frames")
        body = dict(message.body or {})
        if message.type == "import.upload.accepted":
            if set(body) != {"chunk_size", "upload_id"}:
                raise ProtocolValidationError("import.upload.accepted body has invalid fields")
            chunk_size = body["chunk_size"]
            if type(chunk_size) is not int or chunk_size <= 0:
                raise ProtocolValidationError("import.upload.accepted chunk_size must be a positive integer")
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.upload.chunk.accepted":
            if set(body) != {"received_bytes", "seq", "upload_id"}:
                raise ProtocolValidationError(
                    "import.upload.chunk.accepted body has invalid fields"
                )
            if type(body["seq"]) is not int or body["seq"] < 1:
                raise ProtocolValidationError(
                    "import.upload.chunk.accepted seq must start at 1"
                )
            if type(body["received_bytes"]) is not int or body["received_bytes"] < 0:
                raise ProtocolValidationError(
                    "import.upload.chunk.accepted received_bytes must be a non-negative integer"
                )
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.upload.committed":
            if set(body) != {"received_bytes", "sha256_verified", "upload_id"}:
                raise ProtocolValidationError(
                    "import.upload.committed body has invalid fields"
                )
            if type(body["received_bytes"]) is not int or body["received_bytes"] < 0:
                raise ProtocolValidationError(
                    "import.upload.committed received_bytes must be a non-negative integer"
                )
            if type(body["sha256_verified"]) is not bool:
                raise ProtocolValidationError(
                    "import.upload.committed sha256_verified must be a boolean"
                )
            _import_upload_id(body["upload_id"])
            return
        if message.type == "import.upload.cancelled":
            if set(body) != {"upload_id"}:
                raise ProtocolValidationError("import.upload.cancelled body has invalid fields")
            _import_upload_id(body["upload_id"])
            return
        if set(body) != {"result"} or body["result"] is None:
            raise ProtocolValidationError(f"{message.type} body requires a result value")


def _validate_import_payloads(
    message: ProtocolMessage,
    payloads: Sequence[bytes],
) -> None:
    if message.type != "import.upload.chunk":
        return
    if len(payloads) != 1 or not 1 <= len(payloads[0]) <= IMPORT_MAX_CHUNK_BYTES:
        raise ProtocolValidationError(
            f"import.upload.chunk payload must contain 1..{IMPORT_MAX_CHUNK_BYTES} bytes"
        )


def _validate_plugin_catalog_envelope(message: ProtocolMessage) -> None:
    if message.type == "plugin.catalog":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("plugin.catalog requires only session correlation")
        if any(
            value is not None
            for value in (
                message.conversation_id,
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError("plugin.catalog has invalid fields")
        body = dict(message.body or {})
        if set(body) - {"health"}:
            raise ProtocolValidationError("plugin.catalog body has invalid fields")
        health = body.get("health")
        if health is not None and (
            not isinstance(health, str) or health not in _PLUGIN_CATALOG_HEALTH_VALUES
        ):
            raise ProtocolValidationError("plugin.catalog health filter is invalid")
        return

    if message.type == "plugin.catalog.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                "plugin.catalog.completed requires reply and session correlation"
            )
        if any(
            value is not None
            for value in (
                message.conversation_id,
                message.turn_id,
                message.stream_id,
                message.seq,
                message.trace_id,
                message.content_type,
            )
        ) or message.flags or message.payload_count != 0:
            raise ProtocolValidationError("plugin.catalog.completed has invalid fields")
        body = dict(message.body or {})
        if set(body) != {"entries", "truncated"} or type(body["truncated"]) is not bool:
            raise ProtocolValidationError("plugin.catalog.completed body is invalid")
        entries = body["entries"]
        if not isinstance(entries, list) or len(entries) > _MAX_PLUGIN_CATALOG_ENTRIES:
            raise ProtocolValidationError("plugin.catalog.completed entries are invalid")
        for entry in entries:
            if not isinstance(entry, dict) or "config_summary" in entry:
                raise ProtocolValidationError("plugin catalog entry is invalid")
            unknown = set(entry) - {
                "name",
                "version",
                "plugin_type",
                "source",
                "health",
                "enabled",
                "capabilities",
                "composable_capabilities",
                "config_key",
                "diagnostic",
            }
            if unknown:
                raise ProtocolValidationError("plugin catalog entry has invalid fields")
            if type(entry.get("enabled")) is not bool:
                raise ProtocolValidationError("plugin catalog entry enabled is invalid")
            health = entry.get("health")
            if health not in _PLUGIN_CATALOG_HEALTH_VALUES:
                raise ProtocolValidationError("plugin catalog entry health is invalid")
            for field in ("name", "version", "plugin_type", "source", "config_key", "diagnostic"):
                _bounded_safe_text(f"plugin catalog {field}", entry.get(field, ""), max_bytes=256)
            capabilities = entry.get("capabilities", ())
            if not isinstance(capabilities, list) or len(capabilities) > _MAX_PLUGIN_CAPABILITIES:
                raise ProtocolValidationError("plugin catalog capabilities are invalid")
            for name in capabilities:
                _validate_ascii_token("plugin capability", name, max_bytes=128)
            composable = entry.get("composable_capabilities", ())
            if not isinstance(composable, list) or len(composable) > _MAX_PLUGIN_CAPABILITIES:
                raise ProtocolValidationError("plugin catalog composable capabilities are invalid")
            for name in composable:
                _validate_ascii_token("plugin capability", name, max_bytes=128)


_PROVIDER_SUPPORTED_IDS = frozenset({"anthropic", "openai", "openrouter", "ollama"})
_MAX_PROVIDER_CATALOG_ENTRIES = 8
_MAX_PROVIDER_MODELS = 16
_PROVIDER_MODEL_MAX_BYTES = 128


def _validate_provider_envelope(message: ProtocolMessage) -> None:
    if message.type == "provider.catalog":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("provider.catalog requires only session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body):
            raise ProtocolValidationError("provider.catalog does not accept a body")
        return

    if message.type == "provider.select":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("provider.select requires only session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) - {"provider", "model"} or "provider" not in body:
            raise ProtocolValidationError("provider.select body has invalid fields")
        if body["provider"] not in _PROVIDER_SUPPORTED_IDS:
            raise ProtocolValidationError("provider.select provider is unsupported")
        model = body.get("model")
        if model is not None:
            _bounded_safe_text("provider.select model", model, max_bytes=_PROVIDER_MODEL_MAX_BYTES)
        return

    if message.type == "provider.selected":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError("provider.selected requires reply and session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"provider", "model", "applied", "error"}:
            raise ProtocolValidationError("provider.selected body has invalid fields")
        if body["provider"] not in _PROVIDER_SUPPORTED_IDS:
            raise ProtocolValidationError("provider.selected provider is unsupported")
        _bounded_safe_text("provider.selected model", body["model"], max_bytes=_PROVIDER_MODEL_MAX_BYTES)
        if type(body["applied"]) is not bool:
            raise ProtocolValidationError("provider.selected applied must be boolean")
        _bounded_safe_text("provider.selected error", body["error"], max_bytes=256)
        return

    if message.type == "provider.catalog.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                "provider.catalog.completed requires reply and session correlation"
            )
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"providers", "active"}:
            raise ProtocolValidationError("provider.catalog.completed body has invalid fields")
        providers = body["providers"]
        if not isinstance(providers, list) or len(providers) > _MAX_PROVIDER_CATALOG_ENTRIES:
            raise ProtocolValidationError("provider.catalog.completed providers are invalid")
        seen: set[str] = set()
        for entry in providers:
            if not isinstance(entry, dict) or set(entry) != {"id", "requires_key", "models"}:
                raise ProtocolValidationError("provider catalog entry has invalid fields")
            provider_id = entry["id"]
            if provider_id not in _PROVIDER_SUPPORTED_IDS or provider_id in seen:
                raise ProtocolValidationError("provider catalog entry id is invalid")
            seen.add(provider_id)
            if type(entry["requires_key"]) is not bool:
                raise ProtocolValidationError("provider catalog requires_key must be boolean")
            models = entry["models"]
            if not isinstance(models, list) or not models or len(models) > _MAX_PROVIDER_MODELS:
                raise ProtocolValidationError("provider catalog models are invalid")
            for model in models:
                _bounded_safe_text("provider catalog model", model, max_bytes=_PROVIDER_MODEL_MAX_BYTES)
        active = body["active"]
        if active is not None:
            if not isinstance(active, dict) or set(active) != {"provider", "model"}:
                raise ProtocolValidationError("provider catalog active is invalid")
            if active["provider"] not in _PROVIDER_SUPPORTED_IDS:
                raise ProtocolValidationError("provider catalog active provider is unsupported")
            _bounded_safe_text("provider catalog active model", active["model"], max_bytes=_PROVIDER_MODEL_MAX_BYTES)


def _validate_conversation_command_envelope(message: ProtocolMessage) -> None:
    _validate_tool_common(message)
    if message.session_id is None or not message.conversation_id:
        raise ProtocolValidationError(f"{message.type} requires session and conversation correlation")
    if message.reply_to is not None or message.turn_id is not None or message.seq is not None:
        raise ProtocolValidationError(f"{message.type} accepts only session correlation")


def _validate_conversation_skills_body(body: dict[str, Any]) -> None:
    if set(body) - {"skills"}:
        raise ProtocolValidationError("conversation.skills body has invalid fields")
    skills = body.get("skills")
    if skills is None:
        return
    if not isinstance(skills, list) or not skills:
        raise ProtocolValidationError("conversation.skills skills must be a non-empty list or absent")
    if len(skills) > 64:
        raise ProtocolValidationError("conversation.skills exceeds the entry limit")
    for name in skills:
        if not isinstance(name, str) or not name.strip():
            raise ProtocolValidationError("conversation.skills entries must be non-empty strings")
        _bounded_safe_text("conversation.skills entry", name, max_bytes=128)


def _validate_conversation_pin_receipt_body(body: dict[str, Any], *, applied: bool) -> None:
    required = {"conversation_id", "provider", "model", "endpoint", "key_source"}
    expected = required | ({"applied", "error"} if applied else set())
    if set(body) != expected:
        raise ProtocolValidationError("conversation pin receipt body has invalid fields")
    if not _is_bounded_conversation_id(body["conversation_id"]):
        raise ProtocolValidationError("conversation pin receipt conversation_id is invalid")
    for field in ("provider", "model", "endpoint", "key_source"):
        _bounded_safe_text(f"conversation pin receipt {field}", body[field], max_bytes=256)
    if applied:
        if type(body["applied"]) is not bool:
            raise ProtocolValidationError("conversation pin receipt applied must be boolean")
        _bounded_safe_text("conversation pin receipt error", body["error"], max_bytes=256)


def _validate_skill_catalog_entry(entry: Any) -> None:
    if not isinstance(entry, dict) or set(entry) != {"name", "description"}:
        raise ProtocolValidationError("skill catalog entry has invalid fields")
    name = entry["name"]
    if not isinstance(name, str) or not name.strip():
        raise ProtocolValidationError("skill catalog entry name must be a non-empty string")
    _bounded_safe_text("skill catalog entry name", name, max_bytes=128)
    _bounded_safe_text("skill catalog entry description", entry["description"], max_bytes=256)


def _validate_conversation_pin_envelope(message: ProtocolMessage) -> None:
    if message.type in {"conversation.pin", "conversation.pin.fetch", "conversation.skills"}:
        _validate_conversation_command_envelope(message)
        body = dict(message.body or {})
        if message.type == "conversation.pin":
            if set(body) - {"provider", "model"} or "provider" not in body:
                raise ProtocolValidationError("conversation.pin body has invalid fields")
            if body["provider"] not in _PROVIDER_SUPPORTED_IDS:
                raise ProtocolValidationError("conversation.pin provider is unsupported")
            model = body.get("model")
            if model is not None:
                _bounded_safe_text("conversation.pin model", model, max_bytes=_PROVIDER_MODEL_MAX_BYTES)
        elif message.type == "conversation.pin.fetch":
            if set(body):
                raise ProtocolValidationError("conversation.pin.fetch does not accept a body")
        else:
            _validate_conversation_skills_body(body)
        return

    if message.type == "skill.catalog":
        if message.session_id is None:
            raise ProtocolValidationError("skill.catalog requires session correlation")
        _validate_session_only_envelope(message)
        if dict(message.body or {}):
            raise ProtocolValidationError("skill.catalog does not accept a body")
        return

    if message.type == "conversation.pinned":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError("conversation.pinned requires reply and session correlation")
        _validate_session_only_envelope(message)
        _validate_conversation_pin_receipt_body(dict(message.body or {}), applied=True)
        return

    if message.type == "conversation.pin.snapshot":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError("conversation.pin.snapshot requires reply and session correlation")
        _validate_session_only_envelope(message)
        _validate_conversation_pin_receipt_body(dict(message.body or {}), applied=False)
        return

    if message.type == "conversation.skills.accepted":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError("conversation.skills.accepted requires reply and session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"conversation_id", "skills", "applied", "error"}:
            raise ProtocolValidationError("conversation.skills.accepted body has invalid fields")
        if not _is_bounded_conversation_id(body["conversation_id"]):
            raise ProtocolValidationError("conversation.skills.accepted conversation_id is invalid")
        if not isinstance(body["skills"], list) or any(
            not isinstance(name, str) for name in body["skills"]
        ):
            raise ProtocolValidationError("conversation.skills.accepted skills are invalid")
        if type(body["applied"]) is not bool:
            raise ProtocolValidationError("conversation.skills.accepted applied must be boolean")
        _bounded_safe_text("conversation.skills.accepted error", body["error"], max_bytes=256)
        return

    if message.type == "skill.catalog.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError("skill.catalog.completed requires reply and session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"skills"} or not isinstance(body["skills"], list):
            raise ProtocolValidationError("skill.catalog.completed body has invalid fields")
        if len(body["skills"]) > 256:
            raise ProtocolValidationError("skill.catalog.completed exceeds the entry limit")
        for entry in body["skills"]:
            _validate_skill_catalog_entry(entry)
        return


_CHAT_ROLES = frozenset({"user", "assistant", "tool", "system"})
_MAX_CHAT_SUMMARIES = 256
_MAX_CHAT_MESSAGES = 500
_CHAT_SUMMARY_TEXT_FIELDS = (
    "conversation_id",
    "title",
    "principal_id",
    "device_id",
    "started_at",
    "updated_at",
)
_CHAT_SUMMARY_FIELDS = set(_CHAT_SUMMARY_TEXT_FIELDS) | {"message_count"}


def _is_bounded_conversation_id(value: Any) -> bool:
    return (
        isinstance(value, str)
        and bool(value)
        and _bounded_safe_text("chat conversation_id", value, max_bytes=128) == value
    )


def _validate_chat_summary_entry(entry: Any, *, allow_messages: bool = False) -> None:
    if not isinstance(entry, dict):
        raise ProtocolValidationError("chat summary entry must be an object")
    allowed = _CHAT_SUMMARY_FIELDS | ({"messages"} if allow_messages else set())
    unknown = set(entry) - allowed
    if unknown:
        raise ProtocolValidationError("chat summary entry has invalid fields")
    if not _is_bounded_conversation_id(entry.get("conversation_id")):
        raise ProtocolValidationError("chat summary conversation_id is invalid")
    for field in ("title", "principal_id", "device_id", "started_at", "updated_at"):
        _bounded_safe_text(f"chat summary {field}", entry.get(field, ""), max_bytes=256)
    message_count = entry.get("message_count")
    if type(message_count) is not int or isinstance(message_count, bool) or not 0 <= message_count <= _MAX_CHAT_MESSAGES:
        raise ProtocolValidationError("chat summary message_count is invalid")


def _validate_chats_envelope(message: ProtocolMessage) -> None:
    if message.type == "chats.list":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("chats.list requires only session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) - {"device_id"}:
            raise ProtocolValidationError("chats.list body has invalid fields")
        device_id = body.get("device_id")
        if device_id is not None:
            _bounded_safe_text("chats.list device_id", device_id, max_bytes=256)
            if not device_id:
                raise ProtocolValidationError("chats.list device_id must not be empty")
        return

    if message.type == "chats.read":
        if message.session_id is None or message.reply_to is not None:
            raise ProtocolValidationError("chats.read requires only session correlation")
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"conversation_id"}:
            raise ProtocolValidationError("chats.read body has invalid fields")
        if not _is_bounded_conversation_id(body["conversation_id"]):
            raise ProtocolValidationError("chats.read conversation_id is invalid")
        return

    if message.type == "chats.list.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                "chats.list.completed requires reply and session correlation"
            )
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"chats", "truncated"} or type(body["truncated"]) is not bool:
            raise ProtocolValidationError("chats.list.completed body is invalid")
        chats = body["chats"]
        if not isinstance(chats, list) or len(chats) > _MAX_CHAT_SUMMARIES:
            raise ProtocolValidationError("chats.list.completed chats are invalid")
        for index, entry in enumerate(chats):
            _validate_chat_summary_entry(entry)
        return

    if message.type == "chats.read.completed":
        if message.session_id is None or message.reply_to is None:
            raise ProtocolValidationError(
                "chats.read.completed requires reply and session correlation"
            )
        _validate_session_only_envelope(message)
        body = dict(message.body or {})
        if set(body) != {"chat"}:
            raise ProtocolValidationError("chats.read.completed body is invalid")
        chat = body["chat"]
        if not isinstance(chat, dict):
            raise ProtocolValidationError("chats.read.completed chat is invalid")
        if set(chat) != _CHAT_SUMMARY_FIELDS | {"messages"}:
            raise ProtocolValidationError("chats.read.completed chat has invalid fields")
        _validate_chat_summary_entry(chat, allow_messages=True)
        messages = chat["messages"]
        if not isinstance(messages, list) or len(messages) > _MAX_CHAT_MESSAGES:
            raise ProtocolValidationError("chat messages are invalid")
        if chat["message_count"] != len(messages):
            raise ProtocolValidationError("chat message_count disagrees with messages")
        for entry in messages:
            if not isinstance(entry, dict) or set(entry) != {"role", "text", "timestamp"}:
                raise ProtocolValidationError("chat message entry is invalid")
            if entry["role"] not in _CHAT_ROLES:
                raise ProtocolValidationError("chat message role is invalid")
            _bounded_safe_text("chat message text", entry["text"], max_bytes=8192)
            if not entry["text"]:
                raise ProtocolValidationError("chat message text must not be empty")
            _bounded_safe_text("chat message timestamp", entry["timestamp"], max_bytes=64)
            if not entry["timestamp"]:
                raise ProtocolValidationError("chat message timestamp must not be empty")
        return


def _validate_session_only_envelope(message: ProtocolMessage) -> None:
    if any(
        value is not None
        for value in (
            message.conversation_id,
            message.turn_id,
            message.stream_id,
            message.seq,
            message.trace_id,
            message.content_type,
        )
    ) or message.flags or message.payload_count != 0:
        raise ProtocolValidationError(f"{message.type} has invalid fields")


def _validate_device_action_args(capability: str, value: Any) -> None:
    if not isinstance(value, dict):
        raise ProtocolValidationError("device action args must be an object")
    if capability == "open_uri":
        if set(value) != {"uri"}:
            raise ProtocolValidationError("open_uri args have invalid fields")
        uri = _bounded_safe_text("uri", value["uri"], max_bytes=2048)
        if not uri:
            raise ProtocolValidationError("uri must not be empty")
        return
    if capability == "open_app":
        if set(value) != {"app"}:
            raise ProtocolValidationError("open_app args have invalid fields")
        app = _bounded_safe_text("app", value["app"], max_bytes=128)
        if not app:
            raise ProtocolValidationError("app must not be empty")
        return
    raise ProtocolValidationError("unknown device capability")


def _validate_device_common(message: ProtocolMessage) -> dict[str, Any]:
    if message.session_id is None:
        raise ProtocolValidationError(f"{message.type} requires session_id")
    if message.payload_count != 0:
        raise ProtocolValidationError(f"{message.type} does not accept payload frames")
    if any(
        value is not None
        for value in (
            message.conversation_id,
            message.turn_id,
            message.stream_id,
            message.seq,
            message.content_type,
        )
    ):
        raise ProtocolValidationError(f"{message.type} has invalid correlation fields")
    if message.flags:
        raise ProtocolValidationError(f"{message.type} does not accept flags")
    return dict(message.body or {})


def _validate_device_envelope(message: ProtocolMessage) -> None:
    if message.type in {"capability.snapshot", "capability.snapshot.ok"}:
        body = _validate_device_common(message)
        if message.trace_id is not None:
            raise ProtocolValidationError(f"{message.type} does not accept trace_id")
        if message.type == "capability.snapshot":
            if message.reply_to is not None:
                raise ProtocolValidationError("capability.snapshot does not accept reply_to")
        elif message.reply_to is None:
            raise ProtocolValidationError("capability.snapshot.ok requires reply_to")
        _validate_capability_snapshot(body)
        return

    if message.type == "device.action.request":
        body = _validate_device_common(message)
        if message.reply_to is not None:
            raise ProtocolValidationError("device.action.request does not accept reply_to")
        required = {
            "action_id",
            "action_seq",
            "capability",
            "args",
            "deadline_ns",
            "idempotency",
        }
        if set(body) != required:
            raise ProtocolValidationError("device.action.request body has invalid fields")
        _validate_ascii_token("action_id", body["action_id"], max_bytes=128)
        action_seq = body["action_seq"]
        if type(action_seq) is not int or action_seq <= 0:
            raise ProtocolValidationError("device action action_seq must be positive")
        capability = _validate_device_capability_id(body["capability"])
        _validate_device_action_args(capability, body["args"])
        deadline_ns = body["deadline_ns"]
        if type(deadline_ns) is not int or deadline_ns <= 0:
            raise ProtocolValidationError("device action deadline_ns must be positive")
        if body["idempotency"] not in _DEVICE_ACTION_IDEMPOTENCY:
            raise ProtocolValidationError("invalid device action idempotency")
        return

    if message.type == "device.action.cancel":
        body = _validate_device_common(message)
        if message.reply_to is not None or message.trace_id is not None:
            raise ProtocolValidationError("device.action.cancel has invalid correlation")
        if set(body) not in ({"action_id"}, {"action_id", "reason"}):
            raise ProtocolValidationError("device.action.cancel body has invalid fields")
        _validate_ascii_token("action_id", body["action_id"], max_bytes=128)
        if "reason" in body:
            _bounded_safe_text("reason", body["reason"], max_bytes=256)
        return

    if message.type == "device.action.accepted":
        body = _validate_device_common(message)
        if message.reply_to is not None or message.trace_id is not None:
            raise ProtocolValidationError("device.action.accepted has invalid correlation")
        if set(body) != {"action_id"}:
            raise ProtocolValidationError("device.action.accepted body has invalid fields")
        _validate_ascii_token("action_id", body["action_id"], max_bytes=128)
        return

    if message.type == "device.action.result":
        body = _validate_device_common(message)
        if message.reply_to is not None or message.trace_id is not None:
            raise ProtocolValidationError("device.action.result has invalid correlation")
        if set(body) != {"action_id", "outcome"} or body.get("outcome") != "completed":
            raise ProtocolValidationError("device.action.result body has invalid fields")
        _validate_ascii_token("action_id", body["action_id"], max_bytes=128)
        return

    if message.type == "device.action.error":
        body = _validate_device_common(message)
        if message.reply_to is not None or message.trace_id is not None:
            raise ProtocolValidationError("device.action.error has invalid correlation")
        if set(body) not in ({"action_id", "code"}, {"action_id", "code", "message"}):
            raise ProtocolValidationError("device.action.error body has invalid fields")
        _validate_ascii_token("action_id", body["action_id"], max_bytes=128)
        if body["code"] not in _DEVICE_ACTION_ERROR_CODES:
            raise ProtocolValidationError("unknown device action error code")
        if "message" in body:
            _bounded_safe_text("message", body["message"], max_bytes=256)


def _message_from_mapping(data: Mapping[str, Any], limits: ProtocolLimits) -> ProtocolMessage:
    unknown = set(data) - _ALLOWED_ENVELOPE_KEYS
    if unknown:
        raise ProtocolValidationError(f"unknown envelope keys: {sorted(unknown)!r}")

    missing = {"type", "id", "timestamp_ns", "payload_count"} - set(data)
    if missing:
        raise ProtocolValidationError(f"missing required envelope keys: {sorted(missing)!r}")

    message_type = _validate_ascii_token(
        "type",
        data["type"],
        max_bytes=limits.max_type_bytes,
        allow_dot_type=True,
    )
    if message_type not in KNOWN_MESSAGE_TYPES:
        raise ProtocolValidationError(f"unsupported message type: {message_type!r}")

    request_id = _validate_ascii_token("id", data["id"], max_bytes=limits.max_id_bytes)
    timestamp_ns = _validate_nonnegative_int("timestamp_ns", data["timestamp_ns"])
    payload_count = _validate_nonnegative_int("payload_count", data["payload_count"])
    if payload_count > limits.max_payload_frames:
        raise ProtocolValidationError("payload frame count exceeds limit")

    seq = data.get("seq")
    if seq is not None:
        seq = _validate_nonnegative_int("seq", seq)

    message = ProtocolMessage(
        type=message_type,
        id=request_id,
        timestamp_ns=timestamp_ns,
        payload_count=payload_count,
        reply_to=_validate_optional_id("reply_to", data.get("reply_to"), limits),
        session_id=_validate_optional_id("session_id", data.get("session_id"), limits),
        conversation_id=_validate_optional_id("conversation_id", data.get("conversation_id"), limits),
        turn_id=_validate_optional_id("turn_id", data.get("turn_id"), limits),
        stream_id=_validate_optional_id("stream_id", data.get("stream_id"), limits),
        seq=seq,
        trace_id=_validate_optional_id("trace_id", data.get("trace_id"), limits),
        content_type=_validate_content_type(data.get("content_type")),
        flags=_validate_flags(data.get("flags")),
        body=_validate_body(data.get("body")),
    )
    _validate_audio_input_envelope(message)
    _validate_audio_output_envelope(message)
    _validate_visible_stt_envelope(message)
    _validate_tool_envelope(message)
    _validate_prolog_envelope(message)
    _validate_plugin_catalog_envelope(message)
    _validate_provider_envelope(message)
    _validate_conversation_pin_envelope(message)
    _validate_chats_envelope(message)
    _validate_context_envelope(message)
    _validate_context_compaction_envelope(message)
    _validate_device_envelope(message)
    _validate_import_envelope(message)
    return message


def _validate_payloads(
    payloads: Sequence[bytes],
    *,
    expected_count: int,
    limits: ProtocolLimits,
) -> tuple[bytes, ...]:
    if len(payloads) != expected_count:
        raise ProtocolValidationError(
            f"payload_count mismatch: envelope={expected_count}, frames={len(payloads)}"
        )
    if len(payloads) > limits.max_payload_frames:
        raise ProtocolValidationError("payload frame count exceeds limit")

    normalized: list[bytes] = []
    aggregate = 0
    for frame in payloads:
        if not isinstance(frame, bytes):
            raise ProtocolValidationError("payload frames must be bytes")
        if len(frame) > limits.max_payload_frame_bytes:
            raise ProtocolValidationError("payload frame exceeds byte limit")
        aggregate += len(frame)
        if aggregate > limits.max_payload_bytes:
            raise ProtocolValidationError("aggregate payload exceeds byte limit")
        normalized.append(frame)
    return tuple(normalized)


def _message_to_mapping(message: ProtocolMessage, limits: ProtocolLimits) -> dict[str, Any]:
    data: dict[str, Any] = {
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

    validated = _message_from_mapping(data, limits)
    if validated != message:
        raise ProtocolValidationError("message contains non-canonical field values")
    return data


def decode_message(
    frames: Sequence[bytes],
    *,
    limits: ProtocolLimits | None = None,
) -> DecodedMessage:
    limits = limits or ProtocolLimits()
    if len(frames) < 2:
        raise ProtocolValidationError("ZARA/1 message requires marker and envelope frames")
    marker = frames[0]
    if marker != PROTOCOL_MARKER:
        raise ProtocolVersionError("unsupported ZARA application protocol marker")

    envelope = _load_envelope(frames[1], limits)
    message = _message_from_mapping(envelope, limits)
    payloads = _validate_payloads(
        frames[2:],
        expected_count=message.payload_count,
        limits=limits,
    )
    _validate_audio_input_payloads(message, payloads)
    _validate_audio_output_payloads(message, payloads)
    _validate_import_payloads(message, payloads)
    _trace_wire_frame("wire_frame_received", message, frames[1], payloads)
    return DecodedMessage(message=message, payloads=payloads)


def encode_message(
    message: ProtocolMessage,
    *,
    payloads: Sequence[bytes] = (),
    limits: ProtocolLimits | None = None,
) -> list[bytes]:
    limits = limits or ProtocolLimits()
    if not isinstance(message, ProtocolMessage):
        raise ProtocolValidationError("message must be ProtocolMessage")
    normalized_payloads = _validate_payloads(
        payloads,
        expected_count=message.payload_count,
        limits=limits,
    )
    data = _message_to_mapping(message, limits)
    _validate_audio_input_payloads(message, normalized_payloads)
    _validate_audio_output_payloads(message, normalized_payloads)
    _validate_import_payloads(message, normalized_payloads)
    try:
        envelope = json.dumps(
            data,
            ensure_ascii=False,
            allow_nan=False,
            sort_keys=True,
            separators=(",", ":"),
        ).encode("utf-8")
    except (TypeError, ValueError) as error:
        raise ProtocolValidationError("message body is not strict JSON") from error
    if len(envelope) > limits.max_envelope_bytes:
        raise ProtocolValidationError("envelope exceeds byte limit")
    _trace_wire_frame("wire_frame_sent", message, envelope, normalized_payloads)
    return [PROTOCOL_MARKER, envelope, *normalized_payloads]


def _trace_wire_frame(
    event: str,
    message: ProtocolMessage,
    envelope: bytes,
    payloads: Sequence[bytes],
) -> None:
    if not debug_trace.enabled():
        return
    fields: dict[str, Any] = {
        "frame_type": message.type,
        "body_bytes": len(envelope) + sum(len(payload) for payload in payloads),
    }
    if message.seq is not None:
        fields["seq"] = message.seq
    debug_trace.emit_isolated(event, **fields)


__all__ = [
    "AUDIO_INPUT_CHANNELS",
    "AUDIO_INPUT_CODEC",
    "AUDIO_INPUT_CONTENT_TYPE",
    "AUDIO_INPUT_FRAME_BYTES",
    "AUDIO_INPUT_FRAME_SAMPLES",
    "AUDIO_INPUT_SAMPLE_RATE",
    "AUDIO_OUTPUT_CODEC",
    "AUDIO_OUTPUT_CONTENT_TYPE",
    "CLIENT_MESSAGE_TYPES",
    "DecodedMessage",
    "IMPORT_CHANNEL_ID_MAX_BYTES",
    "IMPORT_CLIENT_MESSAGE_TYPES",
    "IMPORT_EXCLUDE_ID_MAX_BYTES",
    "IMPORT_MAX_CHUNK_BYTES",
    "IMPORT_MAX_EXCLUDE_IDS",
    "IMPORT_NAME_MAX_BYTES",
    "IMPORT_SERVER_MESSAGE_TYPES",
    "IMPORT_SHA256_HEX_LENGTH",
    "IMPORT_SOURCE_MAX_BYTES",
    "IMPORT_UPLOAD_CONTENT_TYPE",
    "IMPORT_UPLOAD_ID_MAX_BYTES",
    "KNOWN_MESSAGE_TYPES",
    "MAX_IMPORT_RESULT_JSON_BYTES",
    "MAX_TOOL_DIFF_CHARS",
    "MAX_TOOL_INPUTS_BYTES",
    "MAX_TOOL_INPUTS_CHARS",
    "MAX_TOOL_RESULT_CHARS",
    "PROTOCOL_MARKER",
    "ProtocolLimits",
    "ProtocolMessage",
    "ProtocolValidationError",
    "ProtocolVersionError",
    "RESERVED_MESSAGE_TYPES",
    "SERVER_MESSAGE_TYPES",
    "ZaraProtocolError",
    "decode_message",
    "encode_message",
]
