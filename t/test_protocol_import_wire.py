"""Wire contract tests for the chunked chat-import transport (issue #539b).

The android client half (android/.../runtime/ZaraImportWire.kt) is the
binding codec reference; every vector below is ported byte-for-byte from
android/.../runtime/ZaraImportWireTest.kt so both halves pin the same wire.
"""

from __future__ import annotations

import asyncio
import json
import time

import pytest
import zmq

from zara.protocol import (
    CLIENT_MESSAGE_TYPES,
    IMPORT_CHANNEL_ID_MAX_BYTES,
    IMPORT_EXCLUDE_ID_MAX_BYTES,
    IMPORT_MAX_CHUNK_BYTES,
    IMPORT_MAX_EXCLUDE_IDS,
    IMPORT_NAME_MAX_BYTES,
    IMPORT_SOURCE_MAX_BYTES,
    IMPORT_UPLOAD_ID_MAX_BYTES,
    IMPORT_UPLOAD_CONTENT_TYPE,
    MAX_IMPORT_RESULT_JSON_BYTES,
    ProtocolMessage,
    ProtocolValidationError,
    SERVER_MESSAGE_TYPES,
    decode_message,
    encode_message,
)
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    import_receipt_body,
    project_import_result,
)
from zara.runtime.backend import UnsupportedRuntimeCommand
from zara.runtime.commands import (
    ImportForget,
    ImportResultReceipt,
    ImportRun,
    ImportUploadAcceptedReceipt,
    ImportUploadBegin,
    ImportUploadCancelledReceipt,
    ImportUploadCancel,
    ImportUploadChunkAcceptedReceipt,
    ImportUploadChunk,
    ImportUploadCommit,
    ImportUploadCommittedReceipt,
    SubmitTurn,
)
from zara.server import ServerState

MARKER = b"ZARA/1"

ANDROID_BEGIN = (
    '{"body":{"name":"threads.zip","size_bytes":5497558138,"upload_id":"upload-1"},'
    '"id":"req-1","payload_count":0,"session_id":"session-1","timestamp_ns":1,'
    '"type":"import.upload.begin"}'
)
ANDROID_CHUNK_ENVELOPE = (
    '{"content_type":"application/octet-stream","id":"req-2","payload_count":1,'
    '"seq":7,"session_id":"session-1","stream_id":"upload-1","timestamp_ns":2,'
    '"type":"import.upload.chunk"}'
)
ANDROID_CHUNK_FIRST_ENVELOPE = (
    '{"content_type":"application/octet-stream","id":"req-2","payload_count":1,'
    '"seq":1,"session_id":"session-1","stream_id":"upload-1","timestamp_ns":2,'
    '"type":"import.upload.chunk"}'
)
ANDROID_COMMIT = (
    '{"body":{"sha256":"' + "a" * 64 + '","upload_id":"upload-1"},'
    '"id":"req-3","payload_count":0,"session_id":"session-1","timestamp_ns":3,'
    '"type":"import.upload.commit"}'
)
ANDROID_CANCEL = (
    '{"body":{"upload_id":"upload-1"},"id":"req-4","payload_count":0,'
    '"session_id":"session-1","timestamp_ns":4,"type":"import.upload.cancel"}'
)
ANDROID_RUN = (
    '{"body":{"consent":true,"dry_run":false,"exclude_conversation_ids":["id-1","id-3"],'
    '"provider":"auto","upload_id":"upload-1"},"id":"req-5","payload_count":0,'
    '"session_id":"session-1","timestamp_ns":5,"type":"import.run"}'
)
ANDROID_FORGET = (
    '{"body":{"consent":false,"source":"chatgpt"},"id":"req-6","payload_count":0,'
    '"session_id":"session-1","timestamp_ns":6,"type":"import.forget"}'
)
ANDROID_FORGET_SCOPED = (
    '{"body":{"channel_id":"chan-9","consent":true,"source":"discord"},'
    '"id":"req-7","payload_count":0,"session_id":"session-1","timestamp_ns":7,'
    '"type":"import.forget"}'
)

ANDROID_ACCEPTED_REPLY = (
    '{"body":{"chunk_size":524288,"upload_id":"upload-1"},"id":"ack-1","payload_count":0,'
    '"reply_to":"req-1","session_id":"session-1","timestamp_ns":2,'
    '"type":"import.upload.accepted"}'
)
ANDROID_CHUNK_ACCEPTED_REPLY = (
    '{"body":{"received_bytes":1048576,"seq":2,"upload_id":"upload-1"},"id":"ack-2",'
    '"payload_count":0,"reply_to":"req-2","session_id":"session-1","timestamp_ns":3,'
    '"type":"import.upload.chunk.accepted"}'
)
ANDROID_COMMITTED_REPLY = (
    '{"body":{"received_bytes":5497558138,"sha256_verified":true,"upload_id":"upload-1"},'
    '"id":"ack-3","payload_count":0,"reply_to":"req-3","session_id":"session-1",'
    '"timestamp_ns":4,"type":"import.upload.committed"}'
)
ANDROID_CANCELLED_REPLY = (
    '{"body":{"upload_id":"upload-1"},"id":"ack-4","payload_count":0,"reply_to":"req-4",'
    '"session_id":"session-1","timestamp_ns":5,"type":"import.upload.cancelled"}'
)
ANDROID_RUN_COMPLETED_REPLY = (
    '{"body":{"result":{"status":"preview","provider":"chatgpt"}},"id":"ack-5",'
    '"payload_count":0,"reply_to":"req-5","session_id":"session-1","timestamp_ns":6,'
    '"type":"import.run.completed"}'
)
ANDROID_FORGET_COMPLETED_REPLY = (
    '{"body":{"result":{"status":"purged","deleted":13}},"id":"ack-6","payload_count":0,'
    '"reply_to":"req-6","session_id":"session-1","timestamp_ns":7,'
    '"type":"import.forget.completed"}'
)

ANDROID_REPLY_VECTORS = (
    ("import.upload.accepted", ANDROID_ACCEPTED_REPLY),
    ("import.upload.chunk.accepted", ANDROID_CHUNK_ACCEPTED_REPLY),
    ("import.upload.committed", ANDROID_COMMITTED_REPLY),
    ("import.upload.cancelled", ANDROID_CANCELLED_REPLY),
    ("import.run.completed", ANDROID_RUN_COMPLETED_REPLY),
    ("import.forget.completed", ANDROID_FORGET_COMPLETED_REPLY),
)


def frames(*envelopes: str, payloads: tuple[bytes, ...] = ()) -> list[bytes]:
    return [MARKER, *[envelope.encode("utf-8") for envelope in envelopes], *payloads]


def test_import_message_types_join_the_closed_type_sets():
    for message_type in (
        "import.upload.begin",
        "import.upload.chunk",
        "import.upload.commit",
        "import.upload.cancel",
        "import.run",
        "import.forget",
    ):
        assert message_type in CLIENT_MESSAGE_TYPES
    for message_type in (
        "import.upload.accepted",
        "import.upload.chunk.accepted",
        "import.upload.committed",
        "import.upload.cancelled",
        "import.run.completed",
        "import.forget.completed",
    ):
        assert message_type in SERVER_MESSAGE_TYPES


def test_android_upload_begin_vector_decodes_byte_for_byte():
    decoded = decode_message(frames(ANDROID_BEGIN))
    message = decoded.message
    assert message.type == "import.upload.begin"
    assert message.id == "req-1"
    assert message.session_id == "session-1"
    assert message.payload_count == 0
    assert message.body == {
        "name": "threads.zip",
        "size_bytes": 5497558138,
        "upload_id": "upload-1",
    }
    assert encode_message(message) == frames(ANDROID_BEGIN)


def test_android_upload_chunk_vector_decodes_byte_for_byte():
    payload = bytes(range(64))
    decoded = decode_message(frames(ANDROID_CHUNK_ENVELOPE, payloads=(payload,)))
    message = decoded.message
    assert message.type == "import.upload.chunk"
    assert message.stream_id == "upload-1"
    assert message.seq == 7
    assert message.content_type == IMPORT_UPLOAD_CONTENT_TYPE
    assert message.payload_count == 1
    assert message.body is None
    assert decoded.payloads == (payload,)
    assert encode_message(message, payloads=(payload,)) == frames(
        ANDROID_CHUNK_ENVELOPE, payloads=(payload,)
    )


def test_android_commit_cancel_run_and_forget_vectors_decode_byte_for_byte():
    for vector in (ANDROID_COMMIT, ANDROID_CANCEL, ANDROID_RUN, ANDROID_FORGET):
        decoded = decode_message(frames(vector))
        assert encode_message(decoded.message) == frames(vector)


def test_android_scoped_forget_vector_decodes_with_optional_channel():
    decoded = decode_message(frames(ANDROID_FORGET_SCOPED))
    assert decoded.message.body == {
        "consent": True,
        "source": "discord",
        "channel_id": "chan-9",
    }
    canonical = encode_message(decoded.message)
    assert json.loads(canonical[1].decode("utf-8"))["body"] == {
        "channel_id": "chan-9",
        "consent": True,
        "source": "discord",
    }


@pytest.mark.parametrize(("message_type", "vector"), ANDROID_REPLY_VECTORS)
def test_android_reply_vectors_decode(message_type: str, vector: str):
    decoded = decode_message(frames(vector))
    assert decoded.message.type == message_type
    assert decoded.message.reply_to == decoded.message.reply_to
    assert decoded.payloads == ()


def test_reply_reencode_stays_inside_the_android_envelope_key_set():
    android_envelope_keys = {
        "type",
        "id",
        "reply_to",
        "session_id",
        "seq",
        "timestamp_ns",
        "content_type",
        "payload_count",
        "body",
    }
    for _message_type, vector in ANDROID_REPLY_VECTORS:
        decoded = decode_message(frames(vector))
        encoded = json.loads(encode_message(decoded.message)[1].decode("utf-8"))
        assert set(encoded) <= android_envelope_keys


def test_daemon_reply_bodies_carry_exactly_the_decoded_key_sets():
    expected_bodies = {
        "import.upload.accepted": {"chunk_size", "upload_id"},
        "import.upload.chunk.accepted": {"received_bytes", "seq", "upload_id"},
        "import.upload.committed": {"received_bytes", "sha256_verified", "upload_id"},
        "import.upload.cancelled": {"upload_id"},
        "import.run.completed": {"result"},
        "import.forget.completed": {"result"},
    }
    for message_type, vector in ANDROID_REPLY_VECTORS:
        decoded = decode_message(frames(vector))
        assert set(decoded.message.body) == expected_bodies[message_type]


def _command_message(message_type: str, body=None, **overrides) -> ProtocolMessage:
    values = {
        "type": message_type,
        "id": "req-x",
        "session_id": "session-1",
        "timestamp_ns": 1,
        "payload_count": 0,
        "body": body,
    }
    values.update(overrides)
    return ProtocolMessage(**values)


@pytest.mark.parametrize(
    ("field", "bad"),
    [
        ("upload_id", "upload 1"),
        ("upload_id", ""),
        ("upload_id", "u" * (IMPORT_UPLOAD_ID_MAX_BYTES + 1)),
        ("upload_id", "up/one"),
    ],
)
def test_upload_id_bounds_fail_closed(field: str, bad: str):
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_begin_envelope(**{field: bad})))


def test_upload_id_accepts_every_android_token_character():
    decoded = decode_message(frames(_begin_envelope(upload_id="A9_.:-z")))
    assert decoded.message.body["upload_id"] == "A9_.:-z"


def _begin_envelope(**body_overrides) -> str:
    body = {"name": "threads.zip", "size_bytes": 10, "upload_id": "upload-1"}
    body.update(body_overrides)
    return (
        json.dumps(
            {
                "body": body,
                "id": "req-1",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 1,
                "type": "import.upload.begin",
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


def _chunk_envelope(**overrides) -> str:
    values = {
        "content_type": "application/octet-stream",
        "id": "req-2",
        "payload_count": 1,
        "seq": 1,
        "session_id": "session-1",
        "stream_id": "upload-1",
        "timestamp_ns": 2,
        "type": "import.upload.chunk",
    }
    values.update(overrides)
    return json.dumps(values, sort_keys=True, separators=(",", ":"))


def _commit_envelope(**body_overrides) -> str:
    body = {"sha256": "b" * 64, "upload_id": "upload-1"}
    body.update(body_overrides)
    return (
        json.dumps(
            {
                "body": body,
                "id": "req-3",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 3,
                "type": "import.upload.commit",
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


def _run_envelope(**body_overrides) -> str:
    body = {
        "consent": True,
        "dry_run": False,
        "exclude_conversation_ids": ["id-1"],
        "provider": "auto",
        "upload_id": "upload-1",
    }
    body.update(body_overrides)
    return (
        json.dumps(
            {
                "body": body,
                "id": "req-5",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 5,
                "type": "import.run",
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


def _forget_envelope(**body_overrides) -> str:
    body = {"consent": False, "source": "chatgpt"}
    body.update(body_overrides)
    return (
        json.dumps(
            {
                "body": body,
                "id": "req-6",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 6,
                "type": "import.forget",
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


def _typed_envelope(message_type: str, body) -> str:
    return (
        json.dumps(
            {
                "body": body,
                "id": "req-x",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 1,
                "type": message_type,
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


@pytest.mark.parametrize(
    "body",
    [
        {"name": "", "size_bytes": 1, "upload_id": "upload-1"},
        {"name": "n" * (IMPORT_NAME_MAX_BYTES + 1), "size_bytes": 1, "upload_id": "u"},
        {"name": "ok.zip", "size_bytes": -1, "upload_id": "u"},
        {"name": "ok.zip", "size_bytes": 1.5, "upload_id": "u"},
        {"name": "ok.zip", "size_bytes": 1, "upload_id": "u", "extra": True},
        {"name": "ok.zip", "size_bytes": 1},
        {"size_bytes": 1, "upload_id": "u"},
    ],
)
def test_upload_begin_body_bounds_fail_closed(body):
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_typed_envelope("import.upload.begin", body)))


def test_upload_begin_accepts_the_exact_name_byte_boundary():
    name = "é" * 128
    assert len(name.encode("utf-8")) == IMPORT_NAME_MAX_BYTES
    decoded = decode_message(frames(_begin_envelope(name=name)))
    assert decoded.message.body["name"] == name
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_begin_envelope(name=name + "x")))


@pytest.mark.parametrize(
    ("overrides", "payloads"),
    [
        ({"seq": 0}, (b"x",)),
        ({"payload_count": 1, "seq": "1"}, (b"x",)),
        ({"content_type": "text/plain"}, (b"x",)),
        ({"payload_count": 0}, (b"x",)),
        ({"payload_count": 1, "body": {}}, (b"x",)),
        ({}, ()),
        ({}, (b"x", b"y")),
    ],
)
def test_upload_chunk_envelope_shapes_fail_closed(overrides, payloads):
    envelope = _chunk_envelope(**overrides)
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope, payloads=payloads))


def test_upload_chunk_payload_size_bounds():
    exactly_one_mib = bytes(IMPORT_MAX_CHUNK_BYTES)
    decoded = decode_message(frames(_chunk_envelope(), payloads=(exactly_one_mib,)))
    assert decoded.payloads[0] == exactly_one_mib
    with pytest.raises(ProtocolValidationError):
        decode_message(
            frames(_chunk_envelope(), payloads=(bytes(IMPORT_MAX_CHUNK_BYTES + 1),))
        )
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_chunk_envelope(), payloads=(b"",)))


@pytest.mark.parametrize(
    "body",
    [
        {"sha256": "abc", "upload_id": "u"},
        {"sha256": "A" * 64, "upload_id": "u"},
        {"sha256": "g" * 64, "upload_id": "u"},
        {"sha256": "a" * 63, "upload_id": "u"},
        {"sha256": "a" * 65, "upload_id": "u"},
        {"upload_id": "u"},
        {"sha256": "a" * 64, "upload_id": "u", "received_bytes": 5},
    ],
)
def test_upload_commit_body_bounds_fail_closed(body):
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_typed_envelope("import.upload.commit", body)))


@pytest.mark.parametrize("body", [{"upload_id": "u", "force": True}, {}])
def test_upload_cancel_body_bounds_fail_closed(body):
    envelope = (
        json.dumps(
            {
                "body": body,
                "id": "req-4",
                "payload_count": 0,
                "session_id": "session-1",
                "timestamp_ns": 4,
                "type": "import.upload.cancel",
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope))


@pytest.mark.parametrize(
    "body",
    [
        {"consent": True, "dry_run": False, "provider": "auto", "upload_id": "u"},
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": "id-1",
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": ["id-1"] * (IMPORT_MAX_EXCLUDE_IDS + 1),
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": ["x" * (IMPORT_EXCLUDE_ID_MAX_BYTES + 1)],
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": [""],
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": [7],
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": 1,
            "exclude_conversation_ids": [],
            "provider": "auto",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": [],
            "provider": "not a provider!",
            "upload_id": "u",
        },
        {
            "consent": True,
            "dry_run": False,
            "exclude_conversation_ids": [],
            "provider": "p" * 129,
            "upload_id": "u",
        },
    ],
)
def test_run_body_bounds_fail_closed(body):
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_typed_envelope("import.run", body)))


def test_run_accepts_five_hundred_exclusions_at_the_boundary():
    exclusions = [f"id-{index}" for index in range(IMPORT_MAX_EXCLUDE_IDS)]
    decoded = decode_message(frames(_run_envelope(exclude_conversation_ids=exclusions)))
    assert decoded.message.body["exclude_conversation_ids"] == exclusions


@pytest.mark.parametrize(
    "body",
    [
        {"consent": True},
        {"consent": True, "source": ""},
        {"consent": True, "source": "s" * (IMPORT_SOURCE_MAX_BYTES + 1)},
        {"consent": True, "source": "chatgpt", "channel_id": ""},
        {"consent": True, "source": "chatgpt", "channel_id": "c" * (IMPORT_CHANNEL_ID_MAX_BYTES + 1)},
        {"consent": 1, "source": "chatgpt"},
        {"consent": True, "source": "chatgpt", "provider": "auto"},
    ],
)
def test_forget_body_bounds_fail_closed(body):
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_typed_envelope("import.forget", body)))


@pytest.mark.parametrize(
    "message_type",
    [
        "import.upload.begin",
        "import.upload.commit",
        "import.upload.cancel",
        "import.run",
        "import.forget",
    ],
)
def test_commands_reject_stream_seq_content_and_missing_session(message_type):
    builders = {
        "import.upload.begin": _begin_envelope,
        "import.upload.commit": _commit_envelope,
        "import.upload.cancel": lambda: json.dumps(
            {
                "body": {"upload_id": "u"},
                "id": "r",
                "payload_count": 0,
                "session_id": "s",
                "timestamp_ns": 1,
                "type": "import.upload.cancel",
            },
            sort_keys=True,
            separators=(",", ":"),
        ),
        "import.run": _run_envelope,
        "import.forget": _forget_envelope,
    }
    envelope = builders[message_type]()
    data = json.loads(envelope)
    del data["session_id"]
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))

    data = json.loads(envelope)
    data["seq"] = 3
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))

    data = json.loads(envelope)
    data["stream_id"] = "upload-1"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))


def test_commands_reject_reply_to_correlation():
    data = json.loads(ANDROID_BEGIN)
    data["reply_to"] = "other"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("chunk_size", 0),
        ("chunk_size", -5),
        ("chunk_size", 1.0),
        ("chunk_size", "big"),
    ],
)
def test_accepted_reply_rejects_invalid_chunk_size(field: str, value):
    envelope = _reply_envelope(
        "import.upload.accepted", {"chunk_size": 4096, "upload_id": "u"}, **{field: value}
    )
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope))


def _reply_envelope(message_type: str, body, **body_overrides) -> str:
    body = dict(body)
    body.update(body_overrides)
    return (
        json.dumps(
            {
                "body": body,
                "id": "ack-x",
                "payload_count": 0,
                "reply_to": "req-x",
                "session_id": "session-1",
                "timestamp_ns": 2,
                "type": message_type,
            },
            sort_keys=True,
            separators=(",", ":"),
        )
    )


@pytest.mark.parametrize(
    ("message_type", "body", "overrides"),
    [
        ("import.upload.chunk.accepted", {"received_bytes": 1, "seq": 1, "upload_id": "u"}, {"seq": 0}),
        ("import.upload.chunk.accepted", {"received_bytes": -1, "seq": 1, "upload_id": "u"}, {}),
        ("import.upload.committed", {"received_bytes": 1, "sha256_verified": 1, "upload_id": "u"}, {}),
        ("import.upload.committed", {"received_bytes": 1, "sha256_verified": True, "upload_id": "u"}, {"extra": 1}),
        ("import.run.completed", {"result": None}, {}),
        ("import.run.completed", {"wrong": True}, {}),
    ],
)
def test_reply_bodies_fail_closed(message_type: str, body, overrides):
    envelope = _reply_envelope(message_type, body, **overrides)
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope))


def test_replies_reject_envelope_seq_stream_and_content_fields():
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["seq"] = 1
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["stream_id"] = "upload-1"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["content_type"] = "application/octet-stream"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))


def test_replies_require_reply_to_correlation():
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    del data["reply_to"]
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))


def test_import_result_ceiling_constant_matches_the_android_decode_cap():
    assert MAX_IMPORT_RESULT_JSON_BYTES == 56_000


def test_import_chunk_cap_matches_the_server_payload_frame_limit():
    from zara.protocol import ProtocolLimits

    assert IMPORT_MAX_CHUNK_BYTES == ProtocolLimits().max_payload_frame_bytes == 1024 * 1024


def test_upload_id_non_ascii_fails_closed():
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_begin_envelope(upload_id="upload-é")))


def test_bounded_text_lone_surrogate_fails_closed():
    surrogate_name = json.loads('"bad-\\ud800-name"')
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_begin_envelope(name=surrogate_name)))
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_typed_envelope("import.forget", {"consent": True, "source": surrogate_name})))


def test_chunk_envelope_requires_stream_id_and_seq():
    with pytest.raises(ProtocolValidationError):
        decode_message(
            encode_message(
                ProtocolMessage(
                    type="import.upload.chunk",
                    id="req-2",
                    session_id="session-1",
                    timestamp_ns=2,
                    payload_count=1,
                    content_type=IMPORT_UPLOAD_CONTENT_TYPE,
                    seq=1,
                ),
                payloads=(b"x",),
            )
        )
    with pytest.raises(ProtocolValidationError):
        decode_message(
            encode_message(
                ProtocolMessage(
                    type="import.upload.chunk",
                    id="req-2",
                    session_id="session-1",
                    timestamp_ns=2,
                    payload_count=1,
                    stream_id="upload-1",
                    content_type=IMPORT_UPLOAD_CONTENT_TYPE,
                ),
                payloads=(b"x",),
            )
        )


def _envelope_with(message_type: str, body, **envelope_overrides) -> str:
    data = {
        "body": body,
        "id": "req-x",
        "payload_count": 0,
        "session_id": "session-1",
        "timestamp_ns": 1,
        "type": message_type,
    }
    data.update(envelope_overrides)
    return json.dumps(data, sort_keys=True, separators=(",", ":"))


def test_commands_reject_payload_frames():
    begin_body = {"name": "threads.zip", "size_bytes": 1, "upload_id": "upload-1"}
    envelope = _envelope_with(
        "import.upload.begin", begin_body, payload_count=1
    )
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope, payloads=(b"unexpected",)))


def test_run_rejects_non_string_provider():
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_run_envelope(provider=7)))


def test_run_rejects_surrogate_provider():
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_run_envelope(provider=json.loads('"bad-\\ud800-provider"'))))


def test_replies_reject_conversation_turn_and_payload_fields():
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["conversation_id"] = "conv-1"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["turn_id"] = "turn-1"
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":"))))
    data = json.loads(ANDROID_ACCEPTED_REPLY)
    data["payload_count"] = 1
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(json.dumps(data, sort_keys=True, separators=(",", ":")), payloads=(b"x",)))


@pytest.mark.parametrize(
    ("message_type", "body", "overrides"),
    [
        ("import.upload.accepted", {"upload_id": "u"}, {}),
        ("import.upload.accepted", {"chunk_size": 1, "upload_id": "u"}, {"received_bytes": 1}),
        ("import.upload.chunk.accepted", {"received_bytes": 1, "upload_id": "u"}, {}),
        ("import.upload.chunk.accepted", {"seq": 1, "upload_id": "u"}, {}),
        ("import.upload.committed", {"sha256_verified": True, "upload_id": "u"}, {}),
        ("import.upload.committed", {"received_bytes": 1, "upload_id": "u"}, {}),
        ("import.upload.committed", {"received_bytes": 1, "sha256_verified": True}, {}),
        ("import.upload.committed", {"received_bytes": 1, "sha256_verified": True, "upload_id": "u"}, {"received_bytes": "5"}),
    ],
)
def test_reply_body_key_sets_fail_closed(message_type: str, body, overrides):
    envelope = _reply_envelope(message_type, body, **overrides)
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope))


def _runtime_message(message_type: str, body=None, **overrides) -> ProtocolMessage:
    values = {
        "type": message_type,
        "id": "req-x",
        "session_id": "session-1",
        "timestamp_ns": 1,
        "payload_count": 0,
        "body": body,
    }
    values.update(overrides)
    return ProtocolMessage(**values)


def _preview_result(rows: int = 2) -> dict:
    conversations = [
        {
            "conversation_id": f"conv-{index}",
            "title": f"Conversation {index}",
            "memory_scope": "personal",
            "dated": True,
            "is_do_not_remember": index % 2 == 1,
            "excluded": False,
            "msg_counts": {"user": index + 1},
        }
        for index in range(rows)
    ]
    return {
        "status": "preview",
        "provider": "chatgpt",
        "path": "/tmp/export.zip",
        "export_sha": "sha-abc123",
        "conversation_count": rows,
        "date_window": {
            "earliest": "2025-01-01T00:00:00+00:00",
            "latest": "2026-01-01T00:00:00+00:00",
            "undated": 0,
        },
        "model_eras": {"synthetic-model": rows},
        "scopes": {"personal": rows, "social": 0},
        "account_email_masked": "p***@e***",
        "excluded_conversation_ids": [],
        "do_not_remember": ["conv-1"],
        "conversations_truncated": False,
        "conversations": conversations,
        "consent_hint": "dry-run preview: nothing was stored.",
    }


def _imported_result(record_ids: int = 2) -> dict:
    return {
        "status": "imported",
        "source": "chatgpt",
        "path": "/tmp/export.zip",
        "export_sha": "sha-abc123",
        "personal": {
            "stored": record_ids,
            "record_ids": [f"mem-{index}" for index in range(record_ids)],
            "skipped_excluded": 1,
            "skipped_do_not_remember": 0,
        },
        "social": None,
        "manifest_updated": True,
        "forget_hint": "forget_chat_import(source='chatgpt')",
    }


def test_begin_maps_to_the_import_upload_begin_command():
    message = _runtime_message(
        "import.upload.begin",
        body={"name": "threads.zip", "size_bytes": 5497558138, "upload_id": "upload-1"},
    )
    command = command_from_message(message)
    assert command == ImportUploadBegin(
        request_id="req-x",
        upload_id="upload-1",
        name="threads.zip",
        size_bytes=5497558138,
    )


def test_chunk_maps_to_the_import_upload_chunk_command_with_payload():
    message = _runtime_message(
        "import.upload.chunk",
        stream_id="upload-1",
        seq=7,
        content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        payload_count=1,
        body=None,
    )
    payload = bytes(range(64))
    command = command_from_message(message, payloads=(payload,))
    assert command == ImportUploadChunk(
        request_id="req-x",
        upload_id="upload-1",
        seq=7,
        payload=payload,
    )


def test_chunk_without_exactly_one_payload_frame_is_refused():
    message = _runtime_message(
        "import.upload.chunk",
        stream_id="upload-1",
        seq=1,
        content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        payload_count=1,
    )
    with pytest.raises(RuntimeCodecError):
        command_from_message(message, payloads=())
    with pytest.raises(RuntimeCodecError):
        command_from_message(message, payloads=(b"a", b"b"))


def test_commit_cancel_run_and_forget_map_to_typed_commands():
    commit = command_from_message(
        _runtime_message(
            "import.upload.commit",
            body={"sha256": "a" * 64, "upload_id": "upload-1"},
        )
    )
    assert commit == ImportUploadCommit(
        request_id="req-x", upload_id="upload-1", sha256="a" * 64
    )

    cancel = command_from_message(
        _runtime_message("import.upload.cancel", body={"upload_id": "upload-1"})
    )
    assert cancel == ImportUploadCancel(request_id="req-x", upload_id="upload-1")

    run = command_from_message(
        _runtime_message(
            "import.run",
            body={
                "consent": True,
                "dry_run": False,
                "exclude_conversation_ids": ["id-1", "id-3"],
                "provider": "auto",
                "upload_id": "upload-1",
            },
        )
    )
    assert run == ImportRun(
        request_id="req-x",
        upload_id="upload-1",
        provider="auto",
        dry_run=False,
        consent=True,
        exclude_conversation_ids=("id-1", "id-3"),
    )

    forget = command_from_message(
        _runtime_message(
            "import.forget",
            body={"consent": True, "source": "discord", "channel_id": "chan-9"},
        )
    )
    assert forget == ImportForget(
        request_id="req-x", source="discord", channel_id="chan-9", consent=True
    )

    bare_forget = command_from_message(
        _runtime_message(
            "import.forget", body={"consent": False, "source": "chatgpt"}
        )
    )
    assert bare_forget == ImportForget(
        request_id="req-x", source="chatgpt", channel_id="", consent=False
    )


@pytest.mark.parametrize(
    ("message_type", "body"),
    [
        ("import.upload.begin", {"name": "ok.zip", "size_bytes": 1}),
        ("import.upload.begin", {"name": "ok.zip", "size_bytes": 1, "upload_id": "bad id"}),
        ("import.upload.commit", {"sha256": "short", "upload_id": "u"}),
        ("import.upload.cancel", {}),
        (
            "import.run",
            {
                "consent": True,
                "dry_run": False,
                "exclude_conversation_ids": "id-1",
                "provider": "auto",
                "upload_id": "u",
            },
        ),
        ("import.forget", {"consent": True, "source": "chatgpt", "bogus": 1}),
    ],
)
def test_malformed_import_bodies_are_refused_by_the_codec(message_type: str, body):
    with pytest.raises(RuntimeCodecError):
        command_from_message(_runtime_message(message_type, body=body))


def test_codec_chunk_without_stream_correlation_is_refused():
    message = _runtime_message(
        "import.upload.chunk",
        content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        payload_count=1,
    )
    with pytest.raises(RuntimeCodecError):
        command_from_message(message, payloads=(b"x",))
    message = _runtime_message(
        "import.upload.chunk",
        stream_id="upload-1",
        content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        payload_count=1,
    )
    with pytest.raises(RuntimeCodecError):
        command_from_message(message, payloads=(b"x",))


@pytest.mark.parametrize(
    ("message_type", "body"),
    [
        ("import.upload.begin", {"name": 7, "size_bytes": 1, "upload_id": "u"}),
        ("import.upload.begin", {"name": "ok.zip", "size_bytes": -1, "upload_id": "u"}),
        ("import.upload.commit", {"sha256": "short", "upload_id": "u"}),
        ("import.upload.cancel", {"upload_id": "bad id"}),
        (
            "import.run",
            {
                "consent": 1,
                "dry_run": False,
                "exclude_conversation_ids": [],
                "provider": "auto",
                "upload_id": "u",
            },
        ),
        (
            "import.run",
            {
                "consent": True,
                "dry_run": False,
                "exclude_conversation_ids": [],
                "provider": "auto",
                "upload_id": "bad id",
            },
        ),
        ("import.forget", {"consent": True, "source": ""}),
        ("import.forget", {"consent": True, "source": "chatgpt", "channel_id": 9}),
    ],
)
def test_codec_value_validation_maps_to_runtime_codec_errors(message_type: str, body):
    with pytest.raises(RuntimeCodecError):
        command_from_message(_runtime_message(message_type, body=body))


def test_accepted_receipt_body_matches_the_android_decoder():
    body = import_receipt_body(
        ImportUploadAcceptedReceipt(
            request_id="ack-1", upload_id="upload-1", chunk_size=524288
        )
    )
    assert body == {"chunk_size": 524288, "upload_id": "upload-1"}


def test_chunk_accepted_receipt_body_matches_the_android_decoder():
    body = import_receipt_body(
        ImportUploadChunkAcceptedReceipt(
            request_id="ack-2", upload_id="upload-1", seq=2, received_bytes=1048576
        )
    )
    assert body == {"received_bytes": 1048576, "seq": 2, "upload_id": "upload-1"}


def test_committed_receipt_body_matches_the_android_decoder():
    body = import_receipt_body(
        ImportUploadCommittedReceipt(
            request_id="ack-3",
            upload_id="upload-1",
            received_bytes=5497558138,
            sha256_verified=True,
        )
    )
    assert body == {
        "received_bytes": 5497558138,
        "sha256_verified": True,
        "upload_id": "upload-1",
    }


def test_cancelled_receipt_body_matches_the_android_decoder():
    body = import_receipt_body(
        ImportUploadCancelledReceipt(request_id="ack-4", upload_id="upload-1")
    )
    assert body == {"upload_id": "upload-1"}


def test_result_receipt_bodies_pass_the_plugin_result_through():
    result = {"status": "preview", "provider": "chatgpt"}
    run_body = import_receipt_body(
        ImportResultReceipt(request_id="ack-5", result=result)
    )
    assert run_body == {"result": {"status": "preview", "provider": "chatgpt"}}

    forget_body = import_receipt_body(
        ImportResultReceipt(request_id="ack-6", result={"status": "purged", "deleted": 13})
    )
    assert forget_body == {"result": {"status": "purged", "deleted": 13}}


def test_result_receipt_accepts_json_string_payloads():
    body = import_receipt_body(
        ImportResultReceipt(
            request_id="ack-5",
            result=json.dumps({"status": "preview", "provider": "chatgpt"}),
        )
    )
    assert body == {"result": {"status": "preview", "provider": "chatgpt"}}


def test_result_receipt_refuses_non_json_and_non_object_payloads():
    with pytest.raises(RuntimeCodecError):
        import_receipt_body(
            ImportResultReceipt(request_id="ack-5", result="not json {")
        )
    with pytest.raises(RuntimeCodecError):
        import_receipt_body(
            ImportResultReceipt(request_id="ack-5", result=[1, 2, 3])
        )


def test_import_receipt_body_refuses_non_import_receipts():
    from zara.runtime.commands import CommandReceipt

    with pytest.raises(RuntimeCodecError):
        import_receipt_body(CommandReceipt(request_id="ack-x"))


def test_result_projection_keeps_small_results_verbatim():
    result = _preview_result(rows=3)
    assert project_import_result(result) == result


def test_result_projection_trims_preview_rows_with_the_truncation_flag():
    result = _preview_result(rows=400)
    projected = project_import_result(result)
    assert len(projected["conversations"]) < 400
    assert projected["conversations_truncated"] is True
    assert projected["conversation_count"] == 400


def test_result_projection_trims_record_ids_with_a_marker_and_keeps_counts():
    result = _imported_result(record_ids=5000)
    projected = project_import_result(result)
    assert len(projected["personal"]["record_ids"]) < 5000
    assert projected["personal"]["record_ids_truncated"] is True
    assert projected["personal"]["stored"] == 5000


def test_result_projection_bounds_partial_state_paths():
    result = {
        "status": "error",
        "error": "import failed before completion",
        "source": "chatgpt",
        "path": "/tmp/export.zip",
        "partial_state": {
            "social": {"stored": 4000, "record_ids": [f"s-{i}" for i in range(4000)]},
            "personal": {"stored": 2, "record_ids": ["p-1", "p-2"]},
        },
        "recovery_hint": "forget_chat_import(source='chatgpt') removes them",
    }
    projected = project_import_result(result)
    assert len(projected["partial_state"]["social"]["record_ids"]) < 4000
    assert projected["partial_state"]["social"]["record_ids_truncated"] is True
    assert projected["partial_state"]["social"]["stored"] == 4000
    assert projected["partial_state"]["personal"]["record_ids"] == ["p-1", "p-2"]


def test_oversized_plugin_result_projects_under_the_wire_ceiling():
    result = _imported_result(record_ids=20_000)
    result["conversations"] = _preview_result(rows=1000)["conversations"]
    projected = project_import_result(result)
    serialized = json.dumps(projected, ensure_ascii=False, separators=(",", ":"))
    assert len(serialized.encode("utf-8")) <= MAX_IMPORT_RESULT_JSON_BYTES
    body = import_receipt_body(ImportResultReceipt(request_id="ack-5", result=projected))
    envelope = json.dumps(
        {"body": body, "id": "a", "payload_count": 0, "reply_to": "r",
         "session_id": "s", "timestamp_ns": 1, "type": "import.run.completed"},
        ensure_ascii=False,
        separators=(",", ":"),
    ).encode("utf-8")
    assert len(envelope) <= 64 * 1024


def test_unprojectable_result_fails_closed():
    huge_scalar = "x" * (MAX_IMPORT_RESULT_JSON_BYTES + 1)
    with pytest.raises(RuntimeCodecError):
        project_import_result({"status": "error", "blob": huge_scalar})
    with pytest.raises(RuntimeCodecError):
        import_receipt_body(
            ImportResultReceipt(
                request_id="ack-5",
                result={"status": "error", "blob": huge_scalar},
            )
        )


@pytest.fixture
def registry(tmp_path):
    from zara.runtime.backend import ImportUploadRegistry

    return ImportUploadRegistry(tmp_path / "import_uploads")


class FakeImportTool:
    def __init__(self, name: str, result) -> None:
        self.name = name
        self.result = result
        self.calls: list[dict] = []

    def invoke(self, arguments: dict) -> str:
        self.calls.append(arguments)
        return json.dumps(self.result)


class RawImportTool:
    def __init__(self, name: str, payload) -> None:
        self.name = name
        self.payload = payload

    def invoke(self, arguments: dict):
        return self.payload


class FakeToolRegistry:
    def __init__(self, tools) -> None:
        self._tools = {tool.name: tool for tool in tools}

    def get_tool(self, name: str):
        return self._tools.get(name)


class FakeAgentConfig:
    def __init__(self, config_dir) -> None:
        self.config_dir = config_dir


class FakeAgentManager:
    def __init__(self, config_dir, tools=()) -> None:
        self.config = FakeAgentConfig(config_dir)
        self.tool_registry = FakeToolRegistry(list(tools))

    def exit_conversation(self) -> None:
        pass


def _started_backend(tmp_path, tools=()):
    from zara.runtime.backend import LangGraphRuntimeBackend

    manager = FakeAgentManager(tmp_path / "config", tools)
    backend = LangGraphRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    return backend


def _digest_of(*chunks: bytes) -> str:
    import hashlib

    digest = hashlib.sha256()
    for chunk in chunks:
        digest.update(chunk)
    return digest.hexdigest()


def test_registry_begin_clamps_chunk_size_to_the_server_frame_limit(registry):
    assert registry.begin("upload-1", "threads.zip", 10) == IMPORT_MAX_CHUNK_BYTES
    assert (
        registry.begin("upload-2", "threads.zip", 10, max_chunk_bytes=524288)
        == 524288
    )
    assert (
        registry.begin("upload-3", "threads.zip", 10, max_chunk_bytes=IMPORT_MAX_CHUNK_BYTES * 2)
        == IMPORT_MAX_CHUNK_BYTES
    )


def test_registry_scratch_is_daemon_private_with_0600_files(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    state_dir = registry.state_dir
    assert (state_dir.stat().st_mode & 0o777) == 0o700
    scratch = list(state_dir.glob("*.part"))
    assert len(scratch) == 1
    assert (scratch[0].stat().st_mode & 0o777) == 0o600


def test_registry_append_enforces_seq_continuity_and_accumulates_bytes(registry):
    registry.begin("upload-1", "threads.zip", 10)
    assert registry.append("upload-1", 1, b"he") == 2
    assert registry.append("upload-1", 2, b"llo") == 5
    with pytest.raises(Exception):
        registry.append("upload-1", 4, b"x")


def test_registry_commit_verifies_the_streaming_digest(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    received, verified = registry.commit("upload-1", _digest_of(b"hello"))
    assert received == 5
    assert verified is True


def test_registry_commit_reports_digest_mismatch_without_erasing(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    received, verified = registry.commit("upload-1", _digest_of(b"other"))
    assert received == 5
    assert verified is False


def test_registry_run_gate_refuses_unknown_and_unverified_uploads(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    with pytest.raises(Exception):
        registry.verified_path("missing")
    with pytest.raises(Exception):
        registry.verified_path("upload-1")
    registry.commit("upload-1", _digest_of(b"hello"))
    assert registry.verified_path("upload-1") == registry.state_dir / "upload-1.part"


def test_registry_cancel_removes_the_scratch_upload(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    registry.cancel("upload-1")
    assert list(registry.state_dir.glob("*.part")) == []
    with pytest.raises(Exception):
        registry.verified_path("upload-1")


def test_registry_begin_resets_an_existing_upload(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"stale")
    registry.begin("upload-1", "threads.zip", 10)
    assert registry.append("upload-1", 1, b"fresh") == 5


def test_registry_upload_ids_never_escape_the_state_dir(registry):
    registry.begin("..", "threads.zip", 10)
    registry.append("..", 1, b"payload")
    registry.commit("..", _digest_of(b"payload"))
    scratch = registry.verified_path("..")
    assert scratch.parent == registry.state_dir
    assert scratch.name == "...part"


def test_registry_reaps_uploads_past_the_ttl(tmp_path):
    from zara.runtime.backend import IMPORT_UPLOAD_TTL_SECONDS, ImportUploadRegistry

    registry = ImportUploadRegistry(tmp_path / "import_uploads", ttl_seconds=1)
    registry.begin("upload-1", "a.zip", 1)
    registry.begin("upload-2", "b.zip", 1)
    registry.append("upload-1", 1, b"x")
    reaped = registry.reap(now=time.monotonic() + IMPORT_UPLOAD_TTL_SECONDS + 1)
    assert reaped == 2
    assert list(registry.state_dir.glob("*.part")) == []
    with pytest.raises(Exception):
        registry.verified_path("upload-1")


def test_registry_construction_sweeps_orphaned_scratch_files(tmp_path):
    state_dir = tmp_path / "import_uploads"
    state_dir.mkdir(mode=0o700)
    orphan = state_dir / "orphaned.part"
    orphan.write_bytes(b"leftover")
    stale = time.time() - 3600
    import os

    os.utime(orphan, (stale, stale))
    from zara.runtime.backend import ImportUploadRegistry

    ImportUploadRegistry(state_dir, ttl_seconds=60)
    assert not orphan.exists()


def test_registry_run_gate_refuses_cancelled_upload(registry):
    registry.begin("upload-1", "threads.zip", 10)
    registry.append("upload-1", 1, b"hello")
    registry.commit("upload-1", _digest_of(b"hello"))
    registry.cancel("upload-1")
    with pytest.raises(Exception):
        registry.verified_path("upload-1")


@pytest.mark.parametrize(
    "command",
    [
        lambda: ImportUploadBegin(upload_id="bad id", name="n.zip", size_bytes=1),
        lambda: ImportUploadBegin(upload_id="u" * 65, name="n.zip", size_bytes=1),
        lambda: ImportUploadBegin(upload_id="u", name="", size_bytes=1),
        lambda: ImportUploadBegin(upload_id="u", name="n" * 257, size_bytes=1),
        lambda: ImportUploadBegin(upload_id="u", name="ok", size_bytes=-1),
        lambda: ImportUploadBegin(upload_id="u", name="ok", size_bytes=1.5),
        lambda: ImportUploadBegin(upload_id="u", name="bad-\ud800-name", size_bytes=1),
        lambda: ImportUploadBegin(upload_id="bad-\ud800-id", name="n.zip", size_bytes=1),
        lambda: ImportUploadChunk(upload_id="bad id", seq=1, payload=b"x"),
        lambda: ImportUploadChunk(upload_id="u", seq=0, payload=b"x"),
        lambda: ImportUploadChunk(upload_id="u", seq="1", payload=b"x"),
        lambda: ImportUploadChunk(upload_id="u", seq=1, payload=b""),
        lambda: ImportUploadChunk(upload_id="u", seq=1, payload="text"),
        lambda: ImportUploadChunk(upload_id="u", seq=1, payload=bytes(IMPORT_MAX_CHUNK_BYTES + 1)),
        lambda: ImportUploadCommit(upload_id="u", sha256="nothex"),
        lambda: ImportUploadCommit(upload_id="bad id", sha256="a" * 64),
        lambda: ImportUploadCancel(upload_id=""),
        lambda: ImportRun(upload_id="u", provider="", dry_run=True, consent=False),
        lambda: ImportRun(upload_id="u", provider="not ok!", dry_run=True, consent=False),
        lambda: ImportRun(upload_id="u", provider="p" * 129, dry_run=True, consent=False),
        lambda: ImportRun(upload_id="u", provider="bad-\ud800-provider", dry_run=True, consent=False),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=1, consent=False),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=1),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=False,
                          exclude_conversation_ids=("x",) * 501),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=False,
                          exclude_conversation_ids=(7,)),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=False,
                          exclude_conversation_ids=("",)),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=False,
                          exclude_conversation_ids=("x" * 257,)),
        lambda: ImportRun(upload_id="u", provider="auto", dry_run=True, consent=False,
                          exclude_conversation_ids=("bad-\ud800-id",)),
        lambda: ImportForget(source="", consent=False),
        lambda: ImportForget(source="s" * 129, consent=False),
        lambda: ImportForget(source="bad-\ud800-source", consent=False),
        lambda: ImportForget(source="chatgpt", channel_id="c" * 257, consent=False),
        lambda: ImportForget(source="chatgpt", channel_id=9, consent=False),
        lambda: ImportForget(source="chatgpt", consent=1),
    ],
)
def test_import_commands_fail_closed_on_direct_construction(command):
    with pytest.raises(ValueError):
        command()


def test_import_run_normalizes_exclusions_to_a_tuple():
    command = ImportRun(
        upload_id="u", provider="auto", dry_run=True, consent=False,
        exclude_conversation_ids=["id-1", "id-2"],
    )
    assert command.exclude_conversation_ids == ("id-1", "id-2")


def test_backend_import_seam_round_trip(tmp_path):
    backend = _started_backend(tmp_path)
    chunk_size = backend.import_upload_begin("upload-1", "threads.zip", 12)
    assert chunk_size == IMPORT_MAX_CHUNK_BYTES
    assert backend.import_upload_chunk("upload-1", 1, b"hello ") == 6
    assert backend.import_upload_chunk("upload-1", 2, b"world") == 11
    received, verified = backend.import_upload_commit("upload-1", _digest_of(b"hello world"))
    assert received == 11 and verified is True
    backend.import_upload_cancel("upload-1")
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(Exception):
            loop.run_until_complete(
                backend.run_import(
                    "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
                )
            )
    finally:
        loop.close()


def test_backend_run_import_invokes_the_plugin_tool_with_the_scratch_path(tmp_path):
    tool = FakeImportTool("chat_import.import", {"status": "preview", "provider": "chatgpt"})
    backend = _started_backend(tmp_path, tools=[tool])
    backend.import_upload_begin("upload-1", "threads.zip", 5)
    backend.import_upload_chunk("upload-1", 1, b"bytes")
    backend.import_upload_commit("upload-1", _digest_of(b"bytes"))
    loop = asyncio.new_event_loop()
    try:
        result = loop.run_until_complete(
            backend.run_import(
                "upload-1",
                "chatgpt",
                dry_run=False,
                consent=True,
                exclude_conversation_ids=("id-1",),
            )
        )
    finally:
        loop.close()
    assert result == {"status": "preview", "provider": "chatgpt"}
    assert len(tool.calls) == 1
    call = tool.calls[0]
    assert call["provider"] == "chatgpt"
    assert call["dry_run"] is False
    assert call["consent"] is True
    assert call["exclude_conversation_ids"] == ["id-1"]
    assert call["path_or_uri"] == str(backend.import_upload_path("upload-1"))


def test_backend_run_import_refuses_unverified_digest(tmp_path):
    backend = _started_backend(tmp_path)
    backend.import_upload_begin("upload-1", "threads.zip", 5)
    backend.import_upload_chunk("upload-1", 1, b"bytes")
    backend.import_upload_commit("upload-1", _digest_of(b"tampered"))
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(Exception):
            loop.run_until_complete(
                backend.run_import(
                    "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
                )
            )
    finally:
        loop.close()


def test_backend_unknown_import_tool_fails_closed(tmp_path):
    backend = _started_backend(tmp_path, tools=[])
    backend.import_upload_begin("upload-1", "threads.zip", 5)
    backend.import_upload_chunk("upload-1", 1, b"bytes")
    backend.import_upload_commit("upload-1", _digest_of(b"bytes"))
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(UnsupportedRuntimeCommand):
            loop.run_until_complete(
                backend.run_import(
                    "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
                )
            )
        with pytest.raises(UnsupportedRuntimeCommand):
            loop.run_until_complete(
                backend.run_forget("chatgpt", "", consent=False)
            )
    finally:
        loop.close()


def test_backend_run_forget_invokes_the_plugin_forget_tool(tmp_path):
    tool = FakeImportTool(
        "chat_import.forget", {"status": "purged", "deleted": 13}
    )
    backend = _started_backend(tmp_path, tools=[tool])
    loop = asyncio.new_event_loop()
    try:
        result = loop.run_until_complete(
            backend.run_forget("chatgpt", "chan-9", consent=True)
        )
    finally:
        loop.close()
    assert result == {"status": "purged", "deleted": 13}
    assert tool.calls == [
        {"source": "chatgpt", "channel_id": "chan-9", "consent": True}
    ]


def test_agent_backend_facade_delegates_the_import_seam(tmp_path):
    from zara.runtime.backend import AgentRuntimeBackend, LangGraphRuntimeBackend

    manager = FakeAgentManager(tmp_path / "config")
    backend = AgentRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    assert backend.import_upload_begin("u1", "threads.zip", 1) == IMPORT_MAX_CHUNK_BYTES
    assert backend.import_upload_chunk("u1", 1, b"bytes") == 5
    received, verified = backend.import_upload_commit("u1", _digest_of(b"bytes"))
    assert (received, verified) == (5, True)
    assert backend.import_upload_path("u1") == tmp_path / "config" / "import_uploads" / "u1.part"
    backend.import_upload_cancel("u1")
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(Exception):
            loop.run_until_complete(
                backend.run_import("u1", "auto", True, False, ())
            )
        with pytest.raises(UnsupportedRuntimeCommand):
            loop.run_until_complete(backend.run_forget("chatgpt", "", False))
    finally:
        loop.close()


def test_commands_reject_trace_and_flag_correlation():
    begin_body = {"name": "threads.zip", "size_bytes": 1, "upload_id": "upload-1"}
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_envelope_with("import.upload.begin", begin_body, flags={"idempotent": True})))
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_envelope_with("import.upload.begin", begin_body, trace_id="trace-1")))
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(_envelope_with("import.upload.begin", begin_body, turn_id="turn-1")))


def test_cancelled_reply_rejects_unknown_body_fields():
    envelope = _reply_envelope("import.upload.cancelled", {"upload_id": "u", "extra": 1})
    with pytest.raises(ProtocolValidationError):
        decode_message(frames(envelope))


def test_codec_chunk_refuses_non_integer_seq():
    message = _runtime_message(
        "import.upload.chunk",
        stream_id="upload-1",
        seq="1",
        content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        payload_count=1,
    )
    with pytest.raises(RuntimeCodecError):
        command_from_message(message, payloads=(b"x",))


def test_backend_without_state_dir_refuses_uploads(tmp_path):
    from zara.runtime.backend import LangGraphRuntimeBackend

    manager = FakeAgentManager(config_dir=None)
    backend = LangGraphRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    with pytest.raises(UnsupportedRuntimeCommand):
        backend.import_upload_begin("u1", "threads.zip", 1)


def test_unstarted_backend_import_seam_raises_runtime_error(tmp_path):
    from zara.runtime.backend import LangGraphRuntimeBackend

    backend = LangGraphRuntimeBackend(lambda: FakeAgentManager(tmp_path / "config"))
    with pytest.raises(RuntimeError):
        backend.import_upload_begin("u1", "threads.zip", 1)
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(RuntimeError):
            loop.run_until_complete(
                backend.run_import("u1", "auto", True, False, ())
            )
        with pytest.raises(RuntimeError):
            loop.run_until_complete(backend.run_forget("chatgpt", "", False))
    finally:
        loop.close()


def test_backend_reuses_one_registry_instance(tmp_path):
    from zara.runtime.backend import LangGraphRuntimeBackend

    backend = _started_backend(tmp_path)
    first = backend._require_import_registry()
    assert backend._require_import_registry() is first


@pytest.mark.parametrize(
    ("token", "refusal"),
    [
        ("bad id", "upload_id has invalid characters"),
        ("u" * 65, "upload_id exceeds byte limit"),
        ("", "upload_id must be a non-empty string"),
        ("bad-\ud800-id", "upload_id must contain valid UTF-8"),
    ],
)
def test_registry_begin_refuses_invalid_upload_ids(registry, token, refusal):
    with pytest.raises(ValueError, match=refusal):
        registry.begin(token, "threads.zip", 1)


def test_registry_begin_refuses_non_string_upload_ids(registry):
    with pytest.raises(ValueError, match="upload_id must be a non-empty string"):
        registry.begin(None, "threads.zip", 1)


def _committed_backend(tmp_path, tool):
    backend = _started_backend(tmp_path, tools=[tool])
    backend.import_upload_begin("upload-1", "threads.zip", 5)
    backend.import_upload_chunk("upload-1", 1, b"bytes")
    backend.import_upload_commit("upload-1", _digest_of(b"bytes"))
    return backend


def test_backend_run_import_decodes_bytes_tool_payloads(tmp_path):
    tool = RawImportTool(
        "chat_import.import",
        json.dumps({"status": "preview", "provider": "chatgpt"}).encode("utf-8"),
    )
    backend = _committed_backend(tmp_path, tool)
    loop = asyncio.new_event_loop()
    try:
        result = loop.run_until_complete(
            backend.run_import(
                "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
            )
        )
    finally:
        loop.close()
    assert result == {"status": "preview", "provider": "chatgpt"}


def test_backend_run_import_refuses_non_json_tool_payloads(tmp_path):
    backend = _committed_backend(tmp_path, RawImportTool("chat_import.import", "not json {"))
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(ValueError, match="non-JSON payload"):
            loop.run_until_complete(
                backend.run_import(
                    "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
                )
            )
    finally:
        loop.close()


def test_backend_run_import_refuses_non_object_tool_payloads(tmp_path):
    backend = _committed_backend(tmp_path, RawImportTool("chat_import.import", "[1, 2, 3]"))
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(ValueError, match="non-object payload"):
            loop.run_until_complete(
                backend.run_import(
                    "upload-1", "auto", dry_run=True, consent=False, exclude_conversation_ids=()
                )
            )
    finally:
        loop.close()


def test_registry_construction_survives_unlinkable_leftovers(tmp_path):
    from zara.runtime.backend import ImportUploadRegistry

    state_dir = tmp_path / "import_uploads"
    blocked = state_dir / "blocked.part"
    blocked.mkdir(parents=True)
    registry = ImportUploadRegistry(state_dir)
    assert blocked.is_dir()
    registry.begin("upload-1", "threads.zip", 1)
    registry.append("upload-1", 1, b"x")
    registry.commit("upload-1", _digest_of(b"x"))


def test_host_dispatch_produces_typed_import_receipts(tmp_path):
    from zara.runtime.backend import LangGraphRuntimeBackend
    from zara.runtime.commands import (
        ImportUploadBegin,
        ImportUploadCancel,
        ImportUploadChunk,
        ImportUploadCommit,
    )
    from zara.runtime.host import RuntimeHost

    tool = FakeImportTool("chat_import.import", {"status": "preview", "provider": "chatgpt"})
    manager = FakeAgentManager(tmp_path / "config", [tool])
    backend = LangGraphRuntimeBackend(lambda: manager)
    host = RuntimeHost(lambda: backend)
    host.start().result(timeout=5)
    try:
        accepted = host.submit(
            ImportUploadBegin(upload_id="upload-1", name="threads.zip", size_bytes=10)
        ).result(timeout=5)
        assert accepted == ImportUploadAcceptedReceipt(
            request_id=accepted.request_id, upload_id="upload-1",
            chunk_size=IMPORT_MAX_CHUNK_BYTES,
        )

        chunk = host.submit(
            ImportUploadChunk(upload_id="upload-1", seq=1, payload=b"hello")
        ).result(timeout=5)
        assert chunk == ImportUploadChunkAcceptedReceipt(
            request_id=chunk.request_id, upload_id="upload-1", seq=1, received_bytes=5,
        )

        committed = host.submit(
            ImportUploadCommit(upload_id="upload-1", sha256=_digest_of(b"hello"))
        ).result(timeout=5)
        assert committed == ImportUploadCommittedReceipt(
            request_id=committed.request_id, upload_id="upload-1",
            received_bytes=5, sha256_verified=True,
        )

        run = host.submit(
            ImportRun(
                upload_id="upload-1",
                provider="auto",
                dry_run=False,
                consent=True,
                exclude_conversation_ids=("id-1",),
            )
        ).result(timeout=5)
        assert isinstance(run, ImportResultReceipt)
        assert run.result == {"status": "preview", "provider": "chatgpt"}

        cancelled = host.submit(
            ImportUploadCancel(upload_id="upload-1")
        ).result(timeout=5)
        assert cancelled == ImportUploadCancelledReceipt(
            request_id=cancelled.request_id, upload_id="upload-1"
        )
        assert tool.calls
    finally:
        host.shutdown().result(timeout=5)


def test_host_dispatch_import_run_refuses_unknown_upload(tmp_path):
    from zara.runtime.backend import LangGraphRuntimeBackend
    from zara.runtime.commands import ImportRun
    from zara.runtime.host import RuntimeHost

    backend = LangGraphRuntimeBackend(lambda: FakeAgentManager(tmp_path / "config"))
    host = RuntimeHost(lambda: backend)
    host.start().result(timeout=5)
    try:
        future = host.submit(
            ImportRun(upload_id="missing", provider="auto", dry_run=True, consent=False)
        )
        with pytest.raises(Exception):
            future.result(timeout=5)
    finally:
        host.shutdown().result(timeout=5)


class ImportWireSupervisor:
    state = ServerState.READY

    def __init__(self, state_dir, tools=()) -> None:
        import concurrent.futures

        from zara.runtime.backend import ImportUploadRegistry
        from zara.runtime import bridge

        self.commands: list = []
        self.bus = bridge.RuntimeEventBus()
        self._futures_module = concurrent.futures
        self._registry = ImportUploadRegistry(state_dir)
        self._tools = {tool.name: tool for tool in tools}

    def subscribe(self, principal, *, maxsize=0):
        return self.bus.subscribe(maxsize=maxsize)

    def submit(self, principal, command):
        import concurrent.futures

        self.commands.append(command)
        future = concurrent.futures.Future()
        try:
            if isinstance(command, ImportUploadBegin):
                chunk_size = self._registry.begin(
                    command.upload_id, command.name, command.size_bytes
                )
                future.set_result(
                    ImportUploadAcceptedReceipt(
                        request_id=command.request_id,
                        upload_id=command.upload_id,
                        chunk_size=chunk_size,
                    )
                )
            elif isinstance(command, ImportUploadChunk):
                received = self._registry.append(
                    command.upload_id, command.seq, command.payload
                )
                future.set_result(
                    ImportUploadChunkAcceptedReceipt(
                        request_id=command.request_id,
                        upload_id=command.upload_id,
                        seq=command.seq,
                        received_bytes=received,
                    )
                )
            elif isinstance(command, ImportUploadCommit):
                received, verified = self._registry.commit(
                    command.upload_id, command.sha256
                )
                future.set_result(
                    ImportUploadCommittedReceipt(
                        request_id=command.request_id,
                        upload_id=command.upload_id,
                        received_bytes=received,
                        sha256_verified=verified,
                    )
                )
            elif isinstance(command, ImportUploadCancel):
                self._registry.cancel(command.upload_id)
                future.set_result(
                    ImportUploadCancelledReceipt(
                        request_id=command.request_id, upload_id=command.upload_id
                    )
                )
            elif isinstance(command, ImportRun):
                tool = self._tools.get("chat_import.import")
                if tool is None:
                    raise UnsupportedRuntimeCommand(
                        "chat_import.import is not available in this runtime backend"
                    )
                result = json.loads(
                    tool.invoke(
                        {
                            "path_or_uri": str(
                                self._registry.verified_path(command.upload_id)
                            ),
                            "provider": command.provider,
                            "dry_run": command.dry_run,
                            "consent": command.consent,
                            "exclude_conversation_ids": list(
                                command.exclude_conversation_ids
                            ),
                        }
                    )
                )
                future.set_result(
                    ImportResultReceipt(
                        request_id=command.request_id, detail="imported", result=result
                    )
                )
            elif isinstance(command, ImportForget):
                tool = self._tools.get("chat_import.forget")
                if tool is None:
                    raise UnsupportedRuntimeCommand(
                        "chat_import.forget is not available in this runtime backend"
                    )
                result = json.loads(
                    tool.invoke(
                        {
                            "source": command.source,
                            "channel_id": command.channel_id,
                            "consent": command.consent,
                        }
                    )
                )
                future.set_result(
                    ImportResultReceipt(
                        request_id=command.request_id, detail="forgotten", result=result
                    )
                )
            else:
                future.set_exception(AssertionError(f"unexpected command: {command!r}"))
        except Exception as error:
            future.set_exception(error)
        return future


@pytest.fixture
def gateway_context():
    import zmq

    context = zmq.Context()
    try:
        yield context
    finally:
        context.term()


@pytest.fixture
def gateway_config():
    from zara.zmq_transport import TransportConfig

    return TransportConfig(
        sndhwm=8,
        rcvhwm=8,
        max_message_bytes=4 * 1024 * 1024,
        heartbeat_interval_ms=100,
        heartbeat_timeout_ms=500,
    )


def _gateway_message(socket, *, timeout_ms: int = 1000) -> ProtocolMessage:
    import zmq

    poller = zmq.Poller()
    poller.register(socket, zmq.POLLIN)
    assert dict(poller.poll(timeout_ms)).get(socket) == zmq.POLLIN
    return decode_message(socket.recv_multipart()).message


def _connect_gateway(gateway_context, gateway_config, supervisor, endpoint):
    from zara.server import PrincipalContext
    from zara.zmq_transport import ZaraZmqGateway, apply_socket_options

    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=gateway_context,
        config=gateway_config,
    )
    gateway.start().result(timeout=1.0)
    dealer = gateway_context.socket(zmq.DEALER)
    apply_socket_options(dealer, gateway_config, router=False)
    dealer.connect(endpoint)
    dealer.send_multipart(
        encode_message(
            ProtocolMessage(
                type="hello",
                id="hello-1",
                session_id="android-import-session",
                timestamp_ns=1,
                payload_count=0,
            )
        )
    )
    assert _gateway_message(dealer).type == "hello.ok"
    return gateway, dealer


def test_gateway_import_wire_round_trip(tmp_path, gateway_context, gateway_config):
    import time as time_module

    from zara.zmq_transport import ZaraZmqGateway

    endpoint = f"inproc://import-wire-{time_module.time_ns()}"
    supervisor = ImportWireSupervisor(
        tmp_path / "state",
        tools=[
            FakeImportTool(
                "chat_import.import",
                {"status": "preview", "provider": "chatgpt", "conversations": []},
            ),
            FakeImportTool(
                "chat_import.forget", {"status": "purged", "deleted": 13}
            ),
        ],
    )
    gateway, dealer = _connect_gateway(gateway_context, gateway_config, supervisor, endpoint)
    try:
        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_BEGIN)).message))
        accepted = _gateway_message(dealer)
        assert accepted.type == "import.upload.accepted"
        assert accepted.reply_to == "req-1"
        assert accepted.body == {
            "chunk_size": IMPORT_MAX_CHUNK_BYTES,
            "upload_id": "upload-1",
        }

        chunk_message = decode_message(
            frames(ANDROID_CHUNK_FIRST_ENVELOPE, payloads=(b"hello-payload",))
        )
        dealer.send_multipart(encode_message(chunk_message.message, payloads=chunk_message.payloads))
        chunk_accepted = _gateway_message(dealer)
        assert chunk_accepted.type == "import.upload.chunk.accepted"
        assert chunk_accepted.reply_to == "req-2"
        assert chunk_accepted.body == {
            "received_bytes": 13,
            "seq": 1,
            "upload_id": "upload-1",
        }

        dealer.send_multipart(
            encode_message(
                decode_message(frames(ANDROID_COMMIT)).message
            )
        )
        committed = _gateway_message(dealer)
        assert committed.type == "import.upload.committed"
        assert committed.body == {
            "received_bytes": 13,
            "sha256_verified": False,
            "upload_id": "upload-1",
        }

        matching_commit = (
            '{"body":{"sha256":"' + _digest_of(b"hello-payload") + '","upload_id":"upload-1"},'
            '"id":"req-3b","payload_count":0,"session_id":"session-1","timestamp_ns":4,'
            '"type":"import.upload.commit"}'
        )
        dealer.send_multipart(encode_message(decode_message(frames(matching_commit)).message))
        committed = _gateway_message(dealer)
        assert committed.type == "import.upload.committed"
        assert committed.body["sha256_verified"] is True

        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_RUN)).message))
        run_completed = _gateway_message(dealer)
        assert run_completed.type == "import.run.completed"
        assert run_completed.body == {
            "result": {
                "status": "preview",
                "provider": "chatgpt",
                "conversations": [],
            }
        }

        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_FORGET)).message))
        forget_completed = _gateway_message(dealer)
        assert forget_completed.type == "import.forget.completed"
        assert forget_completed.body == {"result": {"status": "purged", "deleted": 13}}
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_gateway_import_cancel_round_trip(tmp_path, gateway_context, gateway_config):
    import time as time_module

    endpoint = f"inproc://import-cancel-{time_module.time_ns()}"
    supervisor = ImportWireSupervisor(tmp_path / "state")
    gateway, dealer = _connect_gateway(gateway_context, gateway_config, supervisor, endpoint)
    try:
        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_BEGIN)).message))
        assert _gateway_message(dealer).type == "import.upload.accepted"
        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_CANCEL)).message))
        cancelled = _gateway_message(dealer)
        assert cancelled.type == "import.upload.cancelled"
        assert cancelled.body == {"upload_id": "upload-1"}
        assert list((tmp_path / "state").glob("*.part")) == []
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_gateway_import_unknown_tool_yields_protocol_error(
    tmp_path, gateway_context, gateway_config
):
    import time as time_module

    endpoint = f"inproc://import-unknown-tool-{time_module.time_ns()}"
    supervisor = ImportWireSupervisor(tmp_path / "state", tools=[])
    gateway, dealer = _connect_gateway(gateway_context, gateway_config, supervisor, endpoint)
    try:
        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_BEGIN)).message))
        assert _gateway_message(dealer).type == "import.upload.accepted"
        chunk_message = decode_message(
            frames(ANDROID_CHUNK_FIRST_ENVELOPE, payloads=(b"x",))
        )
        dealer.send_multipart(encode_message(chunk_message.message, payloads=chunk_message.payloads))
        assert _gateway_message(dealer).type == "import.upload.chunk.accepted"
        dealer.send_multipart(
            encode_message(decode_message(frames(ANDROID_COMMIT)).message)
        )
        assert _gateway_message(dealer).type == "import.upload.committed"
        dealer.send_multipart(encode_message(decode_message(frames(ANDROID_RUN)).message))
        error = _gateway_message(dealer)
        assert error.type == "protocol.error"
        assert error.reply_to == "req-5"
    finally:
        dealer.close(0)
        gateway.close(timeout=1.0)


def test_client_import_encoder_matches_the_android_command_vectors():
    from zara.zmq_transport import _client_import_message

    begin = ImportUploadBegin(
        request_id="req-1", upload_id="upload-1", name="threads.zip", size_bytes=5497558138
    )
    message, payloads = _client_import_message(begin, "session-1", timestamp_ns=1)
    assert payloads == ()
    assert encode_message(message, payloads=payloads) == frames(ANDROID_BEGIN)

    chunk = ImportUploadChunk(
        request_id="req-2", upload_id="upload-1", seq=7, payload=bytes(range(64))
    )
    message, payloads = _client_import_message(chunk, "session-1", timestamp_ns=2)
    assert payloads == (bytes(range(64)),)
    assert encode_message(message, payloads=payloads) == frames(
        ANDROID_CHUNK_ENVELOPE, payloads=(bytes(range(64)),)
    )

    commit = ImportUploadCommit(request_id="req-3", upload_id="upload-1", sha256="a" * 64)
    message, payloads = _client_import_message(commit, "session-1", timestamp_ns=3)
    assert encode_message(message, payloads=payloads) == frames(ANDROID_COMMIT)

    cancel = ImportUploadCancel(request_id="req-4", upload_id="upload-1")
    message, payloads = _client_import_message(cancel, "session-1", timestamp_ns=4)
    assert encode_message(message, payloads=payloads) == frames(ANDROID_CANCEL)

    run = ImportRun(
        request_id="req-5",
        upload_id="upload-1",
        provider="auto",
        dry_run=False,
        consent=True,
        exclude_conversation_ids=("id-1", "id-3"),
    )
    message, payloads = _client_import_message(run, "session-1", timestamp_ns=5)
    assert encode_message(message, payloads=payloads) == frames(ANDROID_RUN)

    forget = ImportForget(request_id="req-6", source="chatgpt", channel_id="", consent=False)
    message, payloads = _client_import_message(forget, "session-1", timestamp_ns=6)
    assert encode_message(message, payloads=payloads) == frames(ANDROID_FORGET)


def test_client_import_encoder_scoped_forget_carries_the_channel():
    import json as json_module

    from zara.zmq_transport import _client_import_message

    forget = ImportForget(request_id="req-7", source="discord", channel_id="chan-9", consent=True)
    message, payloads = _client_import_message(forget, "session-1", timestamp_ns=7)
    encoded = json_module.loads(encode_message(message, payloads=payloads)[1].decode("utf-8"))
    assert encoded["body"] == {"channel_id": "chan-9", "consent": True, "source": "discord"}


def _loopback_client(tmp_path, gateway_context, gateway_config, supervisor, endpoint):
    from zara.server import PrincipalContext
    from zara.zmq_transport import ZaraZmqGateway, ZmqZaraClient

    gateway = ZaraZmqGateway(
        endpoint,
        supervisor=supervisor,
        principal=PrincipalContext("local-owner"),
        context=gateway_context,
        config=gateway_config,
    )
    gateway.start().result(timeout=1.0)
    client = ZmqZaraClient(endpoint, context=gateway_context, config=gateway_config)
    client.start().result(timeout=1.0)
    return gateway, client


def test_client_submit_import_round_trip(
    tmp_path, gateway_context, gateway_config
):
    import time as time_module

    from zara.zmq_transport import ZmqZaraClient

    endpoint = f"inproc://import-client-{time_module.time_ns()}"
    preview = {"status": "preview", "provider": "chatgpt", "conversations": []}
    supervisor = ImportWireSupervisor(
        tmp_path / "state",
        tools=[
            FakeImportTool("chat_import.import", preview),
            FakeImportTool("chat_import.forget", {"status": "purged", "deleted": 13}),
        ],
    )
    gateway, client = _loopback_client(tmp_path, gateway_context, gateway_config, supervisor, endpoint)
    try:
        accepted = client.submit(
            ImportUploadBegin(upload_id="upload-1", name="threads.zip", size_bytes=5497558138)
        ).result(timeout=1.0)
        assert isinstance(accepted, ImportUploadAcceptedReceipt)
        assert accepted.upload_id == "upload-1"
        assert accepted.chunk_size == IMPORT_MAX_CHUNK_BYTES
        sent = supervisor.commands[0]
        assert sent == ImportUploadBegin(
            request_id=sent.request_id, upload_id="upload-1", name="threads.zip",
            size_bytes=5497558138,
        )

        chunk = client.submit(
            ImportUploadChunk(upload_id="upload-1", seq=1, payload=b"hello-payload")
        ).result(timeout=1.0)
        assert isinstance(chunk, ImportUploadChunkAcceptedReceipt)
        assert (chunk.upload_id, chunk.seq, chunk.received_bytes) == ("upload-1", 1, 13)

        committed = client.submit(
            ImportUploadCommit(upload_id="upload-1", sha256=_digest_of(b"hello-payload"))
        ).result(timeout=1.0)
        assert isinstance(committed, ImportUploadCommittedReceipt)
        assert committed.received_bytes == 13
        assert committed.sha256_verified is True

        run = client.submit(
            ImportRun(
                upload_id="upload-1",
                provider="auto",
                dry_run=False,
                consent=True,
                exclude_conversation_ids=("id-1",),
            )
        ).result(timeout=1.0)
        assert isinstance(run, ImportResultReceipt)
        assert run.result == preview

        forget = client.submit(
            ImportForget(source="chatgpt", channel_id="", consent=True)
        ).result(timeout=1.0)
        assert isinstance(forget, ImportResultReceipt)
        assert forget.result == {"status": "purged", "deleted": 13}

        cancelled = client.submit(
            ImportUploadCancel(upload_id="upload-1")
        ).result(timeout=1.0)
        assert isinstance(cancelled, ImportUploadCancelledReceipt)
        assert cancelled.upload_id == "upload-1"
        assert list((tmp_path / "state").glob("*.part")) == []
    finally:
        client.close(timeout=1.0)
        gateway.close(timeout=1.0)


def _resolved_receipt(message: ProtocolMessage):
    import concurrent.futures

    from zara.zmq_transport import _Pending, _PendingKind, ZmqZaraClient

    client = ZmqZaraClient.__new__(ZmqZaraClient)
    future = concurrent.futures.Future()
    client._resolve_pending(_Pending(_PendingKind.COMMAND, future), message)
    return future


def _import_reply(message_type: str, body) -> ProtocolMessage:
    return ProtocolMessage(
        type=message_type,
        id="ack-1",
        reply_to="req-1",
        session_id="session-1",
        timestamp_ns=2,
        payload_count=0,
        body=body,
    )


def test_client_decode_maps_import_replies_to_typed_receipts():
    cases = {
        "import.upload.accepted": (
            {"chunk_size": 524288, "upload_id": "upload-1"},
            ImportUploadAcceptedReceipt(request_id="req-1", upload_id="upload-1", chunk_size=524288),
        ),
        "import.upload.chunk.accepted": (
            {"received_bytes": 1048576, "seq": 2, "upload_id": "upload-1"},
            ImportUploadChunkAcceptedReceipt(
                request_id="req-1", upload_id="upload-1", seq=2, received_bytes=1048576
            ),
        ),
        "import.upload.committed": (
            {"received_bytes": 13, "sha256_verified": True, "upload_id": "upload-1"},
            ImportUploadCommittedReceipt(
                request_id="req-1", upload_id="upload-1", received_bytes=13, sha256_verified=True
            ),
        ),
        "import.upload.cancelled": (
            {"upload_id": "upload-1"},
            ImportUploadCancelledReceipt(request_id="req-1", upload_id="upload-1"),
        ),
        "import.run.completed": (
            {"result": {"status": "preview"}},
            ImportResultReceipt(request_id="req-1", result={"status": "preview"}),
        ),
        "import.forget.completed": (
            {"result": {"status": "purged", "deleted": 13}},
            ImportResultReceipt(request_id="req-1", result={"status": "purged", "deleted": 13}),
        ),
    }
    for message_type, (body, expected) in cases.items():
        future = _resolved_receipt(_import_reply(message_type, body))
        assert future.result(timeout=1.0) == expected


@pytest.mark.parametrize(
    ("message_type", "body"),
    [
        ("import.upload.accepted", {"chunk_size": 0, "upload_id": "upload-1"}),
        ("import.upload.accepted", {"chunk_size": "big", "upload_id": "upload-1"}),
        ("import.upload.chunk.accepted", {"received_bytes": -1, "seq": 1, "upload_id": "u"}),
        ("import.upload.chunk.accepted", {"received_bytes": 1, "seq": 0, "upload_id": "u"}),
        ("import.upload.committed", {"received_bytes": 1, "sha256_verified": 1, "upload_id": "u"}),
        ("import.upload.committed", {"received_bytes": "x", "sha256_verified": True, "upload_id": "u"}),
        ("import.upload.cancelled", {"upload_id": ""}),
        ("import.run.completed", {"result": None}),
        ("import.run.completed", {}),
        ("import.forget.completed", {"result": None}),
    ],
)
def test_client_decode_refuses_malformed_import_replies(message_type: str, body):
    import concurrent.futures

    from zara.zmq_transport import _Pending, _PendingKind, ZmqZaraClient

    client = ZmqZaraClient.__new__(ZmqZaraClient)
    future = concurrent.futures.Future()
    client._resolve_pending(_Pending(_PendingKind.COMMAND, future), _import_reply(message_type, body))
    with pytest.raises(ProtocolValidationError):
        future.result(timeout=1.0)


def test_client_import_encoder_refuses_non_import_commands():
    from zara.zmq_transport import _client_import_message

    with pytest.raises(TypeError, match="does not support this runtime command"):
        _client_import_message(SubmitTurn(request_id="x", text="hi"), "session-1")


def test_client_command_decode_rejects_unrelated_reply_types():
    future = _resolved_receipt(_import_reply("pong", None))
    with pytest.raises(ProtocolValidationError, match="invalid command response"):
        future.result(timeout=1.0)


def test_base_backend_refuses_the_import_seam():
    from zara.runtime.backend import RuntimeBackend

    backend = RuntimeBackend()
    for call in (
        lambda: backend.import_upload_begin("u", "n.zip", 1),
        lambda: backend.import_upload_chunk("u", 1, b"x"),
        lambda: backend.import_upload_commit("u", "a" * 64),
        lambda: backend.import_upload_cancel("u"),
        lambda: backend.import_upload_path("u"),
    ):
        with pytest.raises(UnsupportedRuntimeCommand):
            call()
    loop = asyncio.new_event_loop()
    try:
        with pytest.raises(UnsupportedRuntimeCommand):
            loop.run_until_complete(backend.run_import("u", "auto", True, False))
        with pytest.raises(UnsupportedRuntimeCommand):
            loop.run_until_complete(backend.run_forget("chatgpt", "", False))
    finally:
        loop.close()
