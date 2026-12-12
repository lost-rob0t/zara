"""Tests for the chat-import seam: ChatProvider protocol, ChatRecord, digests."""

from __future__ import annotations

import builtins
import dataclasses
from datetime import datetime, timezone
from types import MappingProxyType
from typing import Iterator, List

import pytest

from zara.chat_import import (
    DEFAULT_GIST_MAX_CHARS,
    EXPORT_SHA_CHUNK_BYTES,
    GIST_MAX_TURNS,
    GIST_TURN_MAX_CHARS,
    UNDATED_RECORD_CONFIDENCE_DAMPING,
    ChatProvider,
    ChatRecord,
    GistTurn,
    distill_gist,
    export_sha,
)

UTC = timezone.utc


def dated_record(**overrides) -> ChatRecord:
    arguments = dict(
        conversation_id="conv-0001",
        source="chatgpt-2026",
        title="Synthetic conversation",
        created=datetime(2025, 1, 1, 12, 0, 0, tzinfo=UTC),
        updated=datetime(2025, 1, 1, 13, 0, 0, tzinfo=UTC),
        effective_time=datetime(2025, 1, 1, 12, 0, 0, tzinfo=UTC),
        gist="Synthetic conversation\nuser: Hello there, assistant.",
        model_era="gpt-5-era",
        msg_counts={"user": 2, "assistant": 2},
        provenance={"export_sha": "a" * 128},
    )
    arguments.update(overrides)
    return ChatRecord(**arguments)


class FakeProvider:
    provider_id = "synthetic"
    export_format_version = "2026-12"

    def __init__(self) -> None:
        self.detected_paths: List[str] = []

    def detect(self, path: str) -> float:
        self.detected_paths.append(path)
        return 0.9

    def parse(self, path: str) -> Iterator[ChatRecord]:
        sha = export_sha(path)
        yield dated_record(provenance={"export_sha": sha})


def test_chat_provider_protocol_accepts_conforming_implementations(tmp_path):
    archive = tmp_path / "conversations-000.json"
    archive.write_text("[]", encoding="utf-8")
    provider = FakeProvider()

    assert isinstance(provider, ChatProvider)
    assert provider.provider_id == "synthetic"
    assert provider.export_format_version == "2026-12"
    assert provider.detect(str(archive)) == 0.9
    records = list(provider.parse(str(archive)))
    assert len(records) == 1
    assert records[0].provenance["export_sha"] == export_sha(str(archive))


def test_chat_provider_protocol_rejects_incomplete_implementations():
    class DetectOnly:
        provider_id = "half"
        export_format_version = "1"

        def detect(self, path: str) -> float:
            return 0.0

    class ParseOnly:
        provider_id = "half"
        export_format_version = "1"

        def parse(self, path: str) -> Iterator[ChatRecord]:
            yield from ()

    assert not isinstance(DetectOnly(), ChatProvider)
    assert not isinstance(ParseOnly(), ChatProvider)
    assert not isinstance(object(), ChatProvider)


def test_chat_provider_path_argument_is_opaque():
    provider = FakeProvider()
    opaque_paths = [
        "/home/user/exports/conversations-000.json",
        "content://com.android.externalstorage.documents/tree/primary%3ADownload/document/primary%3ADownload%2Fexport.zip",
        "~/relative/path.zip",
    ]
    for opaque_path in opaque_paths:
        provider.detect(opaque_path)
    assert provider.detected_paths == opaque_paths


def test_chat_record_defaults():
    record = dated_record()
    assert record.memory_scope == "personal"
    assert record.is_do_not_remember is False
    assert record.confidence == 1.0


def test_chat_record_is_frozen():
    record = dated_record()
    with pytest.raises(dataclasses.FrozenInstanceError):
        record.title = "mutated"
    with pytest.raises(dataclasses.FrozenInstanceError):
        record.msg_counts = {}
    with pytest.raises(dataclasses.FrozenInstanceError):
        record.provenance = {}


def test_chat_record_mappings_are_defensively_immutable():
    counts = {"user": 2, "assistant": 2}
    provenance = {"export_sha": "a" * 128}
    record = dated_record(msg_counts=counts, provenance=provenance)

    assert isinstance(record.msg_counts, MappingProxyType)
    assert isinstance(record.provenance, MappingProxyType)
    with pytest.raises(TypeError):
        record.msg_counts["tool"] = 1
    with pytest.raises(TypeError):
        record.provenance["export_sha"] = "b" * 128

    counts["user"] = 99
    provenance["export_sha"] = "c" * 128
    assert record.msg_counts["user"] == 2
    assert record.provenance["export_sha"] == "a" * 128


def test_equal_records_compare_equal():
    assert dated_record() == dated_record()
    assert dated_record() != dated_record(title="Different")


def test_undated_record_confidence_is_damped():
    damping = UNDATED_RECORD_CONFIDENCE_DAMPING
    assert 0.0 < damping < 1.0

    undated = dated_record(created=None, updated=None, effective_time=None)
    assert undated.created is None
    assert undated.updated is None
    assert undated.effective_time is None
    assert undated.confidence == pytest.approx(1.0 * damping)

    damped = dated_record(
        created=None, updated=None, effective_time=None, confidence=0.8
    )
    assert damped.confidence == pytest.approx(0.8 * damping)


def test_any_single_date_anchor_suppresses_damping():
    for anchored in (
        dict(created=datetime(2025, 1, 1, tzinfo=UTC), updated=None, effective_time=None),
        dict(created=None, updated=datetime(2025, 1, 2, tzinfo=UTC), effective_time=None),
        dict(created=None, updated=None, effective_time=datetime(2025, 1, 3, tzinfo=UTC)),
    ):
        record = dated_record(**anchored)
        assert record.confidence == 1.0


def test_chat_record_rejects_missing_export_sha_provenance():
    with pytest.raises(ValueError, match="export_sha"):
        dated_record(provenance={})
    with pytest.raises(ValueError, match="export_sha"):
        dated_record(provenance={"export_sha": ""})
    with pytest.raises(ValueError, match="export_sha"):
        dated_record(provenance={"model_slug": "gpt-5"})


def test_chat_record_rejects_invalid_field_values():
    with pytest.raises(ValueError, match="conversation_id"):
        dated_record(conversation_id="")
    with pytest.raises(ValueError, match="source"):
        dated_record(source="")
    with pytest.raises(ValueError, match="title"):
        dated_record(title="")
    with pytest.raises(ValueError, match="memory_scope"):
        dated_record(memory_scope="")
    with pytest.raises(ValueError, match="created"):
        dated_record(created="2025-01-01")
    with pytest.raises(ValueError, match="updated"):
        dated_record(updated=1735689600.0)
    with pytest.raises(ValueError, match="effective_time"):
        dated_record(effective_time=object())
    with pytest.raises(ValueError, match="model_era"):
        dated_record(model_era=42)
    with pytest.raises(ValueError, match="gist"):
        dated_record(gist=42)
    with pytest.raises(ValueError, match="msg_counts"):
        dated_record(msg_counts="user: 2")
    with pytest.raises(ValueError, match="msg_counts"):
        dated_record(msg_counts={"user": -1})
    with pytest.raises(ValueError, match="msg_counts"):
        dated_record(msg_counts={"user": True})
    with pytest.raises(ValueError, match="msg_counts"):
        dated_record(msg_counts={"": 1})
    with pytest.raises(ValueError, match="provenance"):
        dated_record(provenance={"export_sha": 123})
    with pytest.raises(ValueError, match="provenance"):
        dated_record(provenance=["a" * 128])
    with pytest.raises(ValueError, match="provenance"):
        dated_record(provenance={"": "a" * 128, "export_sha": "b" * 128})
    with pytest.raises(ValueError, match="is_do_not_remember"):
        dated_record(is_do_not_remember=1)
    with pytest.raises(ValueError, match="confidence"):
        dated_record(confidence="0.5")


def test_chat_record_rejects_out_of_range_confidence():
    with pytest.raises(ValueError, match="confidence"):
        dated_record(confidence=1.5)
    with pytest.raises(ValueError, match="confidence"):
        dated_record(confidence=-0.1)
    with pytest.raises(ValueError, match="confidence"):
        dated_record(confidence=float("nan"))


def test_export_sha_is_deterministic(tmp_path):
    archive = tmp_path / "export.bin"
    archive.write_bytes(b"synthetic archive bytes\n" * 100)
    first = export_sha(str(archive))
    second = export_sha(str(archive))
    assert first == second
    assert len(first) == 128

    other = tmp_path / "other.bin"
    other.write_bytes(b"different synthetic bytes\n" * 100)
    assert export_sha(str(other)) != first


class _RecordingReader:
    def __init__(self, handle, read_sizes):
        self._handle = handle
        self._read_sizes = read_sizes

    def read(self, size=-1):
        chunk = self._handle.read(size)
        self._read_sizes.append(len(chunk))
        return chunk

    def __enter__(self):
        self._handle.__enter__()
        return self

    def __exit__(self, *exc_info):
        return self._handle.__exit__(*exc_info)


def test_export_sha_streams_instead_of_loading_whole_file(tmp_path, monkeypatch):
    payload = b"x" * (EXPORT_SHA_CHUNK_BYTES * 2 + 17)
    archive = tmp_path / "large-archive.bin"
    archive.write_bytes(payload)
    read_sizes: List[int] = []
    real_open = builtins.open

    def recording_open(file, mode="r", *args, **kwargs):
        handle = real_open(file, mode, *args, **kwargs)
        if file == str(archive) and "b" in mode:
            return _RecordingReader(handle, read_sizes)
        return handle

    monkeypatch.setattr(builtins, "open", recording_open)
    streamed = export_sha(str(archive))

    assert len(read_sizes) >= 3
    assert max(read_sizes) <= EXPORT_SHA_CHUNK_BYTES
    assert sum(read_sizes) == len(payload)

    monkeypatch.setattr(builtins, "open", real_open)
    assert streamed == export_sha(str(archive))


def test_export_sha_raises_for_unreadable_path(tmp_path):
    with pytest.raises(OSError):
        export_sha(str(tmp_path / "does-not-exist.json"))


def test_gist_turn_is_frozen():
    turn = GistTurn(role="user", text="Hello there, assistant.")
    assert turn.role == "user"
    assert turn.text == "Hello there, assistant."
    with pytest.raises(dataclasses.FrozenInstanceError):
        turn.text = "mutated"


def test_distill_gist_is_byte_identical_for_identical_inputs():
    turns = [
        GistTurn(role="user", text="What is the wake word?"),
        GistTurn(role="assistant", text="The wake word is configurable."),
        GistTurn(role="user", text="Thanks."),
    ]
    first = distill_gist("Voice setup", turns)
    second = distill_gist("Voice setup", turns)
    assert first == second
    assert isinstance(first, str)


def test_distill_gist_includes_title_and_first_user_message():
    turns = [
        GistTurn(role="system", text="You are a helpful assistant."),
        GistTurn(role="user", text="What is the wake word?"),
        GistTurn(role="assistant", text="The wake word is configurable."),
    ]
    gist = distill_gist("Voice setup", turns)
    assert gist.startswith("Voice setup\n")
    assert "user: What is the wake word?" in gist
    assert "assistant: The wake word is configurable." in gist


def test_distill_gist_selects_a_bounded_number_of_turns():
    turns = [
        GistTurn(role="user", text=f"Question number {index}?")
        for index in range(40)
    ]
    gist = distill_gist("Long conversation", turns)
    body_lines = gist.split("\n")
    assert len(body_lines) <= 1 + GIST_MAX_TURNS


def test_distill_gist_respects_hard_length_bound():
    turns = [
        GistTurn(role="user", text="word " * 500),
        GistTurn(role="assistant", text="A long answer. " * 500),
    ]
    for max_chars in (DEFAULT_GIST_MAX_CHARS, 200, 64, 10, 1):
        gist = distill_gist("Bounded", turns, max_chars=max_chars)
        assert len(gist) <= max_chars


def test_distill_gist_truncates_overlong_turn_text():
    long_text = "x" * (GIST_TURN_MAX_CHARS * 10)
    gist = distill_gist("Title", [GistTurn(role="user", text=long_text)])
    turn_line = gist.split("\n")[1]
    assert turn_line == f"user: {'x' * GIST_TURN_MAX_CHARS}..."


def test_distill_gist_empty_conversation_degrades_to_title():
    assert distill_gist("Only a title", []) == "Only a title"
    assert distill_gist("Title", [GistTurn(role="user", text="   ")]) == "Title"


def test_distill_gist_fully_empty_is_empty_string():
    assert distill_gist("", []) == ""


def test_distill_gist_collapses_whitespace_deterministically():
    turns = [
        GistTurn(role="user", text="line one\n\nline two\twith tabs"),
        GistTurn(role="assistant", text="  padded   answer  "),
    ]
    gist = distill_gist("Whitespace", turns)
    assert gist == (
        "Whitespace\n"
        "user: line one line two with tabs\n"
        "assistant: padded answer"
    )
