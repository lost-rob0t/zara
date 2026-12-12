"""Tests for the ChatGPT provider: 2024 monolithic + 2026 sharded exports.

Covers detection of both export generations from a zip central directory or
a plain directory listing, the mapping-walk conversation parser (text, voice
transcripts, tool turns, dangling turns), shard-ordered iteration that never
reads media-heavy entries, flag marking, summary candidate gists, streaming
invariants, and determinism.
"""

from __future__ import annotations

import builtins
import json
import os
import zipfile
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Dict, Iterator, List

import pytest

from zara.chat_import import ChatProvider, ChatRecord, export_sha
from zara.chat_import.providers import ChatGPTProvider
from zara.chat_import.providers import chatgpt as chatgpt_module

FIXTURES_DIR = Path(__file__).parent / "fixtures" / "chat_import"
CHATGPT_2024_FIXTURE = FIXTURES_DIR / "chatgpt_2024" / "conversations.json"
CHATGPT_2026_DIR = FIXTURES_DIR / "chatgpt_2026"
EDGE_2026_DIR = FIXTURES_DIR / "chatgpt_edge" / "2026-dir"
EDGE_2024_DIR = FIXTURES_DIR / "chatgpt_edge" / "2024-dir"

UTC = timezone.utc
ZIP_DATE_TIME = (2024, 1, 1, 0, 0, 0)


def load_fixture(path: Path) -> Any:
    return json.loads(path.read_text(encoding="utf-8"))


def utc(epoch: float) -> datetime:
    return datetime.fromtimestamp(epoch, tz=UTC)


def build_zip(path: Path, entries: Dict[str, Any]) -> Path:
    with zipfile.ZipFile(path, "w") as archive:
        for name, payload in entries.items():
            info = zipfile.ZipInfo(name, date_time=ZIP_DATE_TIME)
            info.compress_type = zipfile.ZIP_STORED
            if isinstance(payload, bytes):
                data = payload
            else:
                data = json.dumps(payload).encode("utf-8")
            archive.writestr(info, data)
    return path


def conversations_2024() -> List[Dict[str, Any]]:
    return load_fixture(CHATGPT_2024_FIXTURE)


def conversations_2026() -> List[Dict[str, Any]]:
    return [
        conversation
        for shard_name in ("conversations-000.json", "conversations-001.json")
        for conversation in load_fixture(CHATGPT_2026_DIR / shard_name)
    ]


def records_of(provider: ChatGPTProvider, path: str) -> List[ChatRecord]:
    return list(provider.parse(path))


def by_id(records: List[ChatRecord], conversation_id: str) -> ChatRecord:
    return next(record for record in records if record.conversation_id == conversation_id)


class CountingFile:
    """File wrapper tallying every byte served through read()."""

    def __init__(self, handle, stats: Dict[str, int]) -> None:
        self._handle = handle
        self._stats = stats

    def read(self, size=-1) -> bytes:
        chunk = self._handle.read(size)
        self._stats["bytes"] += len(chunk)
        self._stats["reads"] += 1
        if size and size > 0:
            self._stats["max_read"] = max(self._stats["max_read"], size)
        return chunk

    def seek(self, *args) -> int:
        return self._handle.seek(*args)

    def tell(self) -> int:
        return self._handle.tell()

    def readable(self) -> bool:
        return True

    def seekable(self) -> bool:
        return True

    def close(self) -> None:
        self._handle.close()

    def __enter__(self):
        self._handle.__enter__()
        return self

    def __exit__(self, *exc_info):
        return self._handle.__exit__(*exc_info)


def test_provider_satisfies_frozen_seam():
    provider = ChatGPTProvider()
    assert isinstance(provider, ChatProvider)
    assert provider.provider_id == "chatgpt"
    assert provider.export_format_version == "2024+2026"


def test_detect_2024_zip_confidence_levels(tmp_path):
    provider = ChatGPTProvider()
    conversations = conversations_2024()

    plain = build_zip(tmp_path / "plain-2024.zip", {"conversations.json": conversations})
    boosted = build_zip(
        tmp_path / "boosted-2024.zip",
        {
            "conversations.json": conversations,
            "message_feedback.json": [{"synthetic": "placeholder"}],
        },
    )
    model_comparisons = build_zip(
        tmp_path / "comparisons-2024.zip",
        {
            "conversations.json": conversations,
            "model_comparisons.json": [{"synthetic": "placeholder"}],
        },
    )

    assert provider.detect(str(plain)) == pytest.approx(0.9)
    assert provider.detect(str(boosted)) == pytest.approx(1.0)
    assert provider.detect(str(model_comparisons)) == pytest.approx(1.0)


def test_detect_2026_zip_confidence_levels(tmp_path):
    provider = ChatGPTProvider()
    full = build_zip(
        tmp_path / "full-2026.zip",
        {
            "conversations-000.json": load_fixture(CHATGPT_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(CHATGPT_2026_DIR / "conversations-001.json"),
            "conversation_summaries.json": load_fixture(CHATGPT_2026_DIR / "conversation_summaries.json"),
            "user_settings.json": load_fixture(CHATGPT_2026_DIR / "user_settings.json"),
        },
    )
    shards_only = build_zip(
        tmp_path / "shards-2026.zip",
        {
            "conversations-000.json": load_fixture(CHATGPT_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(CHATGPT_2026_DIR / "conversations-001.json"),
        },
    )

    assert provider.detect(str(full)) == pytest.approx(1.0)
    assert provider.detect(str(shards_only)) == pytest.approx(0.9)


def test_detect_prefers_2026_when_both_generations_present(tmp_path):
    provider = ChatGPTProvider()
    both = build_zip(
        tmp_path / "both.zip",
        {
            "conversations.json": conversations_2024(),
            "conversations-000.json": conversations_2026()[:2],
            "conversation_summaries.json": [],
            "user_settings.json": [],
            "message_feedback.json": [{"synthetic": "placeholder"}],
            "model_comparisons.json": [{"synthetic": "placeholder"}],
        },
    )
    assert provider.detect(str(both)) == pytest.approx(1.0)


def test_detect_directory_layouts():
    provider = ChatGPTProvider()
    assert provider.detect(str(EDGE_2026_DIR)) == pytest.approx(1.0)
    assert provider.detect(str(EDGE_2024_DIR)) == pytest.approx(1.0)
    assert provider.detect(str(EDGE_2024_DIR / "conversations.json")) == 0.0


def test_detect_rejects_non_matching_paths(tmp_path):
    provider = ChatGPTProvider()

    empty_zip = build_zip(tmp_path / "empty.zip", {"readme.txt": b"nothing"})
    assert provider.detect(str(empty_zip)) == 0.0

    json_zip = build_zip(tmp_path / "json.zip", {"data.json": [{"unrelated": True}]})
    assert provider.detect(str(json_zip)) == 0.0

    assert provider.detect(str(tmp_path / "missing.zip")) == 0.0
    assert provider.detect(str(tmp_path)) == 0.0

    garbage = tmp_path / "garbage.zip"
    garbage.write_bytes(b"definitely not a zip file")
    assert provider.detect(str(garbage)) == 0.0


def test_parse_2024_zip_records(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(tmp_path / "export-2024.zip", {"conversations.json": conversations_2024()})
    digest = export_sha(str(archive))

    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-000000000005",
        "00000000-0000-4000-8000-000000000007",
        "00000000-0000-4000-8000-000000000010",
        "00000000-0000-4000-8000-000000000014",
        "00000000-0000-4000-8000-000000000018",
        "00000000-0000-4000-8000-000000000022",
    ]

    first = records[0]
    assert first.source == "chatgpt"
    assert first.title == "Synthetic wake word tuning"
    assert first.created == datetime(2025, 1, 1, tzinfo=UTC)
    assert first.updated == datetime(2025, 1, 1, 1, 0, tzinfo=UTC)
    assert first.effective_time == first.created
    assert dict(first.msg_counts) == {"user": 2, "assistant": 2}
    assert first.model_era == "synthetic-model"
    assert first.confidence == 1.0
    assert first.memory_scope == "personal"
    assert first.is_do_not_remember is False
    assert first.provenance["export_sha"] == digest
    assert first.provenance["export_generation"] == "2024"
    assert first.gist.startswith("Synthetic wake word tuning\n")
    assert "user: Synthetic question about tuning a placeholder wake word." in first.gist
    assert "assistant: Synthetic confirmation that the placeholder phrase is shorter." in first.gist

    empty = records[1]
    assert empty.gist == "Synthetic empty conversation"
    assert dict(empty.msg_counts) == {}
    assert empty.model_era is None

    dangling = records[2]
    assert dict(dangling.msg_counts) == {"user": 1}
    assert "user: Synthetic question that was never answered." in dangling.gist

    voice = records[3]
    assert "user: Synthetic transcript of a placeholder voice memo." in voice.gist
    assert "assistant: Synthetic reply to the placeholder voice memo transcript." in voice.gist
    assert dict(voice.msg_counts) == {"user": 1, "assistant": 1}

    read_only = records[4]
    assert read_only.is_do_not_remember is False
    assert read_only.memory_scope == "personal"


def test_parse_2024_flags_are_marked_not_dropped(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(tmp_path / "flagged-2024.zip", {"conversations.json": conversations_2024()})

    records = records_of(provider, str(archive))
    assert len(records) == 6

    flagged = [record for record in records if record.is_do_not_remember]
    assert len(flagged) == 1
    assert flagged[0].conversation_id == "00000000-0000-4000-8000-000000000022"
    assert flagged[0].memory_scope == "personal"
    assert flagged[0].provenance["export_generation"] == "2024"


def test_chatgpt_memory_scope_normalizes_to_personal_with_raw_in_provenance(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(tmp_path / "scope-2024.zip", {"conversations.json": conversations_2024()})

    records = records_of(provider, str(archive))

    flagged = by_id(records, "00000000-0000-4000-8000-000000000022")
    assert flagged.memory_scope == "personal"
    assert flagged.provenance["chatgpt_memory_scope"] == "global_enabled"
    assert flagged.is_do_not_remember is True

    unscoped = by_id(records, "00000000-0000-4000-8000-000000000005")
    assert unscoped.memory_scope == "personal"
    assert "chatgpt_memory_scope" not in unscoped.provenance


def test_parse_2026_zip_shard_order_and_undated_damping(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(
        tmp_path / "export-2026.zip",
        {
            "conversations-000.json": load_fixture(CHATGPT_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(CHATGPT_2026_DIR / "conversations-001.json"),
            "conversation_summaries.json": load_fixture(CHATGPT_2026_DIR / "conversation_summaries.json"),
            "user_settings.json": load_fixture(CHATGPT_2026_DIR / "user_settings.json"),
        },
    )
    digest = export_sha(str(archive))

    records = records_of(provider, str(archive))
    conversation_records = records[:4]
    assert [record.conversation_id for record in conversation_records] == [
        "00000000-0000-4000-8000-000000000028",
        "00000000-0000-4000-8000-000000000032",
        "00000000-0000-4000-8000-000000000036",
        "00000000-0000-4000-8000-000000000040",
    ]
    for record in conversation_records:
        assert record.provenance["export_generation"] == "2026"
        assert record.provenance["export_sha"] == digest
        assert record.memory_scope == "personal"
        assert record.provenance["chatgpt_memory_scope"] == "global_enabled"

    assert conversation_records[0].created == utc(1735693740.0)
    assert conversation_records[0].updated == utc(1735693920.0)
    assert dict(conversation_records[0].msg_counts) == {"user": 2, "assistant": 2}
    assert conversation_records[0].model_era == "synthetic-model"

    assert conversation_records[1].is_do_not_remember is False

    flagged = conversation_records[2]
    assert flagged.is_do_not_remember is True
    assert flagged.memory_scope == "personal"

    undated = conversation_records[3]
    assert undated.created is None
    assert undated.updated is None
    assert undated.effective_time is None
    assert undated.confidence == pytest.approx(0.5)


def test_parse_2026_unmatched_summaries_become_damped_candidates(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(
        tmp_path / "summaries-2026.zip",
        {
            "conversations-000.json": load_fixture(CHATGPT_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(CHATGPT_2026_DIR / "conversations-001.json"),
            "conversation_summaries.json": load_fixture(CHATGPT_2026_DIR / "conversation_summaries.json"),
        },
    )

    records = records_of(provider, str(archive))
    assert len(records) == 6

    candidates = records[4:]
    for candidate in candidates:
        assert candidate.title == "(memory summary)"
        assert candidate.created is None
        assert candidate.updated is None
        assert candidate.source == "chatgpt"
        assert candidate.gist.startswith("Synthetic summary of the placeholder")
        assert candidate.confidence == pytest.approx(0.25)
    assert {candidate.conversation_id for candidate in candidates} == {
        "000000000000000000000000000000d1",
        "000000000000000000000000000000d4",
    }


def test_parse_2026_directory_layout_matches_zip_semantics():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2026_DIR))
    conversation_records = records[:7]
    assert [record.conversation_id for record in conversation_records] == [
        "00000000-0000-4000-8000-0000000000b0",
        "00000000-0000-4000-8000-0000000000b8",
        "00000000-0000-4000-8000-0000000000bc",
        "00000000-0000-4000-8000-0000000000e0",
        "00000000-0000-4000-8000-0000000000e4",
        "00000000-0000-4000-8000-0000000000f2",
        "00000000-0000-4000-8000-0000000000f8",
    ]


def test_walk_handles_tool_thoughts_and_multimodal():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2026_DIR))
    tool_record = by_id(records, "00000000-0000-4000-8000-0000000000b0")
    assert dict(tool_record.msg_counts) == {"user": 1, "assistant": 2, "tool": 1}
    assert tool_record.model_era == "gpt-5-era"
    assert "user: Synthetic question that needs a placeholder tool." in tool_record.gist
    assert "tool: Synthetic tool output placeholder." in tool_record.gist
    assert "assistant: Synthetic answer using the placeholder tool output." in tool_record.gist
    assert "Synthetic internal reasoning placeholder thoughts." not in tool_record.gist

    dangling = by_id(records, "00000000-0000-4000-8000-0000000000b8")
    assert dict(dangling.msg_counts) == {"user": 1, "assistant": 1}
    assert "user: Synthetic dangling pointer question placeholder." in dangling.gist
    assert "assistant: Synthetic dangling pointer answer placeholder." in dangling.gist
    assert dangling.model_era == "auto"

    multimodal = by_id(records, "00000000-0000-4000-8000-0000000000bc")
    assert multimodal.title == "(untitled)"
    assert "user: Synthetic multimodal placeholder text." in multimodal.gist
    assert "placeholder.bin" not in multimodal.gist
    assert multimodal.model_era is None


def test_malformed_messages_are_counted_but_not_gisted():
    provider = ChatGPTProvider()

    record = by_id(
        records_of(provider, str(EDGE_2026_DIR)),
        "00000000-0000-4000-8000-0000000000e4",
    )
    assert dict(record.msg_counts) == {
        "system": 1,
        "user": 1,
        "tool": 1,
        "assistant": 1,
    }
    assert record.model_era == "gpt-4-era"
    assert record.gist == (
        "Synthetic malformed message conversation\n"
        "assistant: Synthetic malformed answer placeholder."
    )


def test_broken_chain_falls_back_to_insertion_order():
    provider = ChatGPTProvider()

    record = by_id(
        records_of(provider, str(EDGE_2026_DIR)),
        "00000000-0000-4000-8000-0000000000f2",
    )
    assert dict(record.msg_counts) == {"user": 1}
    assert record.gist == (
        "Synthetic broken chain conversation\n"
        "user: Synthetic broken chain question placeholder."
    )
    assert record.model_era is None


def test_cyclic_chain_terminates_deterministically():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2026_DIR))
    record = by_id(records, "00000000-0000-4000-8000-0000000000f8")
    assert dict(record.msg_counts) == {"user": 1, "assistant": 1}
    assert "user: Synthetic cyclic chain question placeholder." in record.gist
    assert records.count(record) == 1


def test_matched_summary_gists_empty_conversation_with_passthrough_confidence():
    provider = ChatGPTProvider()

    record = by_id(
        records_of(provider, str(EDGE_2026_DIR)),
        "00000000-0000-4000-8000-0000000000e0",
    )
    assert record.gist == "Synthetic summary text for the placeholder empty conversation."
    assert record.created == utc(1735729200.0)
    assert record.confidence == pytest.approx(0.5)


def test_distilled_gist_wins_over_matched_summary_for_conversations_with_turns():
    provider = ChatGPTProvider()

    record = by_id(
        records_of(provider, str(EDGE_2026_DIR)),
        "00000000-0000-4000-8000-0000000000b0",
    )
    assert record.gist.startswith("Synthetic tool usage conversation\n")
    assert "Synthetic memory digest for the placeholder tool usage conversation." not in record.gist
    assert record.confidence == 1.0


def test_summary_confidence_shapes():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2026_DIR))
    candidates = records[7:]
    assert [candidate.conversation_id for candidate in candidates] == [
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1",
        "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb2",
        "ccccccccccccccccccccccccccccccc3",
    ]
    assert candidates[0].confidence == pytest.approx(0.25)
    assert candidates[1].gist == "Synthetic encoded summary placeholder."
    assert candidates[1].confidence == pytest.approx(0.35)
    assert candidates[2].confidence == pytest.approx(0.25)
    assert candidates[2].gist == "{not valid json placeholder"


def test_legacy_2024_directory_walk():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2024_DIR))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-0000000000f0",
        "00000000-0000-4000-8000-0000000000f6",
    ]

    tool_record = records[0]
    assert dict(tool_record.msg_counts) == {"user": 1, "assistant": 1, "tool": 1}
    assert tool_record.gist.index("user: ") < tool_record.gist.index("assistant: ")
    assert tool_record.gist.index("assistant: ") < tool_record.gist.index("tool: ")

    dangling = records[1]
    assert "user: Synthetic legacy dangling question placeholder." in dangling.gist
    assert dangling.created == utc(1735736400.0)


def test_stub_conversation_is_skipped():
    provider = ChatGPTProvider()

    records = records_of(provider, str(EDGE_2026_DIR))
    conversation_ids = [record.conversation_id for record in records[:7]]
    assert len(conversation_ids) == 7
    assert all(conversation_ids)
    assert all("-" in conversation_id for conversation_id in conversation_ids)


def test_zip_streaming_never_reads_media_entries(tmp_path, monkeypatch):
    provider = ChatGPTProvider()
    media_blob = os.urandom(8 * 1024 * 1024)
    archive = build_zip(
        tmp_path / "media-heavy.zip",
        {
            "pages/page_placeholder/dummy-media.bin": media_blob,
            "sites/site_placeholder.bin": os.urandom(1024 * 1024),
            "conversations-000.json": load_fixture(EDGE_2026_DIR / "conversations-000.json"),
            "conversation_summaries.json": load_fixture(EDGE_2026_DIR / "conversation_summaries.json"),
        },
    )
    archive_size = archive.stat().st_size
    stats = {"bytes": 0, "reads": 0, "max_read": 0}
    real_open = builtins.open

    def counting_open(file, mode="r", *args, **kwargs):
        handle = real_open(file, mode, *args, **kwargs)
        if str(file) == str(archive) and "b" in mode:
            return CountingFile(handle, stats)
        return handle

    monkeypatch.setattr(builtins, "open", counting_open)
    monkeypatch.setattr(chatgpt_module, "export_sha", lambda path: "f" * 128)

    records = records_of(provider, str(archive))

    assert len(records) == 7 + 3
    assert stats["bytes"] < 1_000_000
    assert stats["bytes"] < archive_size
    assert stats["max_read"] <= 1_048_576


def test_shards_iterate_in_numeric_order(tmp_path):
    provider = ChatGPTProvider()

    def shard(index: int) -> List[Dict[str, Any]]:
        return [
            {
                "conversation_id": f"00000000-0000-4000-8000-00000000{index:04x}",
                "id": f"00000000-0000-4000-8000-00000000{index:04x}",
                "title": f"Synthetic shard {index} placeholder",
                "create_time": 1735736400.0 + index,
                "update_time": 1735736400.0 + index,
                "memory_scope": "global_enabled",
                "mapping": {
                    f"{index:03d}-root": {
                        "id": f"{index:03d}-root",
                        "message": None,
                        "parent": None,
                    },
                    f"{index:03d}-user": {
                        "id": f"{index:03d}-user",
                        "message": {
                            "id": f"{index:03d}-user",
                            "author": {"role": "user", "name": None},
                            "create_time": 1735736400.0 + index,
                            "content": {
                                "content_type": "text",
                                "parts": [f"Synthetic shard {index} question."],
                            },
                            "metadata": {},
                        },
                        "parent": f"{index:03d}-root",
                    },
                },
                "current_node": f"{index:03d}-user",
            }
        ]

    archive = build_zip(
        tmp_path / "out-of-order.zip",
        {
            "conversations-002.json": shard(2),
            "conversations-000.json": shard(0),
            "conversations-001.json": shard(1),
        },
    )

    records = records_of(provider, str(archive))
    assert [record.title for record in records] == [
        "Synthetic shard 0 placeholder",
        "Synthetic shard 1 placeholder",
        "Synthetic shard 2 placeholder",
    ]


def test_determinism_same_zip_parsed_twice(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(
        tmp_path / "determinism.zip",
        {
            "conversations.json": conversations_2024(),
            "conversations-000.json": load_fixture(EDGE_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(EDGE_2026_DIR / "conversations-000.json"),
            "conversation_summaries.json": load_fixture(EDGE_2026_DIR / "conversation_summaries.json"),
        },
    )

    first = records_of(provider, str(archive))
    second = records_of(provider, str(archive))
    assert first == second
    assert len(first) > 0
    assert first[0].provenance["export_sha"] == export_sha(str(archive))


def test_determinism_two_identical_zip_builds(tmp_path):
    provider = ChatGPTProvider()
    entries = {
        "conversations-000.json": load_fixture(EDGE_2026_DIR / "conversations-000.json"),
        "conversation_summaries.json": load_fixture(EDGE_2026_DIR / "conversation_summaries.json"),
    }
    first_zip = build_zip(tmp_path / "first.zip", entries)
    second_zip = build_zip(tmp_path / "second.zip", entries)
    assert first_zip.read_bytes() == second_zip.read_bytes()

    first = records_of(provider, str(first_zip))
    second = records_of(provider, str(second_zip))
    assert first == second
    assert first[0].provenance["export_sha"] == second[0].provenance["export_sha"]


def test_directory_export_sha_is_deterministic_and_content_sensitive(tmp_path):
    provider = ChatGPTProvider()
    export_dir = tmp_path / "export"
    (export_dir / "pages").mkdir(parents=True)
    (export_dir / "pages" / "unused.bin").write_bytes(os.urandom(4096))

    shard_source = EDGE_2026_DIR / "conversations-000.json"
    (export_dir / "conversations-000.json").write_bytes(shard_source.read_bytes())
    summaries_source = EDGE_2026_DIR / "conversation_summaries.json"
    (export_dir / "conversation_summaries.json").write_bytes(summaries_source.read_bytes())

    first = records_of(provider, str(export_dir))
    second = records_of(provider, str(export_dir))
    assert first == second
    assert first[0].provenance["export_sha"] == second[0].provenance["export_sha"]
    assert first[0].provenance["export_generation"] == "2026"

    mutated = json.loads(shard_source.read_text(encoding="utf-8"))
    mutated[0]["title"] = "Synthetic mutated title placeholder"
    (export_dir / "conversations-000.json").write_text(json.dumps(mutated), encoding="utf-8")
    third = records_of(provider, str(export_dir))
    assert third[0].provenance["export_sha"] != first[0].provenance["export_sha"]


def test_parse_raises_valueerror_for_unmatched_paths(tmp_path):
    provider = ChatGPTProvider()

    assert provider.detect(str(tmp_path / "missing.zip")) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(tmp_path / "missing.zip"))

    unrelated_zip = build_zip(tmp_path / "unrelated.zip", {"data.json": [{"unrelated": True}]})
    assert provider.detect(str(unrelated_zip)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(unrelated_zip))

    empty_dir = tmp_path / "empty-dir"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(empty_dir))


def test_summary_index_rejects_malformed_payload(tmp_path):
    provider = ChatGPTProvider()

    dict_payload = build_zip(
        tmp_path / "dict-summaries.zip",
        {
            "conversations-000.json": [],
            "conversation_summaries.json": {"not": "a list"},
        },
    )
    assert records_of(provider, str(dict_payload)) == []

    malformed = build_zip(
        tmp_path / "malformed-summaries.zip",
        {
            "conversations-000.json": [],
            "conversation_summaries.json": [
                None,
                {},
                {"": "no key placeholder"},
                ["not", "a", "dict"],
                {
                    "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeee5": {
                        "memory": "Synthetic numeric confidence placeholder.",
                        "confidence": 5,
                    }
                },
            ],
        },
    )
    records = records_of(provider, str(malformed))
    assert len(records) == 1
    assert records[0].conversation_id == "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeee5"
    assert records[0].gist == "Synthetic numeric confidence placeholder."
    assert records[0].confidence == pytest.approx(0.25)


def test_invalid_timestamps_are_ignored(tmp_path):
    provider = ChatGPTProvider()
    conversation = conversations_2026()[0]
    conversation["create_time"] = "not-a-number"
    conversation["update_time"] = True
    archive = build_zip(
        tmp_path / "invalid-times.zip",
        {"conversations-000.json": [conversation], "conversation_summaries.json": []},
    )

    records = records_of(provider, str(archive))
    assert len(records) == 1
    assert records[0].created is None
    assert records[0].updated is None
    assert records[0].confidence == pytest.approx(0.5)


def test_non_list_conversations_payload_is_ignored(tmp_path):
    provider = ChatGPTProvider()
    archive = build_zip(
        tmp_path / "dict-conversations.zip",
        {"conversations.json": {"not": "a list"}},
    )

    assert provider.detect(str(archive)) == pytest.approx(0.9)
    assert records_of(provider, str(archive)) == []


def test_duplicate_monolith_in_directory_prefers_first_found(tmp_path):
    provider = ChatGPTProvider()
    export_dir = tmp_path / "export"
    (export_dir / "nested").mkdir(parents=True)
    (export_dir / "conversations.json").write_bytes(CHATGPT_2024_FIXTURE.read_bytes())
    (export_dir / "nested" / "conversations.json").write_text("[]", encoding="utf-8")

    records = records_of(provider, str(export_dir))
    assert len(records) == 6
    assert records[0].conversation_id == "00000000-0000-4000-8000-000000000005"


def test_degenerate_conversation_shapes_are_tolerated(tmp_path):
    provider = ChatGPTProvider()
    mappingless = {
        "conversation_id": "00000000-0000-4000-8000-00000000aa01",
        "id": "00000000-0000-4000-8000-00000000aa01",
        "title": "Synthetic mappingless conversation",
        "create_time": 1735743600.0,
        "update_time": 1735743600.0,
    }
    author_null = {
        "conversation_id": "00000000-0000-4000-8000-00000000aa02",
        "id": "00000000-0000-4000-8000-00000000aa02",
        "title": "Synthetic author null conversation",
        "create_time": 1735747200.0,
        "update_time": 1735747200.0,
        "mapping": {
            "aa02-root": {"id": "aa02-root", "message": None, "parent": None},
            "aa02-ghost": {
                "id": "aa02-ghost",
                "message": {
                    "id": "aa02-ghost",
                    "author": None,
                    "create_time": 1735747200.0,
                    "content": {
                        "content_type": "text",
                        "parts": ["Synthetic ghost author placeholder."],
                    },
                    "metadata": {},
                },
                "parent": "aa02-root",
            },
        },
        "current_node": "aa02-ghost",
    }
    archive = build_zip(
        tmp_path / "degenerate.zip",
        {
            "conversations-000.json": [None, "junk", mappingless, author_null],
            "conversation_summaries.json": [
                {
                    "00000000-0000-4000-8000-00000000aa01": (
                        "Synthetic dashed key summary placeholder."
                    )
                }
            ],
        },
    )

    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-00000000aa01",
        "00000000-0000-4000-8000-00000000aa02",
    ]

    mappingless_record = records[0]
    assert dict(mappingless_record.msg_counts) == {}
    assert mappingless_record.created == utc(1735743600.0)
    assert mappingless_record.gist == "Synthetic dashed key summary placeholder."
    assert mappingless_record.confidence == pytest.approx(0.5)

    ghost = records[1]
    assert dict(ghost.msg_counts) == {}
    assert ghost.gist == "Synthetic author null conversation"
    assert ghost.created == utc(1735747200.0)
