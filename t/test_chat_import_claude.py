"""Tests for the Claude provider: claude.ai "Export data" archives.

Covers detection of raw and re-zipped archive layouts from the zip central
directory plus plain directory listings, the ChatGPT-shape veto via a
bounded fingerprint read, linear chat_messages parsing (content blocks,
dangling turns, blank titles, undated damping, ISO offsets), projects.json
context records, streaming invariants, and determinism.
"""

from __future__ import annotations

import builtins
import json
import os
import re
import zipfile
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any, Dict, List

import pytest

from zara.chat_import import ChatProvider, ChatRecord, export_sha
from zara.chat_import.providers import claude as claude_module
from zara.chat_import.providers.claude import ClaudeProvider

FIXTURES_DIR = Path(__file__).parent / "fixtures" / "chat_import"
CLAUDE_EDGE_DIR = FIXTURES_DIR / "claude_edge"
CHATGPT_2024_FIXTURE = FIXTURES_DIR / "chatgpt_2024" / "conversations.json"
CHATGPT_2026_DIR = FIXTURES_DIR / "chatgpt_2026"

UUID_PATTERN = re.compile(
    r"^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"
)
EMAIL_PATTERN = re.compile(r"[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.[A-Za-z]{2,}")

CONVERSATION_IDS = [
    f"00000000-0000-4000-8000-00000000c00{index}" for index in range(1, 6)
]
PROJECT_ID = "00000000-0000-4000-8000-00000000d001"
BLANK_PROJECT_ID = "00000000-0000-4000-8000-00000000d003"
ALL_RECORD_IDS = CONVERSATION_IDS + [
    PROJECT_ID,
    f"{PROJECT_ID}:0",
    f"{PROJECT_ID}:1",
    BLANK_PROJECT_ID,
]

UTC = timezone.utc
OFFSET_PLUS_TWO = timezone(timedelta(hours=2))
OFFSET_MINUS_FIVE = timezone(timedelta(hours=-5))
ZIP_DATE_TIME = (2024, 1, 1, 0, 0, 0)


def load_fixture(path: Path) -> Any:
    return json.loads(path.read_text(encoding="utf-8"))


def conversations() -> List[Dict[str, Any]]:
    return load_fixture(CLAUDE_EDGE_DIR / "conversations.json")


def projects() -> List[Dict[str, Any]]:
    return load_fixture(CLAUDE_EDGE_DIR / "projects.json")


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


def build_claude_zip(path: Path, wrap: str = "") -> Path:
    prefix = f"{wrap}/" if wrap else ""
    return build_zip(
        path,
        {
            f"{prefix}conversations.json": conversations(),
            f"{prefix}projects.json": projects(),
            f"{prefix}users.json": [
                {
                    "uuid": "00000000-0000-4000-8000-00000000a001",
                    "email": "synthetic-user@example.invalid",
                }
            ],
        },
    )


def records_of(provider: ClaudeProvider, path: str) -> List[ChatRecord]:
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
    provider = ClaudeProvider()
    assert isinstance(provider, ChatProvider)
    assert provider.provider_id == "claude"
    assert provider.export_format_version == "v1"


def test_claude_fixtures_are_synthetic_and_faithful():
    for conversation in conversations():
        assert UUID_PATTERN.match(conversation["uuid"])
        name = conversation["name"]
        assert name == "" or name.startswith("Synthetic")
        for key in ("created_at", "updated_at"):
            value = conversation[key]
            assert value is None or isinstance(value, str)
        model = conversation.get("model")
        assert model is None or "synthetic" in str(model).lower()
        for message in conversation["chat_messages"]:
            assert message["sender"] in ("human", "assistant")
            content = message.get("content", [])
            assert isinstance(content, list)
            for block in content:
                assert isinstance(block.get("type"), str)
                for key, value in block.items():
                    if key != "type" and isinstance(value, str):
                        assert "Synthetic" in value or "placeholder" in value
    for project in projects():
        assert UUID_PATTERN.match(project["uuid"])
        name = project["name"]
        assert name == "" or name.startswith("Synthetic")
    for fixture_path in CLAUDE_EDGE_DIR.glob("*.json"):
        text = fixture_path.read_text(encoding="utf-8")
        assert EMAIL_PATTERN.search(text) is None, fixture_path


def test_detect_raw_zip_confidence_levels(tmp_path):
    provider = ClaudeProvider()
    full = build_claude_zip(tmp_path / "full.zip")
    conversations_only = build_zip(
        tmp_path / "convs-only.zip", {"conversations.json": conversations()}
    )
    assert provider.detect(str(full)) == pytest.approx(1.0)
    assert provider.detect(str(conversations_only)) == pytest.approx(0.9)


def test_detect_chat_conversations_alias_zip(tmp_path):
    provider = ClaudeProvider()
    alias = build_zip(
        tmp_path / "alias.zip", {"chat_conversations.json": conversations()}
    )
    assert provider.detect(str(alias)) == pytest.approx(0.9)


def test_detect_rezipped_single_wrapping_directory(tmp_path):
    provider = ClaudeProvider()
    wrapped = build_claude_zip(tmp_path / "wrapped.zip", wrap="claude-export-data")
    assert provider.detect(str(wrapped)) == pytest.approx(1.0)


def test_detect_rejects_chatgpt_shapes(tmp_path):
    provider = ClaudeProvider()
    chatgpt_2024 = build_zip(
        tmp_path / "chatgpt-2024.zip",
        {"conversations.json": load_fixture(CHATGPT_2024_FIXTURE)},
    )
    assert provider.detect(str(chatgpt_2024)) == 0.0

    sharded = build_zip(
        tmp_path / "chatgpt-2026.zip",
        {
            "conversations-000.json": load_fixture(CHATGPT_2026_DIR / "conversations-000.json"),
            "conversations-001.json": load_fixture(CHATGPT_2026_DIR / "conversations-001.json"),
            "conversation_summaries.json": load_fixture(
                CHATGPT_2026_DIR / "conversation_summaries.json"
            ),
            "user_settings.json": load_fixture(CHATGPT_2026_DIR / "user_settings.json"),
        },
    )
    assert provider.detect(str(sharded)) == 0.0


def test_detect_directory_and_unmatched_paths(tmp_path):
    provider = ClaudeProvider()
    assert provider.detect(str(CLAUDE_EDGE_DIR)) == pytest.approx(1.0)

    empty_dir = tmp_path / "empty-dir"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0

    assert provider.detect(str(tmp_path / "missing.zip")) == 0.0

    garbage = tmp_path / "garbage.zip"
    garbage.write_bytes(b"definitely not a zip file")
    assert provider.detect(str(garbage)) == 0.0

    unrelated = build_zip(tmp_path / "unrelated.zip", {"data.json": [{"unrelated": True}]})
    assert provider.detect(str(unrelated)) == 0.0


def test_detect_empty_conversations_keeps_name_evidence(tmp_path):
    provider = ClaudeProvider()
    empty_payload = build_zip(tmp_path / "empty-list.zip", {"conversations.json": []})
    assert provider.detect(str(empty_payload)) == pytest.approx(0.9)


def test_detect_fingerprint_never_reads_whole_archive(tmp_path, monkeypatch):
    provider = ClaudeProvider()
    huge_text = "Synthetic long content placeholder. " * 200_000
    huge_conversation = dict(conversations()[0])
    huge_conversation["chat_messages"] = [
        dict(
            conversations()[0]["chat_messages"][0],
            text=huge_text,
            content=[{"type": "text", "text": huge_text}],
        )
    ]
    archive = build_zip(
        tmp_path / "huge.zip",
        {"conversations.json": [huge_conversation], "projects.json": projects()},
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
    assert provider.detect(str(archive)) == pytest.approx(1.0)
    assert stats["bytes"] < 1_000_000
    assert stats["bytes"] < archive_size
    assert stats["max_read"] <= 1_048_576


def test_parse_raw_zip_conversation_records(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    digest = export_sha(str(archive))

    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records[:5]] == CONVERSATION_IDS

    first = records[0]
    assert first.source == "claude"
    assert first.title == "Synthetic offset timestamps chat"
    assert first.created == datetime(2025, 6, 1, 12, 0, tzinfo=OFFSET_PLUS_TWO)
    assert first.updated == datetime(2025, 6, 1, 12, 5, tzinfo=OFFSET_PLUS_TWO)
    assert first.effective_time == first.created
    assert first.created.utcoffset() == timedelta(hours=2)
    assert dict(first.msg_counts) == {"human": 1, "assistant": 1}
    assert first.model_era is None
    assert first.confidence == 1.0
    assert first.provenance["export_sha"] == digest
    assert first.provenance["record_kind"] == "conversation"
    assert "user: Synthetic question about placeholder offsets." in first.gist
    assert "assistant: Synthetic answer about placeholder offsets." in first.gist
    assert "Synthetic internal reasoning placeholder." not in first.gist
    assert "Synthetic tool-use rendering placeholder." not in first.gist


def test_parse_preserves_export_timezone_offsets(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    records = records_of(provider, str(archive))

    utc_conversation = by_id(records, CONVERSATION_IDS[1])
    assert utc_conversation.created == datetime(2025, 1, 15, 8, 30, tzinfo=UTC)

    fractional = by_id(records, CONVERSATION_IDS[3])
    assert fractional.created == datetime(2025, 3, 20, 10, 0, 0, 500000, tzinfo=UTC)
    assert fractional.model_era == "claude-synthetic-4"
    assert "assistant: Synthetic flat-text fallback answer placeholder." in fractional.gist

    negative_offset = by_id(records, CONVERSATION_IDS[4])
    assert negative_offset.created == datetime(2025, 2, 10, 9, 0, tzinfo=OFFSET_MINUS_FIVE)
    assert negative_offset.created.utcoffset() == timedelta(hours=-5)


def test_parse_undated_conversation_is_damped_not_fabricated(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    records = records_of(provider, str(archive))

    undated = by_id(records, CONVERSATION_IDS[2])
    assert undated.created is None
    assert undated.updated is None
    assert undated.effective_time is None
    assert undated.confidence == pytest.approx(0.5)
    assert dict(undated.msg_counts) == {"human": 1, "assistant": 1}
    assert "user: Synthetic undated question placeholder." in undated.gist


def test_parse_blank_title_and_dangling_turn(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    records = records_of(provider, str(archive))

    dangling = by_id(records, CONVERSATION_IDS[1])
    assert dangling.title == "(untitled)"
    assert dict(dangling.msg_counts) == {"human": 1}
    assert "user: Synthetic dangling human turn placeholder." in dangling.gist


def test_parse_empty_conversation_survives(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    records = records_of(provider, str(archive))

    empty = by_id(records, CONVERSATION_IDS[4])
    assert empty.gist == "Synthetic empty conversation"
    assert dict(empty.msg_counts) == {}


def test_parse_projects_json_context_records(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "claude.zip")
    digest = export_sha(str(archive))

    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records] == ALL_RECORD_IDS

    project = records[5]
    assert project.source == "claude"
    assert project.title == "Synthetic project with knowledge"
    assert project.provenance["export_sha"] == digest
    assert project.provenance["record_kind"] == "project_context"
    assert project.created == datetime(2025, 4, 1, tzinfo=UTC)
    assert project.updated == datetime(2025, 5, 2, tzinfo=UTC)
    assert project.effective_time == project.created
    assert dict(project.msg_counts) == {}
    assert "Synthetic project description placeholder." in project.gist
    assert "Synthetic project instructions placeholder." in project.gist

    first_doc = records[6]
    assert first_doc.title == "Synthetic project with knowledge"
    assert first_doc.provenance["record_kind"] == "project_context"
    assert first_doc.gist.startswith("Synthetic knowledge doc\n")
    assert "user: Synthetic knowledge content placeholder for the docs." in first_doc.gist
    assert first_doc.created == datetime(2025, 5, 1, tzinfo=UTC)

    second_doc = records[7]
    assert second_doc.gist.startswith("synthetic-second-doc.md\n")
    assert "user: Synthetic second knowledge doc content placeholder." in second_doc.gist
    assert second_doc.created is None

    blank_project = records[8]
    assert blank_project.title == "(untitled)"
    assert blank_project.gist == "(untitled)"
    assert blank_project.created is None
    assert blank_project.confidence == pytest.approx(0.5)
    assert blank_project.provenance["record_kind"] == "project_context"


def test_detect_single_marker_word_in_user_text_is_not_vetoed(tmp_path):
    provider = ClaudeProvider()
    conversation = {
        "uuid": "00000000-0000-4000-8000-00000000f001",
        "name": "Synthetic marker word conversation",
        "created_at": "2025-09-01T00:00:00Z",
        "chat_messages": [
            {
                "uuid": "00000000-0000-4000-8000-00000000f002",
                "sender": "human",
                "text": "current_node",
                "content": [{"type": "text", "text": "current_node"}],
            },
            {
                "uuid": "00000000-0000-4000-8000-00000000f003",
                "sender": "assistant",
                "text": "Synthetic marker word answer placeholder.",
                "content": [
                    {"type": "text", "text": "Synthetic marker word answer placeholder."}
                ],
            },
        ],
    }
    archive = build_zip(
        tmp_path / "marker-word.zip", {"conversations.json": [conversation]}
    )

    assert provider.detect(str(archive)) == pytest.approx(0.9)
    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-00000000f001"
    ]
    assert "user: current_node" in records[0].gist


def test_parse_rezipped_layout_yields_same_records(tmp_path):
    provider = ClaudeProvider()
    raw = build_claude_zip(tmp_path / "raw.zip")
    wrapped = build_claude_zip(tmp_path / "wrapped.zip", wrap="claude-export-data")

    raw_records = records_of(provider, str(raw))
    wrapped_records = records_of(provider, str(wrapped))
    assert [record.conversation_id for record in wrapped_records] == [
        record.conversation_id for record in raw_records
    ]
    assert wrapped_records[0].gist == raw_records[0].gist
    assert wrapped_records[5].gist == raw_records[5].gist
    for record in wrapped_records:
        assert record.provenance["export_sha"] == export_sha(str(wrapped))
        assert "example.invalid" not in record.gist
        assert "example.invalid" not in record.title


def test_parse_chat_conversations_alias_zip(tmp_path):
    provider = ClaudeProvider()
    alias = build_zip(
        tmp_path / "alias.zip", {"chat_conversations.json": conversations()}
    )
    records = records_of(provider, str(alias))
    assert [record.conversation_id for record in records] == CONVERSATION_IDS
    assert all(record.source == "claude" for record in records)


def test_parse_directory_layout():
    provider = ClaudeProvider()
    records = records_of(provider, str(CLAUDE_EDGE_DIR))
    assert [record.conversation_id for record in records] == ALL_RECORD_IDS


def test_directory_export_sha_is_deterministic_and_content_sensitive(tmp_path):
    provider = ClaudeProvider()
    export_dir = tmp_path / "export"
    export_dir.mkdir()
    (export_dir / "conversations.json").write_bytes(
        (CLAUDE_EDGE_DIR / "conversations.json").read_bytes()
    )
    (export_dir / "projects.json").write_bytes(
        (CLAUDE_EDGE_DIR / "projects.json").read_bytes()
    )

    first = records_of(provider, str(export_dir))
    second = records_of(provider, str(export_dir))
    assert first == second
    assert first[0].provenance["export_sha"] == second[0].provenance["export_sha"]

    mutated = json.loads((CLAUDE_EDGE_DIR / "conversations.json").read_text(encoding="utf-8"))
    mutated[0]["name"] = "Synthetic mutated name placeholder"
    (export_dir / "conversations.json").write_text(json.dumps(mutated), encoding="utf-8")
    third = records_of(provider, str(export_dir))
    assert third[0].provenance["export_sha"] != first[0].provenance["export_sha"]


def test_determinism_same_zip_parsed_twice(tmp_path):
    provider = ClaudeProvider()
    archive = build_claude_zip(tmp_path / "determinism.zip")

    first = records_of(provider, str(archive))
    second = records_of(provider, str(archive))
    assert first == second
    assert len(first) == len(ALL_RECORD_IDS)
    assert first[0].provenance["export_sha"] == export_sha(str(archive))


def test_parse_raises_valueerror_for_unmatched_paths(tmp_path):
    provider = ClaudeProvider()

    projects_only = build_zip(tmp_path / "projects-only.zip", {"projects.json": projects()})
    assert provider.detect(str(projects_only)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(projects_only))

    chatgpt_zip = build_zip(
        tmp_path / "chatgpt.zip",
        {"conversations.json": load_fixture(CHATGPT_2024_FIXTURE)},
    )
    assert provider.detect(str(chatgpt_zip)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(chatgpt_zip))

    assert provider.detect(str(tmp_path / "missing.zip")) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(tmp_path / "missing.zip"))

    empty_dir = tmp_path / "empty-dir"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(empty_dir))

    garbage = tmp_path / "garbage.zip"
    garbage.write_bytes(b"not a zip at all")
    assert provider.detect(str(garbage)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(garbage))

    chatgpt_dir = tmp_path / "chatgpt-dir"
    chatgpt_dir.mkdir()
    (chatgpt_dir / "conversations.json").write_bytes(CHATGPT_2024_FIXTURE.read_bytes())
    assert provider.detect(str(chatgpt_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(chatgpt_dir))


def test_degenerate_conversation_shapes_are_tolerated(tmp_path):
    provider = ClaudeProvider()
    payload = [
        None,
        "junk",
        {"name": "Synthetic no-uuid conversation", "chat_messages": []},
        {
            "uuid": "00000000-0000-4000-8000-00000000e001",
            "name": "Synthetic degenerate messages conversation",
            "created_at": "2025-07-01T00:00:00Z",
            "chat_messages": [
                None,
                {
                    "sender": "human",
                    "text": "Synthetic no-uuid message placeholder.",
                    "content": [
                        {"type": "text", "text": "Synthetic no-uuid message placeholder."}
                    ],
                },
                {
                    "uuid": "00000000-0000-4000-8000-00000000e002",
                    "sender": "",
                    "text": "Synthetic empty-sender message placeholder.",
                },
                {
                    "uuid": "00000000-0000-4000-8000-00000000e003",
                    "sender": "assistant",
                    "text": "Synthetic tool-only answer placeholder.",
                    "content": [
                        {"type": "tool_use", "name": "placeholder_tool", "input": {}}
                    ],
                },
            ],
        },
        {
            "uuid": "00000000-0000-4000-8000-00000000e004",
            "name": "Synthetic naive timestamp conversation",
            "created_at": "2025-08-01T12:00:00",
            "chat_messages": [],
        },
        {
            "uuid": "00000000-0000-4000-8000-00000000e005",
            "name": "Synthetic non-list messages conversation",
            "chat_messages": {"not": "a list"},
        },
    ]
    archive = build_zip(tmp_path / "degenerate.zip", {"conversations.json": payload})

    records = records_of(provider, str(archive))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-00000000e001",
        "00000000-0000-4000-8000-00000000e004",
        "00000000-0000-4000-8000-00000000e005",
    ]

    degenerate = records[0]
    assert dict(degenerate.msg_counts) == {"human": 1, "assistant": 1}
    assert "user: Synthetic no-uuid message placeholder." in degenerate.gist
    assert "Synthetic empty-sender message placeholder." not in degenerate.gist
    assert "Synthetic tool-only answer placeholder." not in degenerate.gist

    naive = records[1]
    assert naive.created == datetime(2025, 8, 1, 12, 0)
    assert naive.created.tzinfo is None

    non_list = records[2]
    assert dict(non_list.msg_counts) == {}
    assert non_list.gist == "Synthetic non-list messages conversation"


def test_invalid_timestamps_are_ignored(tmp_path):
    provider = ClaudeProvider()
    conversation = dict(conversations()[0])
    conversation["created_at"] = "not-a-date"
    conversation["updated_at"] = 17
    archive = build_zip(tmp_path / "invalid-times.zip", {"conversations.json": [conversation]})

    records = records_of(provider, str(archive))
    assert len(records) == 1
    assert records[0].created is None
    assert records[0].updated is None
    assert records[0].confidence == pytest.approx(0.5)


def test_parse_directory_variants(tmp_path):
    provider = ClaudeProvider()

    conversations_only_dir = tmp_path / "convs-only"
    conversations_only_dir.mkdir()
    (conversations_only_dir / "conversations.json").write_bytes(
        (CLAUDE_EDGE_DIR / "conversations.json").read_bytes()
    )
    assert provider.detect(str(conversations_only_dir)) == pytest.approx(0.9)
    records = records_of(provider, str(conversations_only_dir))
    assert [record.conversation_id for record in records] == CONVERSATION_IDS

    broken_anchor = tmp_path / "broken-anchor"
    broken_anchor.mkdir()
    (broken_anchor / "conversations.json").symlink_to(
        broken_anchor / "missing-target.json"
    )
    assert provider.detect(str(broken_anchor)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(broken_anchor))


def test_malformed_projects_payload_is_tolerated(tmp_path):
    provider = ClaudeProvider()
    dict_payload = build_zip(
        tmp_path / "dict-payloads.zip",
        {"conversations.json": {"not": "a list"}, "projects.json": {"not": "a list"}},
    )
    assert provider.detect(str(dict_payload)) == pytest.approx(1.0)
    assert records_of(provider, str(dict_payload)) == []

    malformed = build_zip(
        tmp_path / "malformed-projects.zip",
        {
            "conversations.json": [],
            "projects.json": [
                None,
                "junk",
                {"name": "Synthetic no-uuid project", "docs": "not-a-list"},
                {
                    "uuid": "00000000-0000-4000-8000-00000000e100",
                    "name": "Synthetic docs-not-list project",
                    "docs": "not-a-list",
                },
                {
                    "uuid": "00000000-0000-4000-8000-00000000e101",
                    "name": "Synthetic malformed docs project",
                    "docs": [
                        None,
                        "junk",
                        {"content": "Synthetic orphan doc content placeholder."},
                        {"filename": "synthetic-blank-doc.md", "content": ""},
                    ],
                },
            ],
        },
    )
    records = records_of(provider, str(malformed))
    assert [record.conversation_id for record in records] == [
        "00000000-0000-4000-8000-00000000e100",
        "00000000-0000-4000-8000-00000000e101",
        "00000000-0000-4000-8000-00000000e101:2",
        "00000000-0000-4000-8000-00000000e101:3",
    ]
    assert records[0].title == "Synthetic docs-not-list project"
    assert records[0].gist == "Synthetic docs-not-list project"
    assert records[1].title == "Synthetic malformed docs project"
    assert records[1].gist == "Synthetic malformed docs project"
    assert records[2].gist == "(untitled)\nuser: Synthetic orphan doc content placeholder."
    assert records[3].gist == "synthetic-blank-doc.md"


def test_zip_streaming_never_reads_media_entries(tmp_path, monkeypatch):
    provider = ClaudeProvider()
    media_blob = os.urandom(8 * 1024 * 1024)
    archive = build_zip(
        tmp_path / "media-heavy.zip",
        {
            "files/placeholder-media.bin": media_blob,
            "conversations.json": conversations(),
            "projects.json": projects(),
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
    monkeypatch.setattr(claude_module, "export_sha", lambda path: "f" * 128)

    records = records_of(provider, str(archive))
    assert len(records) == len(ALL_RECORD_IDS)
    assert stats["bytes"] < 1_000_000
    assert stats["bytes"] < archive_size
    assert stats["max_read"] <= 1_048_576
