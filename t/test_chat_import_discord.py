"""Tests for the Discord provider: DiscordChatExporter CSV pages + JSON exports.

Covers detection of per-channel CSV partitions (including the real
``[part N]`` partition naming), JSON per-channel root objects and merged
monolith arrays, deterministic multi-page merging, speaker-attributed gists
("You:" vs "<handle>:"), the third-party opt-in invariant (default emits
nothing; third parties enter only via explicit allow lists), noise
filtering, msg_counts census, export_sha determinism, and undated damping.
"""

from __future__ import annotations

import builtins
import json
import shutil
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any, Dict, List

import pytest

from zara.chat_import import ChatProvider, ChatRecord, export_sha
from zara.chat_import.providers.discord import DiscordProvider

FIXTURES_DIR = Path(__file__).parent / "fixtures" / "chat_import"
DISCORD_EDGE_DIR = FIXTURES_DIR / "discord_edge"

GENERAL_CSV = DISCORD_EDGE_DIR / "synthetic-general.csv"
GENERAL_PART2_CSV = DISCORD_EDGE_DIR / "synthetic-general [part 2].csv"
UNDATED_DM_CSV = DISCORD_EDGE_DIR / "synthetic-dm 000000000000000010 [2024-02-01 - 2024-02-28].csv"
CHANNEL_JSON = DISCORD_EDGE_DIR / "synthetic-channel.json"
MONOLITH_JSON = DISCORD_EDGE_DIR / "synthetic-monolith.json"

CSV_HEADER = "AuthorID,Author,Date,Content,Attachments,Reactions"

UTC = timezone.utc

OWN_ID = "000000000000000001"
FRIEND_ID = "000000000000000002"
STRANGER_ID = "000000000000000003"
PARTNER_ID = "000000000000000004"


def owned_provider(**overrides) -> DiscordProvider:
    kwargs: Dict[str, Any] = {"own_author_ids": [OWN_ID]}
    kwargs.update(overrides)
    return DiscordProvider(**kwargs)


def build_csv(path: Path, rows: List[List[str]]) -> Path:
    lines = [CSV_HEADER]
    for row in rows:
        lines.append(",".join(f'"{cell}"' for cell in row))
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return path


def json_channel(
    channel_id: str,
    messages: List[Dict[str, Any]],
    channel_name: str = "synthetic-runtime-channel",
    guild_id: str = "000000000000000900",
    guild_name: str = "Synthetic Runtime Guild",
) -> Dict[str, Any]:
    return {
        "guild": {"id": guild_id, "name": guild_name, "iconUrl": None},
        "channel": {
            "id": channel_id,
            "type": "TextChannel",
            "categoryId": None,
            "category": None,
            "name": channel_name,
            "topic": None,
        },
        "dateRange": {"after": None, "before": None},
        "exportedAt": "2026-12-10T10:00:00.0000000+00:00",
        "messageCount": len(messages),
        "messages": messages,
    }


def json_message(
    author_id: str,
    content: str,
    timestamp: Any = "2025-04-01T12:00:00.0000000+00:00",
    nickname: str = "SyntheticRuntime",
    attachments: Any = None,
) -> Dict[str, Any]:
    return {
        "id": f"000000000000000{len(content) % 100:03d}{author_id[-3:]}",
        "type": "Default",
        "timestamp": timestamp,
        "timestampEdited": None,
        "isPinned": False,
        "content": content,
        "author": {
            "id": author_id,
            "name": f"user{author_id[-2:]}",
            "discriminator": "0000",
            "nickname": nickname,
            "color": None,
            "isBot": False,
            "roles": [],
            "avatarUrl": None,
        },
        "attachments": attachments if attachments is not None else [],
        "embeds": [],
        "stickers": [],
        "reactions": [],
        "mentions": [],
    }


def records_of(provider: DiscordProvider, path: str) -> List[ChatRecord]:
    return list(provider.parse(path))


def by_id(records: List[ChatRecord], conversation_id: str) -> ChatRecord:
    return next(
        record for record in records if record.conversation_id == conversation_id
    )


def test_provider_satisfies_frozen_seam():
    provider = DiscordProvider()
    assert isinstance(provider, ChatProvider)
    assert provider.provider_id == "discord"
    assert provider.export_format_version == "csv+json"
    configured = DiscordProvider(own_author_ids=[OWN_ID])
    assert isinstance(configured, ChatProvider)


def test_detect_csv_pages_directory_scores_full_confidence(tmp_path):
    provider = DiscordProvider()
    export_dir = tmp_path / "csv-export"
    export_dir.mkdir()
    shutil.copy(GENERAL_CSV, export_dir / "synthetic-general.csv")
    shutil.copy(GENERAL_PART2_CSV, export_dir / "synthetic-general [part 2].csv")

    assert provider.detect(str(export_dir)) == pytest.approx(1.0)


def test_detect_single_files(tmp_path):
    provider = DiscordProvider()

    assert provider.detect(str(GENERAL_CSV)) == pytest.approx(1.0)
    assert provider.detect(str(CHANNEL_JSON)) == pytest.approx(0.9)
    assert provider.detect(str(MONOLITH_JSON)) == pytest.approx(0.9)


def test_detect_rejects_other_shapes(tmp_path):
    provider = DiscordProvider()

    chatgpt_like = tmp_path / "conversations.json"
    chatgpt_like.write_text(
        json.dumps(
            [
                {
                    "title": "Synthetic chatgpt conversation",
                    "conversation_id": "00000000-0000-4000-8000-000000000001",
                    "mapping": {"node": {"id": "node", "message": None, "parent": None}},
                    "current_node": "node",
                }
            ]
        ),
        encoding="utf-8",
    )
    assert provider.detect(str(chatgpt_like)) == 0.0

    claude_like = tmp_path / "claude-export.json"
    claude_like.write_text(
        json.dumps({"conversations": [{"uuid": "x", "name": "Synthetic"}]}),
        encoding="utf-8",
    )
    assert provider.detect(str(claude_like)) == 0.0

    unrelated_csv = tmp_path / "unrelated.csv"
    unrelated_csv.write_text("name,amount\nSynthetic,42\n", encoding="utf-8")
    assert provider.detect(str(unrelated_csv)) == 0.0

    binary_csv = tmp_path / "binary.csv"
    binary_csv.write_bytes(bytes(range(256)))
    assert provider.detect(str(binary_csv)) == 0.0

    text_file = tmp_path / "notes.txt"
    text_file.write_text("Synthetic plain text", encoding="utf-8")
    assert provider.detect(str(text_file)) == 0.0

    fake_zip = tmp_path / "archive.zip"
    fake_zip.write_bytes(b"PK\x03\x04 synthetic non-zip bytes")
    assert provider.detect(str(fake_zip)) == 0.0

    garbage_json = tmp_path / "garbage.json"
    garbage_json.write_bytes(bytes(range(256)) * 64)
    assert provider.detect(str(garbage_json)) == 0.0

    empty_dir = tmp_path / "empty-dir"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0

    assert provider.detect(str(tmp_path / "missing.json")) == 0.0


def test_detect_directory_skips_unrelated_files_and_scores_json_only(tmp_path):
    provider = DiscordProvider()

    json_only = tmp_path / "json-only"
    json_only.mkdir()
    shutil.copy(CHANNEL_JSON, json_only / "synthetic-channel.json")
    shutil.copy(MONOLITH_JSON, json_only / "synthetic-monolith.json")
    (json_only / "notes.txt").write_text("Synthetic unrelated text", encoding="utf-8")
    assert provider.detect(str(json_only)) == pytest.approx(0.9)

    mixed = tmp_path / "mixed"
    mixed.mkdir()
    (mixed / "a.json").write_text(json.dumps(json_channel("000000000000000600", [])), encoding="utf-8")
    (mixed / "b.json").write_text(json.dumps(json_channel("000000000000000610", [])), encoding="utf-8")
    (mixed / "notes.txt").write_text("Synthetic unrelated text", encoding="utf-8")
    build_csv(mixed / "c.csv", [[OWN_ID, "SyntheticOwner#0001", "", "Synthetic row placeholder.", "", ""]])
    assert provider.detect(str(mixed)) == pytest.approx(1.0)


def test_detect_reads_bounded_prefix_only(tmp_path, monkeypatch):
    provider = DiscordProvider()
    big_json = tmp_path / "big.json"
    payload = json.dumps(json_channel("000000000000000900", [])) + " " * 200_000
    big_json.write_text(payload, encoding="utf-8")
    big_csv = tmp_path / "big.csv"
    build_csv(
        big_csv,
        [["000000000000000001", "SyntheticOwner#0001", "", "x" * 200_000, "", ""]],
    )

    stats = {"bytes": 0}
    real_open = builtins.open

    def counting_open(file, mode="r", *args, **kwargs):
        handle = real_open(file, mode, *args, **kwargs)

        class Counting:
            def __init__(self, inner):
                self._inner = inner

            def read(self, size=-1):
                chunk = self._inner.read(size)
                stats["bytes"] += len(chunk)
                return chunk

            def readline(self):
                chunk = self._inner.readline()
                stats["bytes"] += len(chunk)
                return chunk

            def __enter__(self):
                self._inner.__enter__()
                return self

            def __exit__(self, *exc_info):
                return self._inner.__exit__(*exc_info)

        return Counting(handle)

    monkeypatch.setattr(builtins, "open", counting_open)
    assert provider.detect(str(big_json)) == pytest.approx(0.9)
    assert provider.detect(str(big_csv)) == pytest.approx(1.0)
    assert stats["bytes"] < 100_000


def test_parse_fixture_directory_yields_all_channels_sorted():
    provider = owned_provider()
    records = records_of(provider, str(DISCORD_EDGE_DIR))

    assert [record.conversation_id for record in records] == [
        "000000000000000010",
        "000000000000000200",
        "000000000000000250",
        "000000000000000260",
        "synthetic-general",
    ]
    for record in records:
        assert record.source == "discord"
        assert record.memory_scope == "social"
        assert record.model_era is None
        assert record.is_do_not_remember is False
        assert record.provenance["export_sha"]
        assert record.provenance["channel_id"] == record.conversation_id


def test_parse_csv_pages_merge_into_one_channel_record():
    provider = owned_provider()
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    general = by_id(records, "synthetic-general")

    assert general.title == "#synthetic-general"
    assert general.created == datetime(2024, 1, 15, 12, 30, 45, 123456, tzinfo=UTC)
    assert general.updated == datetime(2024, 1, 15, 13, 0, 0, tzinfo=UTC)
    assert general.effective_time == general.created
    assert general.confidence == 1.0
    assert "You: Synthetic opening question about the placeholder wake word." in general.gist
    assert "You: Synthetic follow-up confirming the placeholder works." in general.gist


def test_parse_csv_page_ordering_is_timestamp_driven(tmp_path):
    provider = owned_provider()
    export_dir = tmp_path / "out-of-order"
    export_dir.mkdir()
    build_csv(
        export_dir / "reversed-channel.csv",
        [
            [OWN_ID, "SyntheticOwner#0001", "2024-05-02T10:00:00.0000000+00:00", "Synthetic newer message placeholder.", "", ""],
            [OWN_ID, "SyntheticOwner#0001", "2024-05-01T10:00:00.0000000+00:00", "Synthetic older message placeholder.", "", ""],
        ],
    )
    build_csv(
        export_dir / "reversed-channel [part 2].csv",
        [
            [OWN_ID, "SyntheticOwner#0001", "2024-05-03T10:00:00.0000000+00:00", "Synthetic newest message placeholder.", "", ""],
        ],
    )

    record = records_of(provider, str(export_dir))[0]
    assert record.created == datetime(2024, 5, 1, 10, 0, tzinfo=UTC)
    assert record.updated == datetime(2024, 5, 3, 10, 0, tzinfo=UTC)
    gist_order = [
        line.split(": ", 1)[1]
        for line in record.gist.split("\n")
        if line.startswith("You: ")
    ]
    assert gist_order == [
        "Synthetic older message placeholder.",
        "Synthetic newer message placeholder.",
        "Synthetic newest message placeholder.",
    ]


def test_parse_json_channel_record_shape():
    provider = owned_provider()
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    channel = by_id(records, "000000000000000200")

    assert channel.title == "Synthetic Guild — #synthetic-json-channel"
    assert channel.provenance["guild_id"] == "000000000000000100"
    plus_one = timezone(timedelta(hours=1))
    assert channel.created == datetime(2025, 3, 1, 10, 0, 0, tzinfo=plus_one)
    assert channel.updated == datetime(2025, 3, 1, 10, 0, 0, tzinfo=plus_one)
    assert channel.confidence == 1.0
    assert channel.gist.startswith("Synthetic Guild — #synthetic-json-channel\n")
    assert "You: Synthetic json opening message placeholder." in channel.gist


def test_parse_json_monolith_yields_grouped_channels():
    provider = owned_provider()
    records = records_of(provider, str(MONOLITH_JSON))

    assert [record.conversation_id for record in records] == [
        "000000000000000250",
        "000000000000000260",
    ]
    dm = records[0]
    assert dm.title == "Direct Messages — #syntheticpartner"
    assert dm.provenance["guild_id"] == "000000000000000900"
    guild_channel = records[1]
    assert guild_channel.title == "Synthetic Guild — #synthetic-monolith-channel"
    assert guild_channel.provenance["guild_id"] == "000000000000000100"


def test_gist_speaker_attribution_separates_you_from_others():
    provider = owned_provider(allowed_author_ids=[FRIEND_ID])
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    general = by_id(records, "synthetic-general")

    assert "You: Synthetic opening question about the placeholder wake word." in general.gist
    assert "SyntheticFriend#0002: Synthetic answer describing the placeholder phrase." in general.gist
    you_index = general.gist.index("You: ")
    other_index = general.gist.index("SyntheticFriend#0002: ")
    assert you_index != other_index


def test_default_provider_emits_no_records():
    provider = DiscordProvider()

    assert records_of(provider, str(DISCORD_EDGE_DIR)) == []
    assert records_of(provider, str(MONOLITH_JSON)) == []
    assert records_of(provider, str(GENERAL_CSV)) == []


def test_unopted_third_parties_never_enter_records():
    provider = owned_provider()
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    general = by_id(records, "synthetic-general")

    assert dict(general.msg_counts) == {"You": 2}
    assert "SyntheticFriend" not in general.gist
    assert "SyntheticStranger" not in general.gist
    assert "placeholder.png" not in general.gist
    assert "cdn.example.invalid" not in general.gist


def test_global_allow_list_opts_third_party_in():
    provider = owned_provider(allowed_author_ids=[FRIEND_ID])
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    general = by_id(records, "synthetic-general")

    assert dict(general.msg_counts) == {"You": 2, "SyntheticFriend#0002": 4}
    assert "SyntheticFriend#0002: Synthetic answer describing the placeholder phrase." in general.gist
    assert "Synthetic reply, with \"quotes\" and commas, inside one cell." in general.gist
    assert "SyntheticStranger" not in general.gist


def test_per_channel_allow_list_is_channel_scoped():
    provider = owned_provider(
        allowed_author_ids_by_channel={"000000000000000010": [PARTNER_ID]}
    )
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    dm = by_id(records, "000000000000000010")
    general = by_id(records, "synthetic-general")

    assert dict(dm.msg_counts) == {"You": 1, "SyntheticPartner#0004": 1}
    assert "SyntheticPartner#0004: Synthetic undated reply placeholder." in dm.gist
    assert "SyntheticPartner" not in general.gist


def test_per_channel_opt_in_emits_third_party_only_channels(tmp_path):
    solo = json_channel(
        "000000000000000700",
        [
            json_message(PARTNER_ID, "Synthetic partner-only message placeholder.", nickname="SyntheticPartner"),
        ],
    )
    solo_path = tmp_path / "solo.json"
    solo_path.write_text(json.dumps(solo), encoding="utf-8")

    opted_in = owned_provider(
        allowed_author_ids_by_channel={"000000000000000700": [PARTNER_ID]}
    )
    records = records_of(opted_in, str(solo_path))
    assert len(records) == 1
    assert records[0].conversation_id == "000000000000000700"
    assert "SyntheticPartner: Synthetic partner-only message placeholder." in records[0].gist

    unopted = owned_provider()
    assert records_of(unopted, str(solo_path)) == []


def test_noise_messages_count_but_never_gist():
    provider = owned_provider(allowed_author_ids=[FRIEND_ID, PARTNER_ID])
    records = records_of(provider, str(DISCORD_EDGE_DIR))
    general = by_id(records, "synthetic-general")
    dm = by_id(records, "000000000000000250")

    assert "🎉🎉" not in general.gist
    assert "You:" in general.gist and "SyntheticFriend#0002:" in general.gist
    gist_friend_lines = [
        line
        for line in general.gist.split("\n")
        if line.startswith("SyntheticFriend#0002: ")
    ]
    assert gist_friend_lines == [
        "SyntheticFriend#0002: Synthetic answer describing the placeholder phrase.",
        'SyntheticFriend#0002: Synthetic reply, with "quotes" and commas, inside one cell.',
    ]
    assert dict(general.msg_counts) == {"You": 2, "SyntheticFriend#0002": 4}

    assert "placeholder-image.png" not in dm.gist
    assert "😂" not in dm.gist
    assert dict(dm.msg_counts) == {"You": 1, "SyntheticPartner": 2}
    assert "You: Synthetic dm opening message placeholder." in dm.gist


def test_msg_counts_census_reports_authors_and_messages():
    provider = owned_provider(allowed_author_ids=[FRIEND_ID])
    records = records_of(provider, str(MONOLITH_JSON))
    guild_channel = by_id(records, "000000000000000260")

    assert dict(guild_channel.msg_counts) == {"You": 1, "SyntheticFriend": 1}
    assert sum(guild_channel.msg_counts.values()) == 2


def test_export_sha_single_file_matches_streamed_digest():
    provider = owned_provider()
    record = records_of(provider, str(CHANNEL_JSON))[0]

    assert record.provenance["export_sha"] == export_sha(str(CHANNEL_JSON))


def test_export_sha_directory_is_deterministic_and_content_sensitive(tmp_path):
    provider = owned_provider()

    def build_export(root: Path) -> Path:
        export_dir = root / "export"
        export_dir.mkdir(parents=True)
        shutil.copy(GENERAL_CSV, export_dir / "synthetic-general.csv")
        shutil.copy(CHANNEL_JSON, export_dir / "synthetic-channel.json")
        return export_dir

    first_dir = build_export(tmp_path / "first")
    second_dir = build_export(tmp_path / "second")

    first = records_of(provider, str(first_dir))
    second = records_of(provider, str(second_dir))
    assert first == second
    assert first[0].provenance["export_sha"] == second[0].provenance["export_sha"]

    mutated_dir = tmp_path / "mutated" / "export"
    mutated_dir.mkdir(parents=True)
    shutil.copy(GENERAL_CSV, mutated_dir / "synthetic-general.csv")
    mutated = json.loads(CHANNEL_JSON.read_text(encoding="utf-8"))
    mutated["channel"]["name"] = "synthetic-mutated-channel"
    (mutated_dir / "synthetic-channel.json").write_text(
        json.dumps(mutated), encoding="utf-8"
    )
    third = records_of(provider, str(mutated_dir))
    assert third[0].provenance["export_sha"] != first[0].provenance["export_sha"]


def test_undated_csv_pages_are_damped_never_fabricated():
    provider = owned_provider()
    record = records_of(provider, str(UNDATED_DM_CSV))[0]

    assert record.conversation_id == "000000000000000010"
    assert record.created is None
    assert record.updated is None
    assert record.effective_time is None
    assert record.confidence == pytest.approx(0.5)


def test_undated_json_messages_are_damped(tmp_path):
    undated = json_channel(
        "000000000000000800",
        [
            json_message(OWN_ID, "Synthetic timestampless message placeholder.", timestamp=None),
        ],
    )
    path = tmp_path / "undated.json"
    path.write_text(json.dumps(undated), encoding="utf-8")

    record = records_of(owned_provider(), str(path))[0]
    assert record.created is None
    assert record.updated is None
    assert record.effective_time is None
    assert record.confidence == pytest.approx(0.5)


def test_partially_dated_pages_anchor_confidence(tmp_path):
    partial_csv = tmp_path / "partial.csv"
    build_csv(
        partial_csv,
        [
            [OWN_ID, "SyntheticOwner#0001", "", "Synthetic undated opening placeholder.", "", ""],
            [OWN_ID, "SyntheticOwner#0001", "not-a-timestamp", "Synthetic corrupt timestamp placeholder.", "", ""],
            [OWN_ID, "SyntheticOwner#0001", "2024-06-01T08:00:00.0000000+02:00", "Synthetic dated reply placeholder.", "", ""],
        ],
    )

    record = records_of(owned_provider(), str(partial_csv))[0]
    plus_two = timezone(timedelta(hours=2))
    assert record.created == datetime(2024, 6, 1, 8, 0, tzinfo=plus_two)
    assert record.updated == record.created
    assert record.confidence == 1.0
    assert "Synthetic corrupt timestamp placeholder." in record.gist


def test_naive_timestamps_are_treated_as_undated(tmp_path):
    naive = json_channel(
        "000000000000000810",
        [
            json_message(OWN_ID, "Synthetic naive timestamp placeholder.", timestamp="2025-04-01T12:00:00"),
        ],
    )
    path = tmp_path / "naive.json"
    path.write_text(json.dumps(naive), encoding="utf-8")

    record = records_of(owned_provider(), str(path))[0]
    assert record.created is None
    assert record.confidence == pytest.approx(0.5)


def test_malformed_rows_and_blank_authors_are_tolerated(tmp_path):
    sparse_csv = tmp_path / "sparse.csv"
    sparse_csv.write_text(
        "\n".join(
            [
                CSV_HEADER,
                "",
                f'"{OWN_ID}","SyntheticOwner#0001","2024-06-01T08:00:00.0000000+00:00","Synthetic sparse row placeholder."',
                '""',
                f'"000000000000000005","","2024-06-01T09:00:00.0000000+00:00","Synthetic id-only author placeholder.","",""',
                '"","","2024-06-01T10:00:00.0000000+00:00","Synthetic ghost row placeholder.","",""',
            ]
        )
        + "\n",
        encoding="utf-8",
    )

    provider = owned_provider(allowed_author_ids=["000000000000000005"])
    records = records_of(provider, str(sparse_csv))
    assert len(records) == 1
    record = records[0]
    assert "You: Synthetic sparse row placeholder." in record.gist
    assert "000000000000000005: Synthetic id-only author placeholder." in record.gist
    assert "Synthetic ghost row placeholder." not in record.gist
    assert dict(record.msg_counts) == {"You": 1, "000000000000000005": 1}


def test_degenerate_json_entries_are_tolerated(tmp_path):
    degenerate = [
        None,
        {"channel": {"id": "000000000000000900"}, "messages": "not-a-list"},
        {
            "guild": {"name": "NoId Guild"},
            "channel": {
                "id": "000000000000000901",
                "type": "TextChannel",
                "categoryId": None,
                "category": None,
                "name": "synthetic-noguild-id",
                "topic": None,
            },
            "messages": [
                json_message(OWN_ID, "Synthetic guildless message placeholder."),
            ],
        },
        {
            "channel": {"name": "no-id-channel"},
            "messages": [
                json_message(OWN_ID, "Synthetic idless channel placeholder."),
            ],
        },
        json_channel(
            "000000000000000902",
            [
                None,
                "junk",
                {"content": "Synthetic authorless placeholder."},
                {"author": {}, "content": "Synthetic empty author placeholder."},
                json_message(OWN_ID, "Synthetic surviving message placeholder."),
            ],
            channel_name="",
        ),
    ]
    path = tmp_path / "degenerate.json"
    path.write_text(json.dumps(degenerate), encoding="utf-8")

    records = records_of(owned_provider(), str(path))
    assert [record.conversation_id for record in records] == [
        "000000000000000901",
        "000000000000000902",
    ]

    guildless = records[0]
    assert guildless.title == "NoId Guild — #synthetic-noguild-id"
    assert "guild_id" not in guildless.provenance
    assert "You: Synthetic guildless message placeholder." in guildless.gist

    nameless = records[1]
    assert nameless.title == "Synthetic Runtime Guild — #000000000000000902"
    assert "Synthetic surviving message placeholder." in nameless.gist
    assert "Synthetic authorless placeholder." not in nameless.gist
    assert dict(nameless.msg_counts) == {"You": 1}


def test_corrupt_json_files_in_a_directory_are_skipped(tmp_path):
    export_dir = tmp_path / "mixed"
    export_dir.mkdir()
    shutil.copy(GENERAL_CSV, export_dir / "synthetic-general.csv")
    corrupt = export_dir / "corrupt.json"
    corrupt.write_text("{not valid json", encoding="utf-8")
    wrong_header = export_dir / "wrong-header.csv"
    wrong_header.write_text("a,b,c\n1,2,3\n", encoding="utf-8")
    (export_dir / "notes.txt").write_text("Synthetic unrelated text", encoding="utf-8")

    records = records_of(owned_provider(), str(export_dir))
    assert [record.conversation_id for record in records] == ["synthetic-general"]


def test_cross_format_pages_merge_into_one_channel_record(tmp_path):
    export_dir = tmp_path / "cross-format"
    export_dir.mkdir()
    json_page = json_channel(
        "000000000000000310",
        [json_message(OWN_ID, "Synthetic json page message placeholder.")],
        channel_name="synthetic-merged-channel",
        guild_id="000000000000000400",
        guild_name="Synthetic Merged Guild",
    )
    (export_dir / "aaa.json").write_text(json.dumps(json_page), encoding="utf-8")
    build_csv(
        export_dir / "zzz 000000000000000310 [2025-04-01 - 2025-04-30].csv",
        [
            [OWN_ID, "SyntheticOwner#0001", "2025-04-02T08:00:00.0000000+00:00", "Synthetic csv page message placeholder.", "", ""],
        ],
    )

    record = records_of(owned_provider(), str(export_dir))[0]
    assert record.conversation_id == "000000000000000310"
    assert record.title == "Synthetic Merged Guild — #synthetic-merged-channel"
    assert record.provenance["guild_id"] == "000000000000000400"
    assert "You: Synthetic json page message placeholder." in record.gist
    assert "You: Synthetic csv page message placeholder." in record.gist
    assert dict(record.msg_counts) == {"You": 2}
    assert record.created == datetime(2025, 4, 1, 12, 0, tzinfo=UTC)
    assert record.updated == datetime(2025, 4, 2, 8, 0, tzinfo=UTC)
    export_dir = tmp_path / "mixed"
    export_dir.mkdir()
    shutil.copy(GENERAL_CSV, export_dir / "synthetic-general.csv")
    corrupt = export_dir / "corrupt.json"
    corrupt.write_text("{not valid json", encoding="utf-8")

    records = records_of(owned_provider(), str(export_dir))
    assert [record.conversation_id for record in records] == ["synthetic-general"]


def test_mixed_directory_merges_csv_and_json_sources():
    provider = owned_provider()
    records = records_of(provider, str(DISCORD_EDGE_DIR))

    csv_keys = {"synthetic-general", "000000000000000010"}
    json_keys = {"000000000000000200", "000000000000000250", "000000000000000260"}
    keys = {record.conversation_id for record in records}
    assert csv_keys <= keys
    assert json_keys <= keys


def test_parse_raises_valueerror_for_non_discord_paths(tmp_path):
    provider = DiscordProvider()

    empty_dir = tmp_path / "empty"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(empty_dir))

    with pytest.raises(ValueError):
        records_of(provider, str(tmp_path / "missing.csv"))

    unrelated_json = tmp_path / "unrelated.json"
    unrelated_json.write_text(json.dumps({"unrelated": True}), encoding="utf-8")
    assert provider.detect(str(unrelated_json)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(unrelated_json))

    wrong_header = tmp_path / "wrong.csv"
    wrong_header.write_text("a,b,c\n1,2,3\n", encoding="utf-8")
    assert provider.detect(str(wrong_header)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(wrong_header))

    binary_csv = tmp_path / "binary.csv"
    binary_csv.write_bytes(bytes(range(256)))
    with pytest.raises(ValueError):
        records_of(provider, str(binary_csv))

    corrupt_json = tmp_path / "corrupt.json"
    corrupt_json.write_text("{not valid json", encoding="utf-8")
    with pytest.raises(ValueError):
        records_of(provider, str(corrupt_json))

    text_file = tmp_path / "notes.txt"
    text_file.write_text("Synthetic plain text", encoding="utf-8")
    assert provider.detect(str(text_file)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(text_file))


def test_repeated_parses_are_deterministic():
    provider = owned_provider()
    first = records_of(provider, str(DISCORD_EDGE_DIR))
    second = records_of(provider, str(DISCORD_EDGE_DIR))

    assert first == second
