"""Tests for the opencode provider: local opencode session DBs, read-only.

Covers detection of the SQLite fingerprint (db path, data directory,
channel-named DBs, foreign SQLite, truncated files, chatgpt/claude
zips), immutable-snapshot read safety (no WAL/SHM sidecars, writes
rejected, bytes untouched, works in a read-only directory), session
records (title/directory/model/time window/gist/census/record_kind),
subagent parent collapse, sub-minute exclusion with opt-in, undated
damping, legacy-generation parsing, mixed-generation selection, and
determinism.
"""

from __future__ import annotations

import hashlib
import json
import os
import sqlite3
import zipfile
from datetime import datetime, timezone
from pathlib import Path

import pytest

from zara.chat_import import ChatProvider, ChatRecord, export_sha
from zara.chat_import.providers import opencode as opencode_module
from zara.chat_import.providers.opencode import OpenCodeProvider, open_snapshot

UTC = timezone.utc

T0_MS = 1_700_000_000_000
T0 = datetime(2023, 11, 14, 22, 13, 20, tzinfo=UTC)

V2_SCHEMA = """
CREATE TABLE session_v2 (
  id TEXT PRIMARY KEY,
  project_id TEXT NOT NULL,
  workspace_id TEXT,
  parent_id TEXT,
  fork_session_id TEXT,
  fork_boundary TEXT,
  slug TEXT NOT NULL,
  directory TEXT NOT NULL,
  path TEXT,
  title TEXT,
  version TEXT NOT NULL,
  share_url TEXT,
  summary_additions INTEGER,
  summary_deletions INTEGER,
  summary_files INTEGER,
  summary_diffs TEXT,
  metadata TEXT,
  cost REAL NOT NULL DEFAULT 0,
  tokens_input INTEGER NOT NULL DEFAULT 0,
  tokens_output INTEGER NOT NULL DEFAULT 0,
  tokens_reasoning INTEGER NOT NULL DEFAULT 0,
  tokens_cache_read INTEGER NOT NULL DEFAULT 0,
  tokens_cache_write INTEGER NOT NULL DEFAULT 0,
  revert TEXT,
  permission TEXT,
  agent TEXT,
  model TEXT,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  time_busy INTEGER,
  time_idle INTEGER,
  time_viewed INTEGER,
  idle_outcome TEXT,
  time_compacting INTEGER,
  time_archived INTEGER,
  time_suspended INTEGER,
  resume_attempts INTEGER NOT NULL DEFAULT 0
);
CREATE TABLE session_message (
  id TEXT PRIMARY KEY,
  session_id TEXT NOT NULL,
  type TEXT NOT NULL,
  seq INTEGER NOT NULL,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  data TEXT NOT NULL
);
CREATE TABLE session_part (
  message_id TEXT NOT NULL,
  session_id TEXT NOT NULL,
  ordinal INTEGER NOT NULL,
  type TEXT NOT NULL,
  call_id TEXT,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  data TEXT NOT NULL,
  PRIMARY KEY (message_id, ordinal)
);
"""

LEGACY_SCHEMA = """
CREATE TABLE session (
  id TEXT PRIMARY KEY,
  project_id TEXT,
  parent_id TEXT,
  slug TEXT,
  directory TEXT,
  title TEXT,
  version TEXT,
  share_url TEXT,
  summary_additions INTEGER,
  summary_deletions INTEGER,
  summary_files INTEGER,
  summary_diffs TEXT,
  revert TEXT,
  permission TEXT,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  time_compacting INTEGER,
  time_archived INTEGER,
  workspace_id TEXT,
  path TEXT,
  agent TEXT,
  model TEXT,
  cost REAL,
  tokens_input INTEGER,
  tokens_output INTEGER,
  tokens_reasoning INTEGER,
  tokens_cache_read INTEGER,
  tokens_cache_write INTEGER,
  metadata TEXT
);
CREATE TABLE message (
  id TEXT PRIMARY KEY,
  session_id TEXT,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  data TEXT NOT NULL
);
CREATE TABLE part (
  id TEXT PRIMARY KEY,
  message_id TEXT,
  session_id TEXT,
  time_created INTEGER NOT NULL,
  time_updated INTEGER NOT NULL,
  data TEXT NOT NULL
);
"""

DEFAULT_DIRECTORY = "/tmp/synthetic/project-a"
DEFAULT_MODEL = "synthetic/claude-opus-4"


def _open(path: Path) -> sqlite3.Connection:
    connection = sqlite3.connect(str(path))
    return connection


def add_v2_session(
    connection: sqlite3.Connection,
    session_id: str,
    *,
    title: str = "Synthetic session",
    directory: str = DEFAULT_DIRECTORY,
    model: str = DEFAULT_MODEL,
    parent_id: str | None = None,
    created: int = T0_MS,
    updated: int = T0_MS + 120_000,
) -> None:
    connection.execute(
        "INSERT INTO session_v2 (id, project_id, parent_id, slug, directory,"
        " title, version, model, time_created, time_updated)"
        " VALUES (?, 'proj_synthetic', ?, 'synthetic-slug', ?, ?, 'v2.4.1', ?, ?, ?)",
        (session_id, parent_id, directory, title, model, created, updated),
    )


def add_v2_message(
    connection: sqlite3.Connection,
    message_id: str,
    session_id: str,
    message_type: str,
    seq: int,
    data: object,
    created: int = T0_MS,
) -> None:
    connection.execute(
        "INSERT INTO session_message (id, session_id, type, seq,"
        " time_created, time_updated, data) VALUES (?, ?, ?, ?, ?, ?, ?)",
        (
            message_id,
            session_id,
            message_type,
            seq,
            created,
            created + 1_000,
            data if isinstance(data, str) else json.dumps(data),
        ),
    )


def add_v2_part(
    connection: sqlite3.Connection,
    message_id: str,
    session_id: str,
    ordinal: int,
    part_type: str,
    data: object,
    created: int = T0_MS,
) -> None:
    connection.execute(
        "INSERT INTO session_part (message_id, session_id, ordinal, type,"
        " time_created, time_updated, data) VALUES (?, ?, ?, ?, ?, ?, ?)",
        (
            message_id,
            session_id,
            ordinal,
            part_type,
            created,
            created + 1_000,
            data if isinstance(data, str) else json.dumps(data),
        ),
    )


def assistant_message(
    connection: sqlite3.Connection,
    session_id: str,
    message_id: str,
    seq: int,
    parts: list[tuple[str, object]],
) -> None:
    add_v2_message(
        connection,
        message_id,
        session_id,
        "assistant",
        seq,
        {
            "agent": "build",
            "model": DEFAULT_MODEL,
            "content": [{"type": kind} for kind, _ in parts],
            "time": {"created": T0_MS},
            "type": "assistant",
        },
    )
    for ordinal, (kind, payload) in enumerate(parts):
        add_v2_part(connection, message_id, session_id, ordinal, kind, payload)


def build_v2_db(path: Path) -> Path:
    connection = _open(path)
    connection.executescript(V2_SCHEMA)
    add_v2_session(connection, "ses_p1", title="Synthetic refactor session")
    add_v2_message(
        connection, "msg_u1", "ses_p1", "user", 1,
        {"text": "Synthetic refactor the widget loader", "type": "user"},
    )
    assistant_message(
        connection, "ses_p1", "msg_a1", 2,
        [
            ("reasoning", {"text": "Synthetic hidden reasoning", "type": "reasoning"}),
            ("text", {"text": "Synthetic done, loader refactored", "type": "text"}),
        ],
    )
    add_v2_session(
        connection, "ses_c1", title="Synthetic subagent grep",
        parent_id="ses_p1", updated=T0_MS + 30_000,
    )
    add_v2_message(
        connection, "msg_c1u", "ses_c1", "user", 1,
        {"text": "Synthetic grep usages", "type": "user"},
    )
    assistant_message(
        connection, "ses_c1", "msg_c1a", 2,
        [("text", {"text": "Synthetic grep results", "type": "text"})],
    )
    add_v2_session(
        connection, "ses_c2", title="Synthetic subagent tests",
        parent_id="ses_p1", updated=T0_MS + 90_000,
    )
    assistant_message(
        connection, "ses_c2", "msg_c2a", 1,
        [("text", {"text": "Synthetic tests pass", "type": "text"})],
    )
    add_v2_session(
        connection, "ses_long", title="Synthetic long session",
        created=T0_MS + 1_000_000, updated=T0_MS + 1_300_000,
    )
    add_v2_message(
        connection, "msg_lu", "ses_long", "user", 1,
        {"text": "", "type": "user"}, created=T0_MS + 1_000_000,
    )
    assistant_message(
        connection, "ses_long", "msg_la", 2, [], 
    )
    connection.execute(
        "UPDATE session_message SET data = ? WHERE id = 'msg_la'",
        (json.dumps({"model": DEFAULT_MODEL, "type": "assistant"}),),
    )
    add_v2_session(
        connection, "ses_short", title="Synthetic sub-minute session",
        created=T0_MS + 2_000_000, updated=T0_MS + 2_059_999,
    )
    add_v2_message(
        connection, "msg_su", "ses_short", "user", 1,
        {"text": "Synthetic quick question", "type": "user"},
        created=T0_MS + 2_000_000,
    )
    add_v2_session(
        connection, "ses_edge", title="Synthetic boundary session",
        created=T0_MS + 3_000_000, updated=T0_MS + 3_060_000,
    )
    add_v2_message(
        connection, "msg_eu", "ses_edge", "user", 1,
        {"text": "Synthetic boundary question", "type": "user"},
        created=T0_MS + 3_000_000,
    )
    add_v2_session(
        connection, "ses_orphan", title="Synthetic orphan session",
        parent_id="ses_deleted", created=T0_MS + 4_000_000,
        updated=T0_MS + 4_120_000,
    )
    add_v2_message(
        connection, "msg_ou", "ses_orphan", "user", 1,
        {"text": "Synthetic orphan question", "type": "user"},
        created=T0_MS + 4_000_000,
    )
    add_v2_session(
        connection, "ses_undated", title="Synthetic undated session",
        created=0, updated=0,
    )
    add_v2_message(
        connection, "msg_unu", "ses_undated", "user", 1,
        {"text": "Synthetic undated question", "type": "user"}, created=0,
    )
    assistant_message(
        connection, "ses_undated", "msg_una", 2,
        [("text", {"text": "Synthetic undated answer", "type": "text"})],
    )
    add_v2_session(
        connection, "ses_zero", title="Synthetic zero-length session",
        created=T0_MS + 5_000_000, updated=T0_MS + 5_000_000,
    )
    add_v2_message(
        connection, "msg_zu", "ses_zero", "user", 1,
        {"text": "Synthetic zero question", "type": "user"},
        created=T0_MS + 5_000_000,
    )
    connection.commit()
    connection.close()
    return path


def add_legacy_session(
    connection: sqlite3.Connection,
    session_id: str,
    *,
    title: str = "Synthetic legacy session",
    directory: str = DEFAULT_DIRECTORY,
    model: str = "synthetic/gpt-x",
    parent_id: str | None = None,
    created: int = T0_MS,
    updated: int = T0_MS + 120_000,
) -> None:
    connection.execute(
        "INSERT INTO session (id, project_id, parent_id, slug, directory,"
        " title, version, model, time_created, time_updated)"
        " VALUES (?, 'proj_synthetic', ?, 'synthetic-slug', ?, ?, 'v1.19.6', ?, ?, ?)",
        (session_id, parent_id, directory, title, model, created, updated),
    )


def add_legacy_message(
    connection: sqlite3.Connection,
    message_id: str,
    session_id: str,
    role: object,
    created: int = T0_MS,
) -> None:
    data = role if isinstance(role, str) else json.dumps(role)
    connection.execute(
        "INSERT INTO message (id, session_id, time_created, time_updated, data)"
        " VALUES (?, ?, ?, ?, ?)",
        (message_id, session_id, created, created + 1_000, data),
    )


def add_legacy_part(
    connection: sqlite3.Connection,
    part_id: str,
    message_id: str,
    session_id: str,
    payload: object,
    created: int = T0_MS,
) -> None:
    data = payload if isinstance(payload, str) else json.dumps(payload)
    connection.execute(
        "INSERT INTO part (id, message_id, session_id, time_created,"
        " time_updated, data) VALUES (?, ?, ?, ?, ?, ?)",
        (part_id, message_id, session_id, created, created + 1_000, data),
    )


def build_legacy_db(path: Path) -> Path:
    connection = _open(path)
    connection.executescript(LEGACY_SCHEMA)
    add_legacy_session(connection, "ses_l1")
    add_legacy_message(connection, "msg_lu1", "ses_l1", {"role": "user"})
    add_legacy_message(connection, "msg_la1", "ses_l1", {"role": "assistant"})
    add_legacy_message(connection, "msg_ljunk", "ses_l1", "not-json{")
    add_legacy_part(
        connection, "part_l1", "msg_lu1", "ses_l1",
        {"type": "text", "text": "Synthetic legacy question", "ignored": False},
    )
    add_legacy_part(
        connection, "part_l2", "msg_la1", "ses_l1",
        {"type": "text", "text": "Synthetic legacy answer"},
    )
    add_legacy_part(
        connection, "part_l3", "msg_la1", "ses_l1",
        {"type": "reasoning", "text": "Synthetic legacy thinking"},
    )
    add_legacy_part(
        connection, "part_l4", "msg_la1", "ses_l1",
        {"type": "text", "text": "Synthetic ignored answer", "ignored": True},
    )
    add_legacy_part(
        connection, "part_l5", "msg_la1", "ses_l1",
        {"type": "text", "text": "Synthetic placeholder turn", "synthetic": True},
    )
    add_legacy_part(
        connection, "part_l6", "msg_unowned", "ses_l1",
        {"type": "text", "text": "Synthetic orphan part"},
    )
    add_legacy_part(
        connection, "part_l7", "msg_lu1", "ses_l1", "not-json{",
    )
    add_legacy_part(
        connection, "part_l8", "msg_la1", "ses_l1",
        {"type": "text", "text": ""},
    )
    add_legacy_message(
        connection, "msg_lsys", "ses_l1", {"role": "system"}, created=T0_MS + 2_000,
    )
    add_legacy_part(
        connection, "part_l9", "msg_lsys", "ses_l1",
        {"type": "text", "text": "Synthetic system part"},
    )
    add_legacy_session(
        connection, "ses_lc1", title="Synthetic legacy child",
        parent_id="ses_l1", updated=T0_MS + 20_000,
    )
    add_legacy_message(
        connection, "msg_lcu", "ses_lc1", {"role": "user"}, created=T0_MS + 1_000,
    )
    connection.commit()
    connection.close()
    return path


def build_mixed_db(path: Path) -> Path:
    connection = _open(path)
    connection.executescript(LEGACY_SCHEMA)
    connection.executescript(V2_SCHEMA)
    add_legacy_session(connection, "ses_legacy_a", title="Synthetic legacy A")
    add_legacy_session(connection, "ses_legacy_b", title="Synthetic legacy B")
    add_v2_session(connection, "ses_v2", title="Synthetic v2 session")
    add_v2_message(
        connection, "msg_v2u", "ses_v2", "user", 1,
        {"text": "Synthetic v2 question", "type": "user"},
    )
    connection.commit()
    connection.close()
    return path


def build_foreign_db(path: Path) -> Path:
    connection = _open(path)
    connection.execute("CREATE TABLE kv (key TEXT PRIMARY KEY, value TEXT)")
    connection.commit()
    connection.close()
    return path


def build_truncated_db(path: Path) -> Path:
    path.write_bytes(b"SQLite format 3\x00" + b"\xde\xad\xbe\xef" * 64)
    return path


def build_chatgpt_zip(path: Path) -> Path:
    with zipfile.ZipFile(path, "w") as archive:
        payload = json.dumps(
            [{"mapping": {"node": {"parent": None}}, "current_node": "node"}]
        ).encode("utf-8")
        archive.writestr("conversations.json", payload)
    return path


def build_claude_zip(path: Path) -> Path:
    with zipfile.ZipFile(path, "w") as archive:
        payload = json.dumps(
            [{"uuid": "00000000-0000-4000-8000-00000000c001", "name": "Synthetic"}]
        ).encode("utf-8")
        archive.writestr("conversations.json", payload)
    return path


def records_of(provider: OpenCodeProvider, path: str) -> list[ChatRecord]:
    return list(provider.parse(path))


def by_id(records: list[ChatRecord], conversation_id: str) -> ChatRecord:
    return next(record for record in records if record.conversation_id == conversation_id)


def digest_of(path: Path) -> str:
    digest = hashlib.blake2b()
    digest.update(path.read_bytes())
    return digest.hexdigest()


def test_provider_satisfies_frozen_seam():
    provider = OpenCodeProvider()
    assert isinstance(provider, ChatProvider)
    assert provider.provider_id == "opencode"
    assert provider.export_format_version == "v1+v2"
    assert provider.include_sub_minute is False


def test_detect_matrix(tmp_path):
    provider = OpenCodeProvider()
    v2_db = build_v2_db(tmp_path / "opencode.db")
    assert provider.detect(str(v2_db)) == pytest.approx(1.0)

    legacy_db = build_legacy_db(tmp_path / "legacy.db")
    assert provider.detect(str(legacy_db)) == pytest.approx(0.9)

    data_dir = tmp_path / "data"
    data_dir.mkdir()
    build_v2_db(data_dir / "opencode.db")
    assert provider.detect(str(data_dir)) == pytest.approx(1.0)

    channel_dir = tmp_path / "channel"
    channel_dir.mkdir()
    build_legacy_db(channel_dir / "opencode-stable.db")
    assert provider.detect(str(channel_dir)) == pytest.approx(0.9)

    mixed_dir = tmp_path / "mixed"
    mixed_dir.mkdir()
    build_legacy_db(mixed_dir / "opencode-stable.db")
    build_v2_db(mixed_dir / "opencode.db")
    assert provider.detect(str(mixed_dir)) == pytest.approx(1.0)

    assert provider.detect(str(tmp_path / "empty-dir-after-all")) == 0.0
    assert provider.detect(str(tmp_path / "missing.db")) == 0.0
    assert provider.detect(str(tmp_path / "notes.txt")) == 0.0
    assert provider.detect(str(build_chatgpt_zip(tmp_path / "chatgpt.zip"))) == 0.0
    assert provider.detect(str(build_claude_zip(tmp_path / "claude.zip"))) == 0.0
    assert provider.detect(str(build_foreign_db(tmp_path / "foreign.db"))) == 0.0
    assert provider.detect(str(build_truncated_db(tmp_path / "truncated.db"))) == 0.0


def test_directory_detection_prefers_opencode_db(tmp_path):
    provider = OpenCodeProvider()
    data_dir = tmp_path / "data"
    data_dir.mkdir()
    build_v2_db(data_dir / "opencode.db")
    build_foreign_db(data_dir / "opencode-experimental.db")
    assert provider.detect(str(data_dir)) == pytest.approx(1.0)
    records = records_of(provider, str(data_dir))
    assert [record.conversation_id for record in records] == [
        "ses_undated",
        "ses_p1",
        "ses_long",
        "ses_edge",
        "ses_orphan",
    ]
    assert all(record.source == "opencode" for record in records)


def test_immutable_snapshot_rejects_writes(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    connection = open_snapshot(str(db))
    with pytest.raises(sqlite3.OperationalError):
        connection.execute("CREATE TABLE junk (x)")
    with pytest.raises(sqlite3.OperationalError):
        connection.execute(
            "INSERT INTO session_v2 (id, project_id, slug, directory, version,"
            " time_created, time_updated)"
            " VALUES ('x', 'p', 's', 'd', 'v', 1, 2)"
        )
    connection.close()


def test_immutable_snapshot_never_writes(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    before = sorted(os.listdir(tmp_path))
    digest_before = digest_of(db)
    provider = OpenCodeProvider()
    assert provider.detect(str(db)) == pytest.approx(1.0)
    records = records_of(provider, str(db))
    assert records
    assert sorted(os.listdir(tmp_path)) == before
    assert digest_of(db) == digest_before
    assert not (tmp_path / "opencode.db-wal").exists()
    assert not (tmp_path / "opencode.db-shm").exists()


def test_parse_works_in_readonly_directory(tmp_path):
    if os.geteuid() == 0:
        pytest.skip("permission bits do not bind for root")
    db = build_v2_db(tmp_path / "opencode.db")
    os.chmod(tmp_path, 0o555)
    try:
        provider = OpenCodeProvider()
        assert provider.detect(str(db)) == pytest.approx(1.0)
        assert records_of(provider, str(db))
    finally:
        os.chmod(tmp_path, 0o755)
    assert not (tmp_path / "opencode.db-wal").exists()
    assert not (tmp_path / "opencode.db-shm").exists()


def test_parse_session_records(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    provider = OpenCodeProvider()
    records = records_of(provider, str(db))
    ids = [record.conversation_id for record in records]
    assert ids == [
        "ses_undated",
        "ses_p1",
        "ses_long",
        "ses_edge",
        "ses_orphan",
    ]
    assert all(record.source == "opencode" for record in records)
    assert all(record.provenance["record_kind"] == "session" for record in records)

    parent = by_id(records, "ses_p1")
    assert parent.title == "Synthetic refactor session"
    assert parent.created == T0
    assert parent.updated == datetime(2023, 11, 14, 22, 15, 20, tzinfo=UTC)
    assert parent.effective_time == parent.created
    assert parent.model_era == DEFAULT_MODEL
    assert dict(parent.msg_counts) == {"user": 1, "assistant": 1}
    assert parent.confidence == 1.0
    assert parent.provenance["directory"] == DEFAULT_DIRECTORY
    assert parent.provenance["subagent_sessions"] == "2"
    assert parent.provenance["subagent_messages"] == "3"
    assert "Synthetic refactor session" in parent.gist
    assert "user: Synthetic refactor the widget loader" in parent.gist
    assert "assistant: Synthetic done, loader refactored" in parent.gist
    assert "Synthetic hidden reasoning" not in parent.gist
    assert "Synthetic grep" not in parent.gist
    assert "Synthetic subagent" not in parent.gist

    long_session = by_id(records, "ses_long")
    assert long_session.gist == "Synthetic long session"
    assert dict(long_session.msg_counts) == {"user": 1, "assistant": 1}

    orphan = by_id(records, "ses_orphan")
    assert orphan.title == "Synthetic orphan session"
    assert dict(orphan.msg_counts) == {"user": 1}
    assert "user: Synthetic orphan question" in orphan.gist


def test_gist_turn_order_and_reasoning_veto(tmp_path):
    path = tmp_path / "ordering.db"
    connection = _open(path)
    connection.executescript(V2_SCHEMA)
    add_v2_session(connection, "ses_ord", title="Synthetic ordered session")
    add_v2_message(
        connection, "msg_oq1", "ses_ord", "user", 1,
        {"text": "Synthetic question one", "type": "user"},
    )
    assistant_message(
        connection, "ses_ord", "msg_oa1", 2,
        [
            ("text", {"text": "Synthetic answer part zero", "type": "text"}),
            ("reasoning", {"text": "Synthetic reasoning leakage", "type": "reasoning"}),
            ("text", {"text": "Synthetic answer part one", "type": "text"}),
        ],
    )
    add_v2_message(
        connection, "msg_oq2", "ses_ord", "user", 3,
        {"text": "Synthetic question two", "type": "user"},
    )
    connection.commit()
    connection.close()

    records = records_of(OpenCodeProvider(), str(path))
    assert len(records) == 1
    gist = records[0].gist
    expected = (
        "Synthetic ordered session\n"
        "user: Synthetic question one\n"
        "assistant: Synthetic answer part zero\n"
        "assistant: Synthetic answer part one\n"
        "user: Synthetic question two"
    )
    assert gist == expected


def test_sub_minute_sessions_excluded_by_default(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    default_provider = OpenCodeProvider()
    default_ids = {record.conversation_id for record in records_of(default_provider, str(db))}
    assert "ses_short" not in default_ids
    assert "ses_zero" not in default_ids
    assert "ses_edge" in default_ids
    assert "ses_undated" in default_ids

    inclusive_provider = OpenCodeProvider(include_sub_minute=True)
    inclusive_ids = {
        record.conversation_id for record in records_of(inclusive_provider, str(db))
    }
    assert {"ses_short", "ses_zero", "ses_edge"} <= inclusive_ids
    short = by_id(
        records_of(inclusive_provider, str(db)),
        "ses_short",
    )
    assert short.title == "Synthetic sub-minute session"


def test_degenerate_timestamps_are_undated_and_damped(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    records = records_of(OpenCodeProvider(), str(db))
    undated = by_id(records, "ses_undated")
    assert undated.created is None
    assert undated.updated is None
    assert undated.effective_time is None
    assert undated.confidence == pytest.approx(0.5)
    assert dict(undated.msg_counts) == {"user": 1, "assistant": 1}
    assert "user: Synthetic undated question" in undated.gist


def test_subagent_children_collapse_into_parent(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    records = records_of(OpenCodeProvider(), str(db))
    ids = [record.conversation_id for record in records]
    assert "ses_c1" not in ids
    assert "ses_c2" not in ids
    parent = by_id(records, "ses_p1")
    assert parent.provenance["subagent_sessions"] == "2"
    assert parent.provenance["subagent_messages"] == "3"


def test_orphan_child_is_an_ordinary_session(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    records = records_of(OpenCodeProvider(), str(db))
    orphan = by_id(records, "ses_orphan")
    assert "subagent_sessions" not in orphan.provenance
    assert orphan.provenance["record_kind"] == "session"


def test_parse_legacy_generation(tmp_path):
    db = build_legacy_db(tmp_path / "opencode.db")
    provider = OpenCodeProvider()
    assert provider.detect(str(db)) == pytest.approx(0.9)
    records = records_of(provider, str(db))
    ids = [record.conversation_id for record in records]
    assert ids == ["ses_l1"]

    legacy = records[0]
    assert legacy.title == "Synthetic legacy session"
    assert legacy.model_era == "synthetic/gpt-x"
    assert legacy.created == T0
    assert legacy.provenance["directory"] == DEFAULT_DIRECTORY
    assert legacy.provenance["record_kind"] == "session"
    assert legacy.provenance["subagent_sessions"] == "1"
    assert legacy.provenance["subagent_messages"] == "1"
    assert dict(legacy.msg_counts) == {"user": 1, "assistant": 1}
    assert legacy.gist == (
        "Synthetic legacy session\n"
        "user: Synthetic legacy question\n"
        "assistant: Synthetic legacy answer"
    )
    assert "Synthetic legacy thinking" not in legacy.gist
    assert "Synthetic ignored answer" not in legacy.gist
    assert "Synthetic placeholder turn" not in legacy.gist
    assert "Synthetic orphan part" not in legacy.gist


def test_mixed_generation_db_prefers_v2(tmp_path):
    db = build_mixed_db(tmp_path / "opencode.db")
    provider = OpenCodeProvider()
    assert provider.detect(str(db)) == pytest.approx(1.0)
    records = records_of(provider, str(db))
    ids = [record.conversation_id for record in records]
    assert ids == ["ses_v2"]
    assert dict(records[0].msg_counts) == {"user": 1}
    assert "Synthetic v2 question" in records[0].gist
    assert "Synthetic legacy" not in records[0].gist


def test_determinism_same_db_bytes(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    provider = OpenCodeProvider()
    first = records_of(provider, str(db))
    second = records_of(provider, str(db))
    assert first == second
    expected_digest = export_sha(str(db))
    assert all(
        record.provenance["export_sha"] == expected_digest for record in first
    )
    assert expected_digest == digest_of(db)


def test_degenerate_rows_are_tolerated(tmp_path):
    path = tmp_path / "degenerate.db"
    connection = _open(path)
    connection.executescript(V2_SCHEMA)
    add_v2_session(
        connection, "ses_d1", title=None, directory="", model=None,
        created=T0_MS, updated=T0_MS + 300_000,
    )
    add_v2_message(
        connection, "msg_d1", "ses_d1", "user", 1, "not-json{",
        created=T0_MS,
    )
    add_v2_message(
        connection, "msg_d2", "ses_d1", "assistant", 2, "[1,2]",
        created=T0_MS,
    )
    add_v2_part(
        connection, "msg_d9", "ses_d1", 0, "text",
        {"text": "Synthetic unowned part", "type": "text"},
    )
    add_v2_part(
        connection, "msg_d2", "ses_d1", 5, "text", {"type": "text"},
    )
    connection.execute(
        "INSERT INTO session_part (message_id, session_id, ordinal, type,"
        " time_created, time_updated, data)"
        " VALUES ('msg_d2', 'ses_d1', 6, 'text', ?, ?, ?)",
        (T0_MS, T0_MS + 1_000, b"\xff\xfe\x00binary-junk"),
    )
    add_v2_message(
        connection, "msg_d3", "ses_d1", "synthetic", 3,
        {"text": "Synthetic system chatter", "type": "synthetic"},
    )
    add_v2_message(
        connection, "msg_d4", "ses_d1", "user", 4,
        {"text": "Synthetic visible question", "type": "user"},
    )
    add_v2_session(
        connection, "ses_d2", title="Synthetic bad timestamps",
        created="junk", updated="junk",
    )
    add_v2_message(
        connection, "msg_d5", "ses_d2", "user", 1,
        {"text": "Synthetic bad-timestamp question", "type": "user"},
    )
    connection.commit()
    connection.close()

    records = records_of(OpenCodeProvider(), str(path))
    assert [record.conversation_id for record in records] == ["ses_d1", "ses_d2"]

    degenerate = records[0]
    assert degenerate.title == "(untitled)"
    assert degenerate.model_era is None
    assert "directory" not in degenerate.provenance
    assert dict(degenerate.msg_counts) == {"user": 2, "assistant": 1}
    assert degenerate.gist == (
        "(untitled)\nuser: Synthetic visible question"
    )

    bad_timestamps = records[1]
    assert bad_timestamps.created is None
    assert bad_timestamps.updated is None
    assert bad_timestamps.confidence == pytest.approx(0.5)


def test_parse_rejects_unmatched_paths(tmp_path):
    provider = OpenCodeProvider()

    foreign = build_foreign_db(tmp_path / "foreign.db")
    assert provider.detect(str(foreign)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(foreign))

    truncated = build_truncated_db(tmp_path / "truncated.db")
    assert provider.detect(str(truncated)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(truncated))

    assert provider.detect(str(tmp_path / "missing.db")) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(tmp_path / "missing.db"))

    empty_dir = tmp_path / "empty-dir"
    empty_dir.mkdir()
    assert provider.detect(str(empty_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(empty_dir))

    notes = tmp_path / "notes.txt"
    notes.write_text("definitely not a database")
    assert provider.detect(str(notes)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(notes))

    chatgpt_zip = build_chatgpt_zip(tmp_path / "chatgpt.zip")
    assert provider.detect(str(chatgpt_zip)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(chatgpt_zip))

    legacy_without_v2 = build_legacy_db(tmp_path / "legacy.db")
    assert provider.detect(str(legacy_without_v2)) == pytest.approx(0.9)
    assert records_of(provider, str(legacy_without_v2))


def test_parse_is_lazy_and_raises_on_iteration(tmp_path):
    provider = OpenCodeProvider()
    missing = tmp_path / "missing.db"
    lazy = provider.parse(str(missing))
    with pytest.raises(ValueError):
        next(lazy)


def test_detect_and_parse_never_create_sidecars(tmp_path):
    db = build_v2_db(tmp_path / "opencode.db")
    provider = OpenCodeProvider()
    provider.detect(str(db))
    records_of(provider, str(db))
    assert sorted(os.listdir(tmp_path)) == ["opencode.db"]


def test_directory_candidate_that_is_not_a_file_is_skipped(tmp_path):
    provider = OpenCodeProvider()
    data_dir = tmp_path / "data"
    data_dir.mkdir()
    (data_dir / "opencode-experimental.db").mkdir()
    assert provider.detect(str(data_dir)) == 0.0
    with pytest.raises(ValueError):
        records_of(provider, str(data_dir))


def test_timestamp_guards():
    assert opencode_module._ms_datetime(True) is None
    assert opencode_module._ms_datetime(False) is None
    assert opencode_module._ms_datetime(1.5) is None
    assert opencode_module._ms_datetime("junk") is None
    assert opencode_module._ms_datetime(0) is None
    assert opencode_module._ms_datetime(-1) is None
    assert opencode_module._ms_datetime(10 ** 20) is None
    assert opencode_module._ms_datetime(T0_MS) == T0
