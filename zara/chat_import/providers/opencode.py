"""opencode provider — local opencode session databases, read-only.

The opencode agent persists every session in a local SQLite database
(``~/.local/share/opencode/opencode.db``, or a channel-suffixed
``opencode-<channel>.db``). The database is LIVE while opencode runs and
carries hot WAL/SHM sidecars, so this provider only ever opens immutable
read-only snapshots (``file:...?mode=ro&immutable=1``): no locks, no
sidecars, SQLite itself rejects writes, and the freshest uncheckpointed
WAL frames are invisible by construction — a parse is a consistent
snapshot of the main DB file; export_sha is streamed before the snapshot
connection opens, so on a LIVE database a concurrent checkpoint can
diverge the connection's view from the hashed bytes (immutable mode
cannot detect this) — canonical imports point the provider at a stable
copy or an idle opencode, and the provider never writes.

Two schema generations exist in the wild and mixed databases carry both
(legacy rows are migrated forward), so exactly one is parsed:

- current: session_v2 / session_message / session_part. Message roles
  are the ``type`` column (user/assistant); assistant text is projected
  into ordinal-ordered ``text`` parts; ordering uses session_message.seq.
- legacy: session / message / part. Roles live in the message JSON
  (``role``), text in ``text`` parts (skipping ``ignored`` and
  ``synthetic``); ordering falls back to (time_created, id).

Records: one ChatRecord per top-level session. Sessions with a
``parent_id`` are subagent/storm sessions: they never emit their own
records — they collapse into their parent's provenance as
``subagent_sessions``/``subagent_messages`` counts, so worker chatter
never multiplies gists and never inflates the parent's user/assistant
census. Parent gists contain only the parent's own turns. Orphan
children (parent row absent) are ordinary sessions and typically fall
to the sub-minute default. Sessions shorter than 60 seconds are worker
chatter and are excluded by default (``include_sub_minute=True`` opts
in); sessions whose timestamps are missing or degenerate (``<= 0``,
non-integer) are unclassifiable, never dated by fabrication, damped by
the frozen undated contract, and not sub-minute-excluded. Every record
carries provenance ``record_kind = "session"``.

Detection fingerprints the 16-byte SQLite magic plus the expected table
names read through an immutable snapshot: current tables → 1.0,
legacy-only → 0.9, any other SQLite database → 0.0, and anything that
is not a SQLite database (zip exports, dumps, plain files) → 0.0 by the
magic check alone. detect() accepts the DB path or a directory
containing ``opencode.db`` (preferred over channel-named DBs) and
reads at most a few pages — never the whole file, never a write.
"""

from __future__ import annotations

import json
import os
import sqlite3
from dataclasses import dataclass
from datetime import datetime, timezone
from typing import Dict, Iterator, List, Optional, Tuple
from urllib.parse import quote

from zara.chat_import.digest import GistTurn, distill_gist, export_sha
from zara.chat_import.record import ChatRecord

PROVIDER_ID = "opencode"
EXPORT_FORMAT_VERSION = "v1+v2"

RECORD_KIND_SESSION = "session"
UNTITLED_FALLBACK = "(untitled)"

SQLITE_MAGIC = b"SQLite format 3\x00"
DB_NAME = "opencode.db"

V2_TABLES = frozenset({"session_v2", "session_message", "session_part"})
LEGACY_TABLES = frozenset({"session", "message", "part"})

SUB_MINUTE_MS = 60_000
CENSUS_TYPES = ("user", "assistant")

CONFIDENCE_CURRENT = 1.0
CONFIDENCE_LEGACY = 0.9

SESSION_COLUMNS = (
    "SELECT id, parent_id, directory, title, model, time_created,"
    " time_updated FROM {table} ORDER BY time_created, id"
)


@dataclass(frozen=True)
class _SessionRow:
    session_id: str
    parent_id: Optional[str]
    directory: str
    title: str
    model: str
    created_ms: object
    updated_ms: object


@dataclass(frozen=True)
class _Generation:
    name: str
    session_table: str
    message_table: str
    part_table: str


GENERATION_V2 = _Generation("v2", "session_v2", "session_message", "session_part")
GENERATION_LEGACY = _Generation("legacy", "session", "message", "part")


def open_snapshot(path: str) -> sqlite3.Connection:
    """Open ``path`` as an immutable read-only SQLite snapshot.

    The URI form disables locking, WAL/SHM sidecars, and every write
    path: SQLite rejects mutations on the returned connection and the
    underlying file is never modified.
    """
    uri = "file:" + quote(os.path.abspath(path)) + "?mode=ro&immutable=1"
    return sqlite3.connect(uri, uri=True)


def _resolve_db(path: str) -> Optional[str]:
    if os.path.isdir(path):
        names = sorted(os.listdir(path))
        candidates = [DB_NAME] if DB_NAME in names else []
        candidates.extend(
            name
            for name in names
            if name != DB_NAME
            and name.startswith("opencode")
            and name.endswith(".db")
        )
        for name in candidates:
            candidate = os.path.join(path, name)
            if os.path.isfile(candidate):
                return candidate
        return None
    if os.path.isfile(path):
        return path
    return None


def _generation_of(names: List[str]) -> Optional[_Generation]:
    present = set(names)
    if V2_TABLES <= present:
        return GENERATION_V2
    if LEGACY_TABLES <= present:
        return GENERATION_LEGACY
    return None


def _detect_db(path: str) -> Optional[_Generation]:
    try:
        with open(path, "rb") as handle:
            if handle.read(len(SQLITE_MAGIC)) != SQLITE_MAGIC:
                return None
        connection = open_snapshot(path)
        try:
            names = [
                row[0]
                for row in connection.execute(
                    "SELECT name FROM sqlite_master WHERE type='table'"
                )
            ]
        finally:
            connection.close()
    except (OSError, sqlite3.Error):
        return None
    return _generation_of(names)


def _ms_datetime(value: object) -> Optional[datetime]:
    if isinstance(value, bool) or not isinstance(value, int) or value <= 0:
        return None
    try:
        return datetime.fromtimestamp(value / 1000, tz=timezone.utc)
    except (OverflowError, OSError, ValueError):
        return None


def _json_object(raw: object) -> Optional[dict]:
    if isinstance(raw, bytes):
        try:
            raw = raw.decode("utf-8")
        except UnicodeDecodeError:
            return None
    try:
        payload = json.loads(raw)
    except (ValueError, TypeError):
        return None
    return payload if isinstance(payload, dict) else None


def _turn_text(payload: Optional[dict]) -> Optional[str]:
    if payload is None:
        return None
    text = payload.get("text")
    if isinstance(text, str) and text.strip():
        return text
    return None


def _is_sub_minute(row: _SessionRow) -> bool:
    created = _ms_datetime(row.created_ms)
    updated = _ms_datetime(row.updated_ms)
    if created is None or updated is None:
        return False
    duration = int(row.updated_ms) - int(row.created_ms)
    return 0 <= duration < SUB_MINUTE_MS


def _fetch_rows(
    connection: sqlite3.Connection, generation: _Generation
) -> List[_SessionRow]:
    query = SESSION_COLUMNS.format(table=generation.session_table)
    return [
        _SessionRow(
            session_id=row_id,
            parent_id=parent_id,
            directory=directory or "",
            title=title or "",
            model=model or "",
            created_ms=created_ms,
            updated_ms=updated_ms,
        )
        for row_id, parent_id, directory, title, model, created_ms, updated_ms
        in connection.execute(query)
    ]


def _v2_turns(
    connection: sqlite3.Connection, session_id: str
) -> List[GistTurn]:
    seqs = {
        message_id: seq
        for message_id, seq in connection.execute(
            "SELECT id, seq FROM session_message"
            " WHERE session_id = ? AND type = 'assistant'",
            (session_id,),
        )
    }
    entries: List[Tuple[int, int, str, str]] = []
    for seq, raw in connection.execute(
        "SELECT seq, data FROM session_message"
        " WHERE session_id = ? AND type = 'user' ORDER BY seq",
        (session_id,),
    ):
        text = _turn_text(_json_object(raw))
        if text is not None:
            entries.append((seq, 0, "user", text))
    for message_id, ordinal, raw in connection.execute(
        "SELECT message_id, ordinal, data FROM session_part"
        " WHERE session_id = ? AND type = 'text' ORDER BY message_id, ordinal",
        (session_id,),
    ):
        seq = seqs.get(message_id)
        if seq is None:
            continue
        text = _turn_text(_json_object(raw))
        if text is not None:
            entries.append((seq, ordinal, "assistant", text))
    entries.sort(key=lambda entry: (entry[0], entry[1]))
    return [GistTurn(role=role, text=text) for _, _, role, text in entries]


def _v2_census(connection: sqlite3.Connection, session_id: str) -> Dict[str, int]:
    return {
        message_type: count
        for message_type, count in connection.execute(
            "SELECT type, COUNT(*) FROM session_message"
            " WHERE session_id = ? AND type IN ('user', 'assistant')"
            " GROUP BY type",
            (session_id,),
        )
    }


def _legacy_roles_and_census(
    connection: sqlite3.Connection, session_id: str
) -> Tuple[Dict[str, str], Dict[str, int]]:
    roles: Dict[str, str] = {}
    census: Dict[str, int] = {}
    for message_id, raw in connection.execute(
        "SELECT id, data FROM message WHERE session_id = ?"
        " ORDER BY time_created, id",
        (session_id,),
    ):
        payload = _json_object(raw)
        if payload is None:
            continue
        role = payload.get("role")
        if role in CENSUS_TYPES:
            census[role] = census.get(role, 0) + 1
            roles[message_id] = role
    return roles, census


def _legacy_turns(
    connection: sqlite3.Connection,
    session_id: str,
    roles: Dict[str, str],
) -> List[GistTurn]:
    turns: List[GistTurn] = []
    for message_id, raw in connection.execute(
        "SELECT message_id, data FROM part WHERE session_id = ?"
        " ORDER BY time_created, id",
        (session_id,),
    ):
        role = roles.get(message_id)
        if role is None:
            continue
        payload = _json_object(raw)
        if payload is None:
            continue
        if payload.get("type") != "text":
            continue
        if payload.get("ignored") is True or payload.get("synthetic") is True:
            continue
        text = _turn_text(payload)
        if text is not None:
            turns.append(GistTurn(role=role, text=text))
    return turns


def _child_census(
    connection: sqlite3.Connection,
    generation: _Generation,
    rows: List[_SessionRow],
) -> Dict[str, Tuple[int, int]]:
    children: Dict[str, List[str]] = {
        parent_id: [child.session_id for child in rows if child.parent_id == parent_id]
        for parent_id in {
            row.parent_id for row in rows if row.parent_id is not None
        }
    }
    counts: Dict[str, Tuple[int, int]] = {}
    for parent_id, child_ids in children.items():
        messages = 0
        for child_id in child_ids:
            for (count,) in connection.execute(
                f"SELECT COUNT(*) FROM {generation.message_table}"
                " WHERE session_id = ?",
                (child_id,),
            ):
                messages += count
        counts[parent_id] = (len(child_ids), messages)
    return counts


class OpenCodeProvider:
    """ChatProvider implementation for local opencode session databases."""

    provider_id = PROVIDER_ID
    export_format_version = EXPORT_FORMAT_VERSION

    def __init__(self, include_sub_minute: bool = False) -> None:
        self.include_sub_minute = include_sub_minute

    def detect(self, path: str) -> float:
        db = _resolve_db(path)
        if db is None:
            return 0.0
        generation = _detect_db(db)
        if generation is GENERATION_V2:
            return CONFIDENCE_CURRENT
        if generation is GENERATION_LEGACY:
            return CONFIDENCE_LEGACY
        return 0.0

    def parse(self, path: str) -> Iterator[ChatRecord]:
        db = _resolve_db(path)
        if db is None:
            raise ValueError(f"not an opencode session db: {path!r}")
        generation = _detect_db(db)
        if generation is None:
            raise ValueError(f"not an opencode session db: {path!r}")
        digest = export_sha(db)
        connection = open_snapshot(db)
        try:
            yield from self._parse_connection(connection, generation, digest)
        finally:
            connection.close()

    def _parse_connection(
        self,
        connection: sqlite3.Connection,
        generation: _Generation,
        digest: str,
    ) -> Iterator[ChatRecord]:
        rows = _fetch_rows(connection, generation)
        children = _child_census(connection, generation, rows)
        known_ids = {row.session_id for row in rows}
        for row in rows:
            if row.parent_id is not None and row.parent_id in known_ids:
                continue
            if _is_sub_minute(row) and not self.include_sub_minute:
                continue
            if generation is GENERATION_V2:
                turns = _v2_turns(connection, row.session_id)
                census = _v2_census(connection, row.session_id)
            else:
                roles, census = _legacy_roles_and_census(connection, row.session_id)
                turns = _legacy_turns(connection, row.session_id, roles)
            yield self._session_record(
                row, turns, census, digest, children.get(row.session_id, (0, 0))
            )

    def _session_record(
        self,
        row: _SessionRow,
        turns: List[GistTurn],
        census: Dict[str, int],
        digest: str,
        children: Tuple[int, int],
    ) -> ChatRecord:
        title = row.title.strip() if row.title.strip() else UNTITLED_FALLBACK
        provenance = {
            "export_sha": digest,
            "record_kind": RECORD_KIND_SESSION,
        }
        if row.directory:
            provenance["directory"] = row.directory
        child_sessions, child_messages = children
        if child_sessions:
            provenance["subagent_sessions"] = str(child_sessions)
            provenance["subagent_messages"] = str(child_messages)
        return ChatRecord(
            conversation_id=row.session_id,
            source=PROVIDER_ID,
            title=title,
            created=_ms_datetime(row.created_ms),
            updated=_ms_datetime(row.updated_ms),
            effective_time=_ms_datetime(row.created_ms),
            gist=distill_gist(title, turns),
            model_era=row.model or None,
            msg_counts={role: count for role, count in census.items() if count},
            provenance=provenance,
        )
