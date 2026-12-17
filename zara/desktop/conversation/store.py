"""SQLite persistence for conversations using Zara's portable database ABI."""

from __future__ import annotations

import dataclasses
import logging
import uuid
from datetime import datetime, timezone
import json
from typing import Any, Optional, TYPE_CHECKING

from zara.conversation_schema import (
    LEGACY_LOCAL_PRINCIPAL_ID,
    PORTABLE_LOCAL_PRINCIPAL_ID,
    conversation_schema_statements,
)
from zara.database import DatabaseManager, get_database
from zara.server import PrincipalContext

if TYPE_CHECKING:
    from zara.chat_records import ChatRecordStore

from .models import (
    ConversationRecord,
    ConversationState,
    MessageRecord,
    MessageRole,
    MessageStatus,
)

logger = logging.getLogger(__name__)

_INTERRUPTED_ERROR = "Interrupted when Zara stopped."

_TERMINAL_MESSAGE_STATUSES = frozenset(
    {
        MessageStatus.COMPLETE.value,
        MessageStatus.ERROR.value,
        MessageStatus.CANCELLED.value,
    }
)


def _skills_to_json(skills):
    if skills is None:
        return None
    return json.dumps(sorted(set(skills)))


def _skills_from_json(raw):
    if raw is None:
        return None
    try:
        names = json.loads(raw)
    except (TypeError, ValueError):
        return None
    if not isinstance(names, list) or any(not isinstance(name, str) for name in names):
        return None
    return sorted(set(names))


def _now_iso() -> str:
    return datetime.now(timezone.utc).replace(tzinfo=None).isoformat(timespec="microseconds")


# Import after _now_iso exists: the projection module reaches back to this
# timestamp helper at write time while the canonical store owns the API.
from .symbolic_projection import SymbolicProjectionMixin  # noqa: E402


class ConversationStore(SymbolicProjectionMixin):
    """Durable conversation repository bound to exactly one principal.

    Local-owner history uses a platform-neutral storage principal so the same
    SQLite file can move between Linux/macOS/Windows and Android without the
    host OS UID changing ownership of the rows. Authenticated/non-local
    principals remain isolated under their real principal IDs.
    """

    def __init__(
        self,
        db: Optional[DatabaseManager] = None,
        *,
        principal: Optional[PrincipalContext] = None,
    ) -> None:
        self._db = db or get_database()
        self._principal = principal or PrincipalContext.local_owner()
        if not isinstance(self._principal, PrincipalContext):
            raise TypeError("principal must be a PrincipalContext")
        self._storage_principal_id = (
            PORTABLE_LOCAL_PRINCIPAL_ID
            if self._principal.kind == "local-owner"
            else self._principal.principal_id
        )
        self._chat_records: Optional["ChatRecordStore"] = None
        self._chat_export: Optional[Any] = None
        self._ensure_schema()
        self._ensure_symbolic_policy_columns()
        self._claim_legacy_rows_for_local_owner()

    def bind_chat_records(self, chat_records: "ChatRecordStore") -> None:
        """Keep a chat record seam synchronized with this store's mutations."""

        self._chat_records = chat_records

    def _sync_chat_record(self, conversation_id: str) -> None:
        if self._chat_records is None:
            return
        self._chat_records.record_conversation(self, conversation_id)

    def bind_chat_export(self, chat_export: Any) -> None:
        """Keep a file-backed chat export synchronized with this store's mutations."""

        self._chat_export = chat_export

    def _sync_chat_export(self, conversation_id: str) -> None:
        """Write through the durable export, never letting it break a save."""

        if self._chat_export is None:
            return
        try:
            snapshot = self._export_snapshot(conversation_id)
            if snapshot is not None:
                self._chat_export.export(snapshot)
        except Exception as error:
            logger.warning(
                "[ConversationStore] chat export failed for %s: %s",
                conversation_id,
                error,
            )

    def _export_snapshot(self, conversation_id: str):
        """Project the conversation losslessly using pure reads only."""

        from zara.chat_export import ChatExportConversation

        record = self.get_conversation(conversation_id)
        if record is None:
            return None
        messages = tuple(
            {
                "id": message.id,
                "conversation_id": message.conversation_id,
                "sequence": message.sequence,
                "turn_id": message.turn_id,
                "role": message.role.value,
                "content": message.content,
                "status": message.status.value,
                "error": message.error,
                "tool_run_id": message.tool_run_id,
                "created_at": message.created_at,
                "updated_at": message.updated_at,
            }
            for message in self.load_messages(conversation_id)
        )
        projection = self.load_symbolic_projection(conversation_id)
        symbolic = None
        if projection is not None:
            symbolic = dataclasses.asdict(projection)
        return ChatExportConversation(
            conversation={
                "id": record.id,
                "title": record.title,
                "created_at": record.created_at,
                "updated_at": record.updated_at,
                "provider": record.provider,
                "model": record.model,
                "provider_endpoint": record.provider_endpoint,
                "provider_key_source": record.provider_key_source,
                "principal_id": self._storage_principal_id,
            },
            messages=messages,
            symbolic=symbolic,
        )

    @property
    def database(self) -> DatabaseManager:
        return self._db

    @property
    def principal(self) -> PrincipalContext:
        return self._principal

    @property
    def storage_principal_id(self) -> str:
        """Principal key persisted in the portable conversation tables."""

        return self._storage_principal_id

    def _ensure_schema(self) -> None:
        """Install the conversation ABI without consuming a global migration slot.

        ``DatabaseManager.schema_migrations`` is shared by unrelated Zara
        subsystems, several of which historically used the same integer
        versions. Android also uses SQLite ``user_version`` for its app-local
        database lifecycle. Conversation history therefore owns an idempotent
        table/index ABI instead of claiming a process-global migration number.
        This is what lets a database produced by either platform be opened by
        the other regardless of which unrelated stores were initialized first.
        """

        self._db.connect()
        with self._db.transaction(immediate=True) as conn:
            self._repair_principal_column(conn, "desktop_conversations")
            self._repair_principal_column(conn, "desktop_messages")
            for statement in conversation_schema_statements():
                conn.execute(statement)
            self._repair_pin_columns(conn, "desktop_conversations")

    @staticmethod
    def _repair_pin_columns(conn, table: str) -> None:
        columns = {
            row["name"] for row in conn.execute(f"PRAGMA table_info({table})")
        }
        for column in ("provider_endpoint", "provider_key_source"):
            if columns and column not in columns:
                conn.execute(
                    f"ALTER TABLE {table} ADD COLUMN {column} TEXT NOT NULL DEFAULT ''"
                )
        if columns and "skills" not in columns:
            conn.execute(f"ALTER TABLE {table} ADD COLUMN skills TEXT")

    @staticmethod
    def _repair_principal_column(conn, table: str) -> None:
        columns = {
            row["name"] for row in conn.execute(f"PRAGMA table_info({table})")
        }
        if columns and "principal_id" not in columns:
            conn.execute(
                f"ALTER TABLE {table} "
                f"ADD COLUMN principal_id TEXT NOT NULL DEFAULT '{PORTABLE_LOCAL_PRINCIPAL_ID}'"
            )

    def _claim_legacy_rows_for_local_owner(self) -> None:
        if self._principal.kind != "local-owner":
            return
        # Before the portable local-owner key existed, Desktop persisted the
        # host's numeric Unix UID (``uid:<digits>``). A database restored under
        # another local account must keep that local history visible, while
        # authenticated principals such as ``user:alice`` remain untouched.
        legacy_local_predicate = """
            principal_id IN (?, ?)
            OR (
                substr(principal_id, 1, 4) = 'uid:'
                AND length(substr(principal_id, 5)) > 0
                AND substr(principal_id, 5) NOT GLOB '*[^0-9]*'
            )
        """
        parameters = (
            PORTABLE_LOCAL_PRINCIPAL_ID,
            LEGACY_LOCAL_PRINCIPAL_ID,
            self._principal.principal_id,
        )
        with self._db.transaction() as conn:
            conn.execute(
                f"""
                UPDATE desktop_conversations
                SET principal_id = ?
                WHERE {legacy_local_predicate}
                """,
                parameters,
            )
            conn.execute(
                f"""
                UPDATE desktop_messages
                SET principal_id = ?
                WHERE {legacy_local_predicate}
                """,
                parameters,
            )

    def create_conversation(
        self,
        title: str = "New chat",
        *,
        conversation_id: Optional[str] = None,
    ) -> ConversationRecord:
        clean_title = title.strip() or "New chat"
        now = _now_iso()
        record = ConversationRecord(
            id=conversation_id or uuid.uuid4().hex,
            title=clean_title,
            created_at=now,
            updated_at=now,
        )
        self._db.execute(
            """
            INSERT INTO desktop_conversations
                (id, title, created_at, updated_at, provider, model,
                 provider_endpoint, provider_key_source, skills, principal_id)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            """,
            (
                record.id,
                record.title,
                record.created_at,
                record.updated_at,
                record.provider,
                record.model,
                record.provider_endpoint,
                record.provider_key_source,
                _skills_to_json(record.skills),
                self._storage_principal_id,
            ),
        )
        self._sync_chat_record(record.id)
        return record

    def save_conversation(self, record: ConversationRecord) -> None:
        record.updated_at = _now_iso()
        cursor = self._db.execute(
            """
            UPDATE desktop_conversations
            SET title = ?, updated_at = ?, provider = ?, model = ?,
                provider_endpoint = ?, provider_key_source = ?, skills = ?
            WHERE id = ? AND principal_id = ?
            """,
            (
                record.title,
                record.updated_at,
                record.provider,
                record.model,
                record.provider_endpoint,
                record.provider_key_source,
                _skills_to_json(record.skills),
                record.id,
                self._storage_principal_id,
            ),
        )
        if cursor.rowcount != 1:
            raise KeyError(record.id)
        self._sync_chat_record(record.id)
        self._sync_chat_export(record.id)

    def rename_conversation(self, conversation_id: str, title: str) -> ConversationRecord:
        clean_title = title.strip()
        if not clean_title:
            raise ValueError("conversation title must not be empty")
        record = self.get_conversation(conversation_id)
        if record is None:
            raise KeyError(conversation_id)
        record.title = clean_title
        self.save_conversation(record)
        return record

    def get_conversation(self, conversation_id: str) -> Optional[ConversationRecord]:
        row = self._db.fetch_one(
            "SELECT * FROM desktop_conversations WHERE id = ? AND principal_id = ?",
            (conversation_id, self._storage_principal_id),
        )
        if row is None:
            return None
        return ConversationRecord(
            id=row["id"],
            title=row["title"],
            created_at=row["created_at"],
            updated_at=row["updated_at"],
            provider=row["provider"],
            model=row["model"],
            provider_endpoint=row["provider_endpoint"],
            provider_key_source=row["provider_key_source"],
            skills=_skills_from_json(row["skills"]),
        )

    def list_conversations(self, query: str = "", *, limit: int = 100) -> list[ConversationRecord]:
        if limit < 1:
            raise ValueError("limit must be >= 1")
        clean_query = query.strip().lower()
        owner = self._storage_principal_id
        if clean_query:
            pattern = f"%{clean_query}%"
            rows = self._db.fetch_all(
                """
                SELECT DISTINCT c.*
                FROM desktop_conversations AS c
                LEFT JOIN desktop_messages AS m
                    ON m.conversation_id = c.id AND m.principal_id = c.principal_id
                WHERE c.principal_id = ?
                  AND (lower(c.title) LIKE ? OR lower(m.content) LIKE ?)
                ORDER BY c.updated_at DESC
                LIMIT ?
                """,
                (owner, pattern, pattern, limit),
            )
        else:
            rows = self._db.fetch_all(
                """
                SELECT * FROM desktop_conversations
                WHERE principal_id = ?
                ORDER BY updated_at DESC
                LIMIT ?
                """,
                (owner, limit),
            )
        return [
            ConversationRecord(
                id=row["id"],
                title=row["title"],
                created_at=row["created_at"],
                updated_at=row["updated_at"],
                provider=row["provider"],
                model=row["model"],
                provider_endpoint=row["provider_endpoint"],
                provider_key_source=row["provider_key_source"],
                skills=_skills_from_json(row["skills"]),
            )
            for row in rows
        ]

    def next_sequence(self, conversation_id: str) -> int:
        if self.get_conversation(conversation_id) is None:
            raise KeyError(conversation_id)
        row = self._db.fetch_one(
            """
            SELECT COALESCE(MAX(sequence), 0) AS max_sequence
            FROM desktop_messages
            WHERE conversation_id = ? AND principal_id = ?
            """,
            (conversation_id, self._storage_principal_id),
        )
        return int(row["max_sequence"] if row is not None else 0) + 1

    def save_message(self, message: MessageRecord) -> None:
        if self.get_conversation(message.conversation_id) is None:
            raise KeyError(message.conversation_id)
        message.updated_at = _now_iso()
        owner = self._storage_principal_id
        cursor = self._db.execute(
            """
            INSERT INTO desktop_messages (
                id, conversation_id, sequence, turn_id, role, content, status,
                error, tool_run_id, created_at, updated_at, principal_id
            ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            ON CONFLICT(id) DO UPDATE SET
                turn_id = excluded.turn_id,
                role = excluded.role,
                content = excluded.content,
                status = excluded.status,
                error = excluded.error,
                tool_run_id = excluded.tool_run_id,
                updated_at = excluded.updated_at
            WHERE desktop_messages.principal_id = excluded.principal_id
              AND desktop_messages.conversation_id = excluded.conversation_id
            """,
            (
                message.id,
                message.conversation_id,
                message.sequence,
                message.turn_id,
                message.role.value,
                message.content,
                message.status.value,
                message.error,
                message.tool_run_id,
                message.created_at,
                message.updated_at,
                owner,
            ),
        )
        if cursor.rowcount != 1:
            raise KeyError(message.id)
        self._db.execute(
            """
            UPDATE desktop_conversations
            SET updated_at = ?
            WHERE id = ? AND principal_id = ?
            """,
            (message.updated_at, message.conversation_id, owner),
        )
        self._sync_chat_record(message.conversation_id)
        if message.status in _TERMINAL_MESSAGE_STATUSES:
            self._sync_chat_export(message.conversation_id)

    def load_messages(self, conversation_id: str) -> list[MessageRecord]:
        if self.get_conversation(conversation_id) is None:
            return []
        rows = self._db.fetch_all(
            """
            SELECT * FROM desktop_messages
            WHERE conversation_id = ? AND principal_id = ?
            ORDER BY sequence ASC
            """,
            (conversation_id, self._storage_principal_id),
        )
        return [
            MessageRecord(
                id=row["id"],
                conversation_id=row["conversation_id"],
                sequence=int(row["sequence"]),
                turn_id=row["turn_id"],
                role=MessageRole(row["role"]),
                content=row["content"],
                status=MessageStatus(row["status"]),
                error=row["error"],
                tool_run_id=row["tool_run_id"],
                created_at=row["created_at"],
                updated_at=row["updated_at"],
            )
            for row in rows
        ]

    def _recover_interrupted_turns(self, conversation_id: str) -> None:
        """Atomically terminalize process-local work left live across restart.

        A fresh process cannot own an old pending/streaming runtime turn. Cancel
        any pending/streaming canonical messages and independently terminalize
        a still-pending symbolic projection. The projection recovery must not
        depend on a message row: a process may die after persisting projection
        state but before the companion message write reaches SQLite.

        Advancing projection_generation is the stale-callback fence: completion
        from the dead runtime cannot later overwrite recovered dialogue state or
        evidence, even for that projection-only crash window.
        """

        owner = self._storage_principal_id
        now = _now_iso()
        with self._db.transaction(immediate=True) as conn:
            interrupted = conn.execute(
                """
                SELECT id, turn_id
                FROM desktop_messages
                WHERE conversation_id = ? AND principal_id = ?
                  AND status IN (?, ?)
                ORDER BY sequence ASC
                """,
                (
                    conversation_id,
                    owner,
                    MessageStatus.PENDING.value,
                    MessageStatus.STREAMING.value,
                ),
            ).fetchall()

            for row in interrupted:
                conn.execute(
                    """
                    UPDATE desktop_messages
                    SET status = ?,
                        error = CASE WHEN error = '' THEN ? ELSE error END,
                        updated_at = ?
                    WHERE id = ? AND conversation_id = ? AND principal_id = ?
                    """,
                    (
                        MessageStatus.CANCELLED.value,
                        _INTERRUPTED_ERROR,
                        now,
                        row["id"],
                        conversation_id,
                        owner,
                    ),
                )

            projection_update = conn.execute(
                """
                UPDATE desktop_symbolic_projections
                SET outcome = 'interrupted',
                    projection_generation = projection_generation + 1,
                    updated_at = ?
                WHERE conversation_id = ? AND principal_id = ?
                  AND outcome = 'pending'
                """,
                (now, conversation_id, owner),
            )
            if not interrupted and projection_update.rowcount == 0:
                return

            conn.execute(
                """
                UPDATE desktop_conversations
                SET updated_at = ?
                WHERE id = ? AND principal_id = ?
                """,
                (now, conversation_id, owner),
            )

    def load_state(self, conversation_id: str) -> ConversationState:
        """Load durable history and recover work that cannot still be live.

        Runtime turn ownership is process-local to ``RuntimeHost``. If Zara is
        constructing a fresh ``ConversationState`` from SQLite, a previously
        persisted pending/streaming row cannot represent a live turn in this
        service instance. Recover canonical messages and any pending symbolic
        projection atomically instead of restoring a phantom active turn or a
        projection that could still accept a callback from the dead runtime.
        """
        conversation = self.get_conversation(conversation_id)
        if conversation is None:
            raise KeyError(conversation_id)
        self._recover_interrupted_turns(conversation_id)
        messages = self.load_messages(conversation_id)
        conversation = self.get_conversation(conversation_id)
        assert conversation is not None
        return ConversationState(
            conversation=conversation,
            messages=messages,
            active_turn_id=None,
        )


__all__ = ["ConversationStore"]
