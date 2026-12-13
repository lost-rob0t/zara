"""File-backed chat record seam addressed per principal/device.

One JSON record per conversation under a per-principal directory, additive to
the SQLite ConversationStore, so a connected peer can list and read another
device's chats over ZARA/1 (issue #569). Records are private by default
(0700 directories, 0600 files), bounded, and auditable: a record never lists
under a principal other than the one written inside it.
"""

from __future__ import annotations

import json
import logging
import os
import re
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, List, Optional

logger = logging.getLogger(__name__)

MAX_CHAT_MESSAGES = 500
MAX_CHAT_MESSAGE_CHARS = 8192
MAX_CHAT_LIST = 200
DEFAULT_CHAT_LIST_LIMIT = 50
_CONVERSATION_ID_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$")
_CHAT_ROLES = frozenset({"user", "assistant", "tool", "system"})


class ChatRecordError(RuntimeError):
    """Raised when a chat record cannot be stored or read safely."""


@dataclass(frozen=True)
class ChatMessage:
    role: str
    text: str
    timestamp: str

    def __post_init__(self) -> None:
        if self.role not in _CHAT_ROLES:
            raise ValueError("chat message role must be user, assistant, tool, or system")
        if not isinstance(self.text, str) or not self.text:
            raise ValueError("chat message text must be a non-empty string")
        if len(self.text) > MAX_CHAT_MESSAGE_CHARS:
            raise ValueError("chat message text exceeds the bounded length")
        if not isinstance(self.timestamp, str) or not self.timestamp:
            raise ValueError("chat message timestamp must be a non-empty string")


@dataclass(frozen=True)
class ChatSummary:
    conversation_id: str
    title: str
    principal_id: str
    device_id: str
    started_at: str
    updated_at: str
    message_count: int


@dataclass(frozen=True)
class ChatRecord:
    conversation_id: str
    title: str
    principal_id: str
    device_id: str
    started_at: str
    updated_at: str
    messages: tuple[ChatMessage, ...]

    def __post_init__(self) -> None:
        for name in ("conversation_id", "title", "principal_id", "device_id", "started_at", "updated_at"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"chat record {name} must be a non-empty string")
        if not _CONVERSATION_ID_RE.fullmatch(self.conversation_id):
            raise ValueError("chat record conversation_id must be a safe bounded token")
        if len(self.messages) > MAX_CHAT_MESSAGES:
            raise ValueError("chat record exceeds the bounded message count")

    @property
    def message_count(self) -> int:
        return len(self.messages)

    def summary(self) -> ChatSummary:
        return ChatSummary(
            conversation_id=self.conversation_id,
            title=self.title,
            principal_id=self.principal_id,
            device_id=self.device_id,
            started_at=self.started_at,
            updated_at=self.updated_at,
            message_count=len(self.messages),
        )


def project_conversation(
    store,
    conversation_id: str,
    *,
    device_id: str,
) -> ChatRecord:
    """Project one ConversationStore conversation onto the file-backed seam."""

    from zara.desktop.conversation.models import MessageRole

    state = store.load_state(conversation_id)
    if state is None:
        raise ValueError(f"conversation not found: {conversation_id}")
    record = state.conversation
    messages = tuple(
        ChatMessage(
            role=message.role.value
            if isinstance(message.role, MessageRole)
            else str(message.role),
            text=message.content,
            timestamp=message.updated_at,
        )
        for message in state.messages
    )
    return ChatRecord(
        conversation_id=record.id,
        title=record.title,
        principal_id=store.storage_principal_id,
        device_id=device_id,
        started_at=record.created_at,
        updated_at=record.updated_at,
        messages=messages,
    )


def _principal_digest(principal_id: str) -> str:
    import hashlib

    return hashlib.blake2s(principal_id.encode("utf-8"), digest_size=8).hexdigest()


def default_chat_record_root() -> Path:
    """Canonical private data root for the chat record seam."""

    data_home = os.environ.get("XDG_DATA_HOME") or str(
        Path.home() / ".local" / "share"
    )
    return Path(data_home) / "zarathushtra" / "chats"


def _local_device_id() -> str:
    import socket

    hostname = (socket.gethostname() or "").strip()
    sanitized = re.sub(r"[^A-Za-z0-9._-]", "-", hostname).strip("-.")
    return sanitized or "local"


class ChatRecordStore:
    """File-backed chat records under one root, addressed per principal."""

    def __init__(self, root: Path | str, *, device_id: Optional[str] = None) -> None:
        self._root = Path(root)
        self._root.mkdir(mode=0o700, parents=True, exist_ok=True)
        self._device_id = (device_id or _local_device_id()).strip() or "local"

    @property
    def root(self) -> Path:
        return self._root

    @property
    def device_id(self) -> str:
        return self._device_id

    def record_conversation(
        self, conversation_store, conversation_id: str
    ) -> Optional[ChatRecord]:
        """Project one conversation-store conversation into the seam (best-effort)."""

        try:
            record = project_conversation(
                conversation_store, conversation_id, device_id=self._device_id
            )
            if not self._unchanged_projection(record):
                self.save(record)
        except Exception as error:
            logger.warning(
                "[ChatRecordStore] could not project conversation %s: %s",
                conversation_id,
                error,
            )
            return None
        return record

    def reconcile(
        self, conversation_store, *, limit: int = MAX_CHAT_LIST
    ) -> int:
        """Project the most recently updated conversations into the seam."""

        try:
            records = conversation_store.list_conversations(limit=limit)
        except Exception as error:
            logger.warning(
                "[ChatRecordStore] conversation reconciliation failed: %s", error
            )
            return 0
        projected = 0
        for record in records:
            if self.record_conversation(conversation_store, record.id) is not None:
                projected += 1
        return projected

    def _principal_dir(self, principal_id: str) -> Path:
        if not isinstance(principal_id, str) or not principal_id.strip():
            raise ValueError("principal_id must be a non-empty string")
        path = self._root / _principal_digest(principal_id)
        path.mkdir(mode=0o700, parents=True, exist_ok=True)
        return path

    def _record_path(self, principal_id: str, conversation_id: str) -> Path:
        if not isinstance(conversation_id, str) or not _CONVERSATION_ID_RE.fullmatch(
            conversation_id
        ):
            raise ChatRecordError("conversation_id must be a safe bounded token")
        return self._principal_dir(principal_id) / f"{conversation_id}.json"

    def save(self, record: ChatRecord) -> None:
        if not isinstance(record, ChatRecord):
            raise TypeError("chat record store saves ChatRecord instances")
        path = self._record_path(record.principal_id, record.conversation_id)
        payload = {
            "conversation_id": record.conversation_id,
            "title": record.title,
            "principal_id": record.principal_id,
            "device_id": record.device_id,
            "started_at": record.started_at,
            "updated_at": record.updated_at,
            "messages": [
                {
                    "role": message.role,
                    "text": message.text,
                    "timestamp": message.timestamp,
                }
                for message in record.messages
            ],
        }
        self._atomic_write(path, payload)

    @staticmethod
    def _atomic_write(path: Path, payload: Dict[str, Any]) -> None:
        # Chat records are a rebuildable projection of the ConversationStore,
        # which owns durability: a lost projection write self-heals on the
        # next reconcile, and per-record fsync on the runtime loop thread
        # stalls the runtime under I/O contention (issue #383).
        handle, temp_name = tempfile.mkstemp(
            dir=str(path.parent), prefix=".chat-", suffix=".tmp"
        )
        temp_path = Path(temp_name)
        try:
            with os.fdopen(handle, "w", encoding="utf-8") as stream:
                json.dump(payload, stream, ensure_ascii=False, sort_keys=True)
                stream.flush()
            os.chmod(temp_path, 0o600)
            os.replace(temp_path, path)
        except BaseException:
            temp_path.unlink(missing_ok=True)
            raise

    def _unchanged_projection(self, record: ChatRecord) -> bool:
        """True when the seam already holds exactly this projection."""

        try:
            existing = self._load(
                self._record_path(record.principal_id, record.conversation_id)
            )
        except (ChatRecordError, OSError):
            return False
        return (
            existing.conversation_id == record.conversation_id
            and existing.principal_id == record.principal_id
            and existing.device_id == record.device_id
            and existing.title == record.title
            and existing.started_at == record.started_at
            and existing.updated_at == record.updated_at
            and existing.message_count == record.message_count
        )

    def list_chats(
        self,
        principal_id: Optional[str] = None,
        device_id: Optional[str] = None,
        limit: int = DEFAULT_CHAT_LIST_LIMIT,
    ) -> List[ChatSummary]:
        if type(limit) is not int or not 1 <= limit <= MAX_CHAT_LIST:
            raise ValueError(f"limit must be between 1 and {MAX_CHAT_LIST}")
        return self._matching_summaries(principal_id, device_id)[:limit]

    def count_chats(
        self,
        principal_id: Optional[str] = None,
        device_id: Optional[str] = None,
    ) -> int:
        return len(self._matching_summaries(principal_id, device_id))

    def _matching_summaries(
        self,
        principal_id: Optional[str],
        device_id: Optional[str],
    ) -> List[ChatSummary]:
        directories = (
            [self._principal_dir(principal_id)]
            if principal_id is not None
            else self._chat_directories()
        )
        summaries: List[ChatSummary] = []
        for directory in directories:
            for path in sorted(directory.glob("*.json")):
                try:
                    record = self._load(path)
                except (ChatRecordError, OSError) as error:
                    logger.warning(
                        "[ChatRecordStore] skipping unreadable chat record %s: %s",
                        path.name,
                        error,
                    )
                    continue
                if principal_id is not None:
                    if record.principal_id != principal_id:
                        logger.warning(
                            "[ChatRecordStore] skipping foreign chat record %s "
                            "in principal %s listing",
                            path.name,
                            principal_id,
                        )
                        continue
                elif not self._known_principal(record.principal_id, directory):
                    continue
                if device_id is not None and record.device_id != device_id:
                    continue
                summaries.append(record.summary())
        summaries.sort(key=lambda item: item.updated_at, reverse=True)
        return summaries

    def _chat_directories(self) -> List[Path]:
        return [
            child
            for child in sorted(self._root.iterdir())
            if child.is_dir()
        ]

    @staticmethod
    def _known_principal(principal_id: str, directory: Path) -> bool:
        return directory == directory.parent / _principal_digest(principal_id)

    def read(
        self, conversation_id: str, *, principal_id: str
    ) -> Optional[ChatRecord]:
        path = self._record_path(principal_id, conversation_id)
        if not path.exists():
            return None
        record = self._load(path)
        if record.principal_id != principal_id:
            raise ChatRecordError(
                "chat record does not belong to the addressed principal"
            )
        if record.conversation_id != conversation_id:
            raise ChatRecordError(
                "chat record does not match the addressed conversation id"
            )
        return record

    def read_any(self, conversation_id: str) -> Optional[ChatRecord]:
        """Read one chat record regardless of owning principal (peer serving)."""

        if not isinstance(conversation_id, str) or not _CONVERSATION_ID_RE.fullmatch(
            conversation_id
        ):
            raise ChatRecordError("conversation_id must be a safe bounded token")
        matches: List[ChatRecord] = []
        for directory in self._chat_directories():
            path = directory / f"{conversation_id}.json"
            if not path.exists():
                continue
            record = self._load(path)
            if record.conversation_id != conversation_id:
                raise ChatRecordError(
                    "chat record does not match the addressed conversation id"
                )
            matches.append(record)
        if not matches:
            return None
        if len(matches) > 1:
            raise ChatRecordError(
                "chat record is ambiguous across principals; address it per principal"
            )
        return matches[0]

    @staticmethod
    def _load(path: Path) -> ChatRecord:
        try:
            payload = json.loads(path.read_text(encoding="utf-8"))
        except (json.JSONDecodeError, UnicodeError) as error:
            raise ChatRecordError(f"chat record is not valid JSON: {error}") from error
        if not isinstance(payload, dict):
            raise ChatRecordError("chat record must be a JSON object")
        try:
            messages = tuple(
                ChatMessage(
                    role=message["role"],
                    text=message["text"],
                    timestamp=message["timestamp"],
                )
                for message in payload["messages"]
            )
            return ChatRecord(
                conversation_id=payload["conversation_id"],
                title=payload["title"],
                principal_id=payload["principal_id"],
                device_id=payload["device_id"],
                started_at=payload["started_at"],
                updated_at=payload["updated_at"],
                messages=messages,
            )
        except KeyError as error:
            raise ChatRecordError(f"chat record is missing {error}") from error
        except (TypeError, ValueError) as error:
            raise ChatRecordError(f"chat record is invalid: {error}") from error


def bind_live_chat_records(
    conversation_store, *, root: Optional[Path | str] = None
) -> Optional[ChatRecordStore]:
    """Bind a best-effort chat record seam to a conversation store (never raises)."""

    try:
        store = ChatRecordStore(root or default_chat_record_root())
        conversation_store.bind_chat_records(store)
    except Exception as error:
        logger.warning("[ChatRecordStore] live chat records unavailable: %s", error)
        return None
    return store
