"""File-backed chat export: additive durable org/json serialization of chats.

One conversation renders to per-conversation files in the configured local
data dir (project ``.zara/chats/`` and/or global ``~/.zarathushtra/chats/``),
config-selected through the ``[chats]`` section and disabled by default:
``enabled = false`` means no files, no stores, no hooks. The SQLite
ConversationStore stays the runtime source of truth; these files are a
write-through durable export whose lossless JSON sidecar is the documented
recovery path when the store is unavailable (issue #486). Import backfill
writes through the same store (issue #541) — there is no second chat store.
"""

from __future__ import annotations

import json
import logging
import os
import re
import tempfile
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path
from typing import Any, Mapping, Optional, Sequence

logger = logging.getLogger(__name__)

CHAT_EXPORT_SCHEMA = "zara-chat-export/1"
MAX_EXPORT_MESSAGES = 500

MODES = ("org+json", "org", "json")
SCOPES = ("project", "global", "both")

DEFAULT_MODE = "org+json"
DEFAULT_SCOPE = "project"


class ChatExportConfig:
    """Validated ``[chats]`` configuration."""

    def __init__(self, *, enabled: bool, mode: str, scope: str) -> None:
        self.enabled = enabled
        self.mode = mode
        self.scope = scope

    @classmethod
    def from_section(cls, section: Any) -> "ChatExportConfig":
        if not isinstance(section, Mapping):
            raise ValueError("[chats] must be a TOML table")
        enabled = section.get("enabled", False)
        if not isinstance(enabled, bool):
            raise ValueError("chats.enabled must be true or false")
        mode = section.get("mode", DEFAULT_MODE)
        scope = section.get("scope", DEFAULT_SCOPE)
        if mode not in MODES:
            raise ValueError(f"chats.mode must be one of {MODES}")
        if scope not in SCOPES:
            raise ValueError(f"chats.scope must be one of {SCOPES}")
        if not enabled:
            return cls(enabled=False, mode=mode, scope=scope)
        return cls(enabled=True, mode=mode, scope=scope)

    @property
    def wants_org(self) -> bool:
        return self.mode in ("org+json", "org")

    @property
    def wants_json(self) -> bool:
        return self.mode in ("org+json", "json")


def default_global_root() -> Path:
    return Path.home() / ".zarathushtra" / "chats"


def resolve_export_roots(
    config: ChatExportConfig,
    *,
    project_root: Optional[Path] = None,
    global_root: Optional[Path] = None,
) -> tuple[Path, ...]:
    """Resolve the configured scope into concrete chat directories.

    A configured project scope falls back to the global root when no active
    project root is known (the issue's "project roots honored with global
    fallback" convention), so enabling the export never silently drops writes.
    """

    resolved_global = Path(global_root) if global_root else default_global_root()
    resolved_project = (
        Path(project_root) / ".zara" / "chats" if project_root else None
    )
    roots: list[Path] = []
    if config.scope in ("project", "both") and resolved_project is not None:
        roots.append(resolved_project)
    if config.scope in ("global", "both") or not roots:
        roots.append(resolved_global)
    return tuple(roots)


@dataclass(frozen=True)
class ChatExportConversation:
    """Lossless projection of one conversation, in the shape the store persists.

    ``conversation`` carries the desktop_conversations row, ``messages`` the
    desktop_messages rows, and ``symbolic`` the per-conversation symbolic
    projection payload. Imported records (#541) carry no message rows: their
    normalized content is the ``gist`` plus a ``provenance`` header.
    """

    conversation: dict[str, Any]
    messages: tuple[dict[str, Any], ...] = ()
    symbolic: Optional[dict[str, Any]] = None
    provenance: Optional[dict[str, Any]] = None
    gist: Optional[str] = None
    msg_counts: Optional[dict[str, int]] = None


def _plain(value: Any) -> str:
    if value is None:
        return ""
    return str(value)


def _escape_org_line(line: str) -> str:
    if line.startswith(("*", "#", ":")):
        return f" {line}"
    return line


def _org_properties(properties: Sequence[tuple[str, Any]]) -> str:
    rendered = ["  :PROPERTIES:"]
    for name, value in properties:
        text = _plain(value).replace("\n", " ").strip()
        if text:
            rendered.append(f"  :{name}: {text}")
    rendered.append("  :END:")
    return "\n".join(rendered)


def render_org(snapshot: ChatExportConversation, window: Mapping[str, Any]) -> str:
    """Render one conversation as a rich Org file (human/grep/diff view)."""

    conversation = snapshot.conversation
    title = " ".join(_plain(conversation.get("title", "")).split()) or _plain(
        conversation.get("id", "conversation")
    )
    lines = [f"* {title}"]
    properties: list[tuple[str, Any]] = [
        ("ID", conversation.get("id", "")),
        ("STARTED", conversation.get("created_at", "")),
        ("UPDATED", conversation.get("updated_at", "")),
        ("PRINCIPAL", conversation.get("principal_id", "")),
        ("PROVIDER", conversation.get("provider", "")),
        ("MODEL", conversation.get("model", "")),
    ]
    provenance = snapshot.provenance
    if provenance is not None:
        properties.append(("SOURCE", f"import:{provenance.get('source', '')}"))
        properties.append(("EXPORT_SHA", provenance.get("export_sha", "")))
    else:
        properties.append(("SOURCE", "chat"))
    lines.append(_org_properties(properties))

    older_parts = int(window.get("older_parts", 0))
    if older_parts:
        conversation_id = _plain(conversation.get("id", ""))
        names = ", ".join(
            f"{conversation_id}.part{index:04d}.org" for index in range(older_parts)
        )
        lines.append("")
        lines.append(f"Older turns: {names}")

    if snapshot.gist is not None:
        lines.append("")
        lines.append("** Gist")
        lines.append("")
        for line in snapshot.gist.splitlines() or [""]:
            lines.append(_escape_org_line(line))

    for message in snapshot.messages:
        lines.append("")
        lines.append(
            f"** [{_plain(message.get('created_at', ''))}] "
            f"{_plain(message.get('role', 'system'))}"
        )
        lines.append(
            _org_properties(
                (
                    ("MESSAGE_ID", message.get("id", "")),
                    ("SEQUENCE", message.get("sequence", 0)),
                    ("TURN_ID", message.get("turn_id", "")),
                    ("STATUS", message.get("status", "")),
                    ("TOOL_RUN_ID", message.get("tool_run_id", "")),
                )
            )
        )
        lines.append("")
        for line in _plain(message.get("content", "")).splitlines():
            lines.append(_escape_org_line(line))

    symbolic = snapshot.symbolic
    if symbolic is not None:
        lines.append("")
        lines.append(
            f"** Symbolic projection [{_plain(symbolic.get('updated_at', ''))}]"
        )
        lines.append(
            _org_properties(
                (
                    ("TURN_ID", symbolic.get("turn_id", "")),
                    ("OUTCOME", symbolic.get("outcome", "")),
                    ("DIALOGUE_ACT", symbolic.get("dialogue_act", "")),
                    (
                        "PROJECTION_GENERATION",
                        symbolic.get("projection_generation", ""),
                    ),
                )
            )
        )

    return "\n".join(lines) + "\n"


def _window(
    chunk: Sequence[Mapping[str, Any]], total_messages: int, older_parts: int
) -> dict[str, Any]:
    first = int(chunk[0]["sequence"]) if chunk else 0
    last = int(chunk[-1]["sequence"]) if chunk else 0
    return {
        "first_sequence": first,
        "last_sequence": last,
        "total_messages": total_messages,
        "older_parts": older_parts,
    }


def _sidecar(
    snapshot: ChatExportConversation, window: Mapping[str, Any]
) -> dict[str, Any]:
    return {
        "schema": CHAT_EXPORT_SCHEMA,
        "conversation": dict(snapshot.conversation),
        "messages": [dict(message) for message in snapshot.messages],
        "symbolic": snapshot.symbolic,
        "provenance": snapshot.provenance,
        "gist": snapshot.gist,
        "msg_counts": snapshot.msg_counts,
        "window": dict(window),
        "exported_at": "",
    }


def render_json(snapshot: ChatExportConversation, window: Mapping[str, Any]) -> str:
    """Render the lossless machine sidecar for one conversation."""

    return json.dumps(
        _sidecar(snapshot, window), ensure_ascii=False, sort_keys=True, indent=1
    ) + "\n"


def _partition(
    messages: Sequence[Mapping[str, Any]],
) -> tuple[tuple[dict[str, Any], ...], ...]:
    chunked = [
        list(messages[start : start + MAX_EXPORT_MESSAGES])
        for start in range(0, len(messages), MAX_EXPORT_MESSAGES)
    ]
    if not chunked:
        chunked = [[]]
    active = chunked[-1]
    older = chunked[:-1]
    return tuple(tuple(chunk) for chunk in older) + (tuple(active),)


class ChatExportStore:
    """Bounded, atomic, private per-conversation export files under roots."""

    def __init__(
        self,
        roots: Sequence[Path],
        *,
        write_org: bool,
        write_json: bool,
    ) -> None:
        self._roots = tuple(Path(root) for root in roots)
        for root in self._roots:
            root.mkdir(mode=0o700, parents=True, exist_ok=True)
            os.chmod(root, 0o700)
        self._write_org = write_org
        self._write_json = write_json

    def export(self, snapshot: ChatExportConversation) -> None:
        conversation_id = _plain(snapshot.conversation.get("id", "")).strip()
        if not conversation_id or "/" in conversation_id or "\\" in conversation_id:
            raise ValueError("conversation id must be a safe file token")
        for root in self._roots:
            self._export_into(root, conversation_id, snapshot)

    def _export_into(
        self, root: Path, conversation_id: str, snapshot: ChatExportConversation
    ) -> None:
        parts = _partition(snapshot.messages)
        older_parts = len(parts) - 1
        total_messages = len(snapshot.messages)
        for index, chunk in enumerate(parts):
            is_active = index == len(parts) - 1
            part_window = _window(chunk, total_messages, older_parts)
            part_snapshot = ChatExportConversation(
                conversation=snapshot.conversation,
                messages=chunk,
                symbolic=snapshot.symbolic if is_active else None,
                provenance=snapshot.provenance,
                gist=snapshot.gist,
                msg_counts=snapshot.msg_counts,
            )
            if is_active:
                org_target = f"{conversation_id}.org"
                json_target = f"{conversation_id}.json"
            else:
                org_target = f"{conversation_id}.part{index:04d}.org"
                json_target = f"{conversation_id}.part{index:04d}.json"
            if self._write_org:
                self._write_if_changed(
                    root / org_target, render_org(part_snapshot, part_window)
                )
            if self._write_json:
                self._write_if_changed(
                    root / json_target, render_json(part_snapshot, part_window)
                )

    @staticmethod
    def _write_if_changed(path: Path, text: str) -> None:
        try:
            if path.read_text(encoding="utf-8") == text:
                return
        except (OSError, UnicodeError):
            pass
        ChatExportStore._atomic_write(path, text)

    @staticmethod
    def _atomic_write(path: Path, text: str) -> None:
        path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
        os.chmod(path.parent, 0o700)
        handle, temp_name = tempfile.mkstemp(
            dir=str(path.parent), prefix=".chat-export-", suffix=".tmp"
        )
        temp_path = Path(temp_name)
        try:
            with os.fdopen(handle, "w", encoding="utf-8") as stream:
                stream.write(text)
                stream.flush()
            os.chmod(temp_path, 0o600)
            os.replace(temp_path, path)
        except BaseException:
            temp_path.unlink(missing_ok=True)
            raise


def bind_live_chat_export(
    conversation_store: Any,
    config: Any,
    *,
    project_root: Optional[Path] = None,
    global_root: Optional[Path] = None,
) -> Optional[ChatExportStore]:
    """Bind a config-gated chat export seam to a conversation store (never raises).

    Accepts a ``[chats]`` mapping or a ready :class:`ChatExportConfig`. A
    disabled configuration binds nothing and constructs nothing: the store
    runs exactly as before with zero file writes. Any binding failure is
    logged without chat content and leaves the store unbound.
    """

    if isinstance(config, Mapping):
        try:
            config = ChatExportConfig.from_section(config)
        except ValueError as error:
            logger.warning("[ChatExport] live chat export unavailable: %s", error)
            return None
    if not isinstance(config, ChatExportConfig) or not config.enabled:
        return None
    try:
        roots = resolve_export_roots(
            config, project_root=project_root, global_root=global_root
        )
        exporter = ChatExportStore(
            roots, write_org=config.wants_org, write_json=config.wants_json
        )
        conversation_store.bind_chat_export(exporter)
    except Exception as error:
        logger.warning("[ChatExport] live chat export unavailable: %s", error)
        return None
    return exporter


def _imported_timestamp(value: Any) -> Optional[str]:
    if isinstance(value, datetime):
        return value.isoformat()
    if isinstance(value, str) and value.strip():
        return value
    return None


def _imported_snapshot(record: Any, principal_id: str) -> ChatExportConversation:
    """Project one imported chat record onto the #486 export store.

    The normalized import contract carries the gist, per-role message
    counts, provenance, and the conversation's real timestamps — the
    archive itself stays the archive-faithful source behind the importer's
    fetch. Dates are never fabricated: an undated record exports with null
    timestamps and no STARTED/UPDATED properties.
    """

    provenance = getattr(record, "provenance", None) or {}
    source = str(getattr(record, "source", "") or "")
    model_era = str(getattr(record, "model_era", "") or "")
    header = {
        "origin": "import",
        "source": source,
        "export_sha": str(provenance.get("export_sha", "") or ""),
        "conversation_id": str(getattr(record, "conversation_id", "") or ""),
        "record_kind": str(provenance.get("record_kind", "") or ""),
        "memory_scope": str(getattr(record, "memory_scope", "") or ""),
        "confidence": str(getattr(record, "confidence", "") or ""),
        "is_do_not_remember": str(
            bool(getattr(record, "is_do_not_remember", False))
        ),
        "model_era": model_era,
    }
    msg_counts = dict(getattr(record, "msg_counts", None) or {})
    return ChatExportConversation(
        conversation={
            "id": str(getattr(record, "conversation_id", "") or ""),
            "title": str(getattr(record, "title", "") or ""),
            "created_at": _imported_timestamp(getattr(record, "created", None)),
            "updated_at": _imported_timestamp(getattr(record, "updated", None)),
            "provider": "",
            "model": model_era,
            "principal_id": principal_id,
        },
        messages=(),
        symbolic=None,
        provenance=header,
        gist=getattr(record, "gist", "") or None,
        msg_counts=msg_counts or None,
    )


class ChatImportBackfill:
    """Write imported conversations into the #486 file-backed chat store.

    The same export store, modes, roots, and privacy rules as live chats —
    imports become first-class citizens instead of vector-index gists only
    (issue #541). This class is honest: it raises on failure; the memory
    seam wraps it best-effort so an export outage never breaks an import.
    """

    def __init__(self, export: ChatExportStore, *, principal_id: str = "") -> None:
        self._export = export
        self._principal_id = principal_id

    def record_imported(self, record: Any, memory_id: Optional[str] = None) -> None:
        self._export.export(_imported_snapshot(record, self._principal_id))


def build_chat_backfill(
    section: Any,
    *,
    principal_id: str = "",
    project_root: Optional[Path] = None,
    global_root: Optional[Path] = None,
) -> Optional[ChatImportBackfill]:
    """Build the import backfill writer from a [chats] section (never raises).

    A disabled or invalid configuration builds nothing: imports then land
    exactly as before, as gists only.
    """

    try:
        config = (
            section
            if isinstance(section, ChatExportConfig)
            else ChatExportConfig.from_section(section)
        )
        if not config.enabled:
            return None
        roots = resolve_export_roots(
            config, project_root=project_root, global_root=global_root
        )
        store = ChatExportStore(
            roots, write_org=config.wants_org, write_json=config.wants_json
        )
        return ChatImportBackfill(store, principal_id=principal_id)
    except Exception as error:
        logger.warning("[ChatExport] import backfill unavailable: %s", error)
        return None
