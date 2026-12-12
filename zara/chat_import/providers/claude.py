"""Claude provider — claude.ai "Export data" archives.

The export is delivered as a zip (conversations.json, projects.json,
users.json); users frequently re-zip the extracted contents under one
wrapping folder, and newer accounts receive a manifest plus one zip per
category whose conversations part is itself a raw zip with
conversations.json at its root. Both layouts are handled the same bounded
way: entries are located by basename over the zip central directory —
never by full extraction — and the first matching entry in central-
directory order wins when names repeat.

Detection reads entry names plus a bounded 256 KiB fingerprint of
conversations.json from the central directory. The fingerprint vetoes the
unambiguous ChatGPT shape (``mapping`` and ``current_node`` together) with
0.0. When neither shape's markers appear within the bound (an empty or
shapeless list), the name evidence stands because there is no ChatGPT
structure to veto. The sharded ChatGPT layout has no conversations.json
anchor at all and is rejected on names alone. parse() re-applies the same
bounded veto before reading any payload and raises ValueError for
ChatGPT-shaped archives, so a misdetected path can never yield silently
empty results.

Parsing honors the export's flat chat_messages list in order:

- Text: a present ``content`` list is authoritative — only type ``text``
  blocks contribute prose; thinking, tool_use, tool_result, and any other
  block type are skipped without dropping the conversation. The flat
  ``text`` field is the fallback when ``content`` is absent or not a list,
  because real exports render unserializable blocks into it as fenced
  placeholder sentences that must never leak into gists. Dangling or
  half-finished turns are preserved as-is.
- Roles: msg_counts keeps the export's own human/assistant vocabulary;
  gist turns normalize human to user so the shared distillation contract
  applies unchanged.
- Timestamps: conversation created_at/updated_at are ISO 8601; timezone
  offsets are preserved as-is. Missing, null, or malformed values stay
  None — dates are never fabricated, and the interface's undated
  confidence damping applies.
- model_era: most exports carry no model info; a conversation-level
  ``model`` string is used verbatim when present, else None.
- users.json and any other unneeded entries are never read.

projects.json becomes importable context records: one record per project
(description + instructions as the gist, conversation_id = project uuid)
and one record per knowledge doc (gist = doc title + content,
conversation_id = the documented composite ``<project uuid>:<index>``).
All context records carry provenance ``record_kind = "project_context"``
while conversations carry ``record_kind = "conversation"`` — that
provenance entry is the documented convention consumers use to tell
context records apart from conversations. Instructions are read from
``prompt_template`` with the ``project_instructions`` spelling tolerated
as an alias. Conversation-level ``summary`` fields are ignored on purpose:
second-hand summaries are out of scope for this provider.
"""

from __future__ import annotations

import hashlib
import json
import os
import zipfile
from datetime import datetime
from typing import Dict, Iterator, List, Optional, Tuple

from zara.chat_import.digest import GistTurn, distill_gist, export_sha
from zara.chat_import.record import ChatRecord

PROVIDER_ID = "claude"
EXPORT_FORMAT_VERSION = "v1"

CONVERSATIONS_NAMES = ("conversations.json", "chat_conversations.json")
PROJECTS_NAME = "projects.json"

RECORD_KIND_CONVERSATION = "conversation"
RECORD_KIND_PROJECT_CONTEXT = "project_context"

UNTITLED_FALLBACK = "(untitled)"

_CHATGPT_MARKERS = (b'"mapping"', b'"current_node"')
_FINGERPRINT_BYTES = 256 * 1024
_EXPORT_SHA_CHUNK_BYTES = 1024 * 1024

_INSTRUCTIONS_KEYS = ("prompt_template", "project_instructions")
_GIST_ROLES = ("user", "assistant")


def _entry_basename(entry_name: str) -> str:
    return entry_name.rsplit("/", 1)[-1]


def _find_entry(names: List[str], targets: Tuple[str, ...]) -> Optional[str]:
    for name in names:
        if _entry_basename(name) in targets:
            return name
    return None


def _confidence(basenames: List[str], blob: bytes) -> float:
    if _chatgpt_shaped(blob):
        return 0.0
    if PROJECTS_NAME in basenames:
        return 1.0
    return 0.9


def _chatgpt_shaped(blob: bytes) -> bool:
    return all(marker in blob for marker in _CHATGPT_MARKERS)


def _iso_datetime(value: object) -> Optional[datetime]:
    if not isinstance(value, str) or not value.strip():
        return None
    try:
        return datetime.fromisoformat(value.strip())
    except ValueError:
        return None


def _record_title(raw_title: object) -> str:
    title = raw_title.strip() if isinstance(raw_title, str) else ""
    return title or UNTITLED_FALLBACK


def _chat_messages(conversation: Dict[str, object]) -> List[dict]:
    messages = conversation.get("chat_messages")
    if not isinstance(messages, list):
        return []
    return [message for message in messages if isinstance(message, dict)]


def _message_text(message: dict) -> str:
    content = message.get("content")
    if isinstance(content, list):
        return "\n".join(
            block["text"]
            for block in content
            if isinstance(block, dict)
            and block.get("type") == "text"
            and isinstance(block.get("text"), str)
        )
    text = message.get("text")
    return text if isinstance(text, str) else ""


def _gist_turns(messages: List[dict]) -> List[GistTurn]:
    turns: List[GistTurn] = []
    for message in messages:
        role = message.get("sender")
        if role == "human":
            role = "user"
        if role not in _GIST_ROLES:
            continue
        text = _message_text(message)
        if text.strip():
            turns.append(GistTurn(role=role, text=text))
    return turns


def _role_census(messages: List[dict]) -> Dict[str, int]:
    census: Dict[str, int] = {}
    for message in messages:
        sender = message.get("sender")
        if isinstance(sender, str) and sender:
            census[sender] = census.get(sender, 0) + 1
    return census


def _model_era(conversation: Dict[str, object]) -> Optional[str]:
    model = conversation.get("model")
    if isinstance(model, str) and model:
        return model
    return None


def _directory_files(path: str) -> List[str]:
    files: List[str] = []
    for root, _dirs, names in os.walk(path):
        files.extend(os.path.join(root, name) for name in sorted(names))
    return files


def _find_file(files: List[str], targets: Tuple[str, ...]) -> Optional[str]:
    for file_path in files:
        if os.path.basename(file_path) in targets:
            return file_path
    return None


def _composite_export_sha(needed_files: List[str]) -> str:
    digest = hashlib.blake2b()
    for file_path in needed_files:
        digest.update(os.path.basename(file_path).encode("utf-8"))
        digest.update(b"\0")
        with open(file_path, "rb") as handle:
            while chunk := handle.read(_EXPORT_SHA_CHUNK_BYTES):
                digest.update(chunk)
        digest.update(b"\0")
    return digest.hexdigest()


class ClaudeProvider:
    """ChatProvider implementation for claude.ai "Export data" archives."""

    provider_id = PROVIDER_ID
    export_format_version = EXPORT_FORMAT_VERSION

    def detect(self, path: str) -> float:
        if os.path.isdir(path):
            return self._detect_directory(path)
        try:
            with open(path, "rb") as handle, zipfile.ZipFile(handle) as archive:
                names = archive.namelist()
                conversations_entry = _find_entry(names, CONVERSATIONS_NAMES)
                if conversations_entry is None:
                    return 0.0
                with archive.open(conversations_entry) as entry:
                    blob = entry.read(_FINGERPRINT_BYTES)
                return _confidence(
                    [_entry_basename(name) for name in names], blob
                )
        except (OSError, zipfile.BadZipFile, zipfile.LargeZipFile):
            return 0.0

    def parse(self, path: str) -> Iterator[ChatRecord]:
        try:
            if os.path.isdir(path):
                yield from self._parse_directory(path)
            else:
                with open(path, "rb") as handle, zipfile.ZipFile(handle) as archive:
                    yield from self._parse_zip(archive, path)
        except (OSError, zipfile.BadZipFile, zipfile.LargeZipFile) as error:
            raise ValueError(f"not a Claude export: {path!r}") from error

    def _detect_directory(self, path: str) -> float:
        files = _directory_files(path)
        conversations_path = _find_file(files, CONVERSATIONS_NAMES)
        if conversations_path is None:
            return 0.0
        try:
            with open(conversations_path, "rb") as handle:
                blob = handle.read(_FINGERPRINT_BYTES)
        except OSError:
            return 0.0
        return _confidence([os.path.basename(name) for name in files], blob)

    def _parse_zip(self, archive: zipfile.ZipFile, path: str) -> Iterator[ChatRecord]:
        names = archive.namelist()
        conversations_entry = _find_entry(names, CONVERSATIONS_NAMES)
        if conversations_entry is None:
            raise ValueError(f"not a Claude export: {path!r}")
        with archive.open(conversations_entry) as entry:
            blob = entry.read(_FINGERPRINT_BYTES)
        if _chatgpt_shaped(blob):
            raise ValueError(f"not a Claude export: {path!r}")
        digest = export_sha(path)
        with archive.open(conversations_entry) as entry:
            conversations = json.load(entry)
        yield from self._conversation_records(conversations, digest)
        projects_entry = _find_entry(names, (PROJECTS_NAME,))
        if projects_entry is not None:
            with archive.open(projects_entry) as entry:
                projects = json.load(entry)
            yield from self._project_records(projects, digest)

    def _parse_directory(self, path: str) -> Iterator[ChatRecord]:
        files = _directory_files(path)
        conversations_path = _find_file(files, CONVERSATIONS_NAMES)
        if conversations_path is None:
            raise ValueError(f"not a Claude export: {path!r}")
        with open(conversations_path, "rb") as handle:
            blob = handle.read(_FINGERPRINT_BYTES)
        if _chatgpt_shaped(blob):
            raise ValueError(f"not a Claude export: {path!r}")
        projects_path = _find_file(files, (PROJECTS_NAME,))
        needed = [conversations_path]
        if projects_path is not None:
            needed.append(projects_path)
        digest = _composite_export_sha(needed)
        with open(conversations_path, "rb") as handle:
            conversations = json.load(handle)
        yield from self._conversation_records(conversations, digest)
        if projects_path is not None:
            with open(projects_path, "rb") as handle:
                projects = json.load(handle)
            yield from self._project_records(projects, digest)

    def _conversation_records(
        self, conversations: object, digest: str
    ) -> Iterator[ChatRecord]:
        if not isinstance(conversations, list):
            return
        for conversation in conversations:
            record = self._conversation_record(conversation, digest)
            if record is not None:
                yield record

    def _conversation_record(
        self, conversation: object, digest: str
    ) -> Optional[ChatRecord]:
        if not isinstance(conversation, dict):
            return None
        conversation_id = conversation.get("uuid")
        if not isinstance(conversation_id, str) or not conversation_id:
            return None
        title = _record_title(conversation.get("name"))
        created = _iso_datetime(conversation.get("created_at"))
        updated = _iso_datetime(conversation.get("updated_at"))
        messages = _chat_messages(conversation)
        return ChatRecord(
            conversation_id=conversation_id,
            source=PROVIDER_ID,
            title=title,
            created=created,
            updated=updated,
            effective_time=created,
            gist=distill_gist(title, _gist_turns(messages)),
            model_era=_model_era(conversation),
            msg_counts=_role_census(messages),
            provenance={
                "export_sha": digest,
                "record_kind": RECORD_KIND_CONVERSATION,
            },
        )

    def _project_records(self, projects: object, digest: str) -> Iterator[ChatRecord]:
        if not isinstance(projects, list):
            return
        for project in projects:
            if not isinstance(project, dict):
                continue
            project_id = project.get("uuid")
            if not isinstance(project_id, str) or not project_id:
                continue
            yield self._project_record(project, project_id, digest)
            yield from self._doc_records(project, project_id, digest)

    def _project_record(
        self, project: Dict[str, object], project_id: str, digest: str
    ) -> ChatRecord:
        title = _record_title(project.get("name"))
        turns = [
            GistTurn(role="user", text=str_value)
            for str_value in (
                project.get(key) for key in ("description",) + _INSTRUCTIONS_KEYS
            )
            if isinstance(str_value, str) and str_value.strip()
        ]
        return ChatRecord(
            conversation_id=project_id,
            source=PROVIDER_ID,
            title=title,
            created=_iso_datetime(project.get("created_at")),
            updated=_iso_datetime(project.get("updated_at")),
            effective_time=_iso_datetime(project.get("created_at")),
            gist=distill_gist(title, turns),
            model_era=None,
            msg_counts={},
            provenance={
                "export_sha": digest,
                "record_kind": RECORD_KIND_PROJECT_CONTEXT,
            },
        )

    def _doc_records(
        self, project: Dict[str, object], project_id: str, digest: str
    ) -> Iterator[ChatRecord]:
        docs = project.get("docs")
        if not isinstance(docs, list):
            return
        project_title = _record_title(project.get("name"))
        for index, doc in enumerate(docs):
            if not isinstance(doc, dict):
                continue
            yield self._doc_record(doc, project_id, project_title, index, digest)

    def _doc_record(
        self,
        doc: Dict[str, object],
        project_id: str,
        project_title: str,
        index: int,
        digest: str,
    ) -> ChatRecord:
        doc_title = UNTITLED_FALLBACK
        for candidate in (doc.get("title"), doc.get("filename")):
            if isinstance(candidate, str) and candidate.strip():
                doc_title = candidate.strip()
                break
        content = doc.get("content")
        turns = []
        if isinstance(content, str) and content.strip():
            turns.append(GistTurn(role="user", text=content))
        return ChatRecord(
            conversation_id=f"{project_id}:{index}",
            source=PROVIDER_ID,
            title=project_title,
            created=_iso_datetime(doc.get("created_at")),
            updated=None,
            effective_time=_iso_datetime(doc.get("created_at")),
            gist=distill_gist(doc_title, turns),
            model_era=None,
            msg_counts={},
            provenance={
                "export_sha": digest,
                "record_kind": RECORD_KIND_PROJECT_CONTEXT,
            },
        )
