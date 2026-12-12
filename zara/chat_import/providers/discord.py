"""Discord export provider — DiscordChatExporter CSV pages and JSON exports.

Detects and parses the two output shapes DiscordChatExporter (DCE) really
produces, plus the merged JSON monolith users get by concatenating
per-channel exports:

- CSV: per-channel files with the canonical preamble row
  ``AuthorID,Author,Date,Content,Attachments,Reactions``; every field is
  quote-encoded. DCE partitioning splits one channel into ``<stem>.csv``,
  ``<stem> [part 2].csv``, ... — pages of a channel merge into one record.
  CSV rows carry no channel id, so channel identity derives from the file
  stem: the machine-authored ``[part N]`` marker is stripped, then the
  first 15-21 digit snowflake token (the ``%c`` template token) is the
  channel id when present, else the stripped stem is.
- JSON: per-channel root objects with ``guild``, ``channel``, ``messages``
  (and ``dateRange``/``exportedAt``/``messageCount``), or an array of such
  objects (the monolith). Channel ids come from ``channel.id``.

Contracts honored here:

- Attribution invariant: every record carries ``memory_scope="social"``.
  A message is included only when its author id is configured as an own
  author, appears in the global allow list, or in that channel's allow
  list; a channel record is emitted only when at least one message is
  included. The default (no configuration) therefore emits nothing, and
  third-party authors never enter records without explicit opt-in.
- Speaker attribution: gist turns are prefixed ``You:`` for own authors and
  ``<handle>:`` for opted-in others (handle = nickname → name → author id).
  ``msg_counts`` is a census of included messages keyed by the same roles.
- Noise: messages whose text holds no alphanumeric character (blank,
  attachment-only, emoji-only) count toward the census but never become
  gist turns; attachment names and URLs never appear in a record.
- Timestamps: DCE timestamps are offset-aware ISO; only offset-aware values
  anchor created/updated (never fabricated), undated channels keep None and
  take the seam's undated-confidence damping.
- Provenance: single files use zara.chat_import.digest.export_sha over the
  file bytes; directories use a deterministic composite blake2b (basename +
  NUL + streamed bytes + NUL, in sorted file order) over exactly the
  DCE-detected files. Detection reads only a CSV header line or a bounded
  JSON prefix — never a whole export.
"""

from __future__ import annotations

import csv
import hashlib
import json
import os
import re
from dataclasses import dataclass, field
from datetime import datetime
from typing import Dict, Iterable, Iterator, List, Mapping, Optional, Tuple

from zara.chat_import.digest import GistTurn, distill_gist, export_sha
from zara.chat_import.record import ChatRecord

PROVIDER_ID = "discord"
EXPORT_FORMAT_VERSION = "csv+json"

CSV_HEADER = "AuthorID,Author,Date,Content,Attachments,Reactions"
CSV_MIN_COLUMNS = 4
SNIFF_BYTES = 4096
EXPORT_SHA_CHUNK_BYTES = 1024 * 1024

PARTITION_MARKER_PATTERN = re.compile(r"\s+\[part \d+\]$")
SNOWFLAKE_PATTERN = re.compile(r"(?<!\d)(\d{15,21})(?!\d)")

MEMORY_SCOPE_SOCIAL = "social"
YOU_ROLE = "You"


@dataclass(frozen=True)
class _Message:
    author_id: str
    handle: str
    timestamp: Optional[datetime]
    text: str


@dataclass(frozen=True)
class _ChannelPage:
    channel_key: str
    guild_id: str = ""
    guild_name: Optional[str] = None
    channel_name: Optional[str] = None
    messages: List[_Message] = field(default_factory=list)


@dataclass
class _ChannelGroup:
    guild_id: str
    guild_name: Optional[str]
    channel_name: Optional[str]
    messages: List[_Message]


def _parse_timestamp(value: object) -> Optional[datetime]:
    if not isinstance(value, str) or not value.strip():
        return None
    try:
        parsed = datetime.fromisoformat(value.strip())
    except ValueError:
        return None
    return parsed if parsed.tzinfo is not None else None


def _optional_text(value: object) -> Optional[str]:
    if isinstance(value, str) and value.strip():
        return value
    return None


def _channel_identity(stem: str) -> str:
    stripped = PARTITION_MARKER_PATTERN.sub("", stem)
    snowflake = SNOWFLAKE_PATTERN.search(stripped)
    return snowflake.group(1) if snowflake else stripped


def _csv_page(path: str) -> _ChannelPage:
    stem = os.path.splitext(os.path.basename(path))[0]
    messages: List[_Message] = []
    with open(path, encoding="utf-8-sig", newline="") as handle:
        if handle.readline().strip() != CSV_HEADER:
            raise ValueError(f"not a Discord export: {path!r}")
        for row in csv.reader(handle):
            if len(row) < CSV_MIN_COLUMNS:
                continue
            author_id = row[0].strip()
            if not author_id:
                continue
            messages.append(
                _Message(
                    author_id=author_id,
                    handle=row[1].strip() or author_id,
                    timestamp=_parse_timestamp(row[2]),
                    text=row[3],
                )
            )
    return _ChannelPage(channel_key=_channel_identity(stem), messages=messages)


def _json_message(message: object) -> Optional[_Message]:
    if not isinstance(message, dict):
        return None
    author = message.get("author")
    author = author if isinstance(author, dict) else {}
    author_id = str(author.get("id") or "").strip()
    if not author_id:
        return None
    handle = author.get("nickname") or author.get("name") or author_id
    content = message.get("content")
    return _Message(
        author_id=author_id,
        handle=str(handle).strip() or author_id,
        timestamp=_parse_timestamp(message.get("timestamp")),
        text=content if isinstance(content, str) else "",
    )


def _json_channel_page(root: object) -> Optional[_ChannelPage]:
    if not isinstance(root, dict):
        return None
    channel = root.get("channel")
    messages = root.get("messages")
    if not isinstance(channel, dict) or not isinstance(messages, list):
        return None
    channel_key = str(channel.get("id") or "").strip()
    if not channel_key:
        return None
    guild = root.get("guild")
    guild = guild if isinstance(guild, dict) else {}
    parsed = [message for message in (_json_message(m) for m in messages) if message]
    return _ChannelPage(
        channel_key=channel_key,
        guild_id=str(guild.get("id") or "").strip(),
        guild_name=_optional_text(guild.get("name")),
        channel_name=_optional_text(channel.get("name")),
        messages=parsed,
    )


def _json_pages(payload: object) -> List[_ChannelPage]:
    roots = payload if isinstance(payload, list) else [payload]
    pages = [
        page for page in (_json_channel_page(root) for root in roots) if page
    ]
    return pages


def _load_json_pages(path: str) -> List[_ChannelPage]:
    try:
        with open(path, "rb") as handle:
            payload = json.load(handle)
    except ValueError:
        return []
    return _json_pages(payload)


def _sniff_json(head: bytes) -> bool:
    text = head.decode("utf-8", errors="replace")
    return '"channel"' in text and '"messages"' in text


def _detect_file(path: str) -> float:
    suffix = os.path.splitext(path)[1].lower()
    try:
        if suffix == ".csv":
            with open(path, encoding="utf-8-sig", newline="") as handle:
                header = handle.readline()
            return 1.0 if header.strip() == CSV_HEADER else 0.0
        if suffix == ".json":
            with open(path, "rb") as handle:
                return 0.9 if _sniff_json(handle.read(SNIFF_BYTES)) else 0.0
    except (OSError, UnicodeDecodeError):
        return 0.0
    return 0.0


def _detect_directory(path: str) -> float:
    confidence = 0.0
    for root, _dirs, files in os.walk(path):
        for name in sorted(files):
            suffix = os.path.splitext(name)[1].lower()
            if suffix not in (".csv", ".json"):
                continue
            found = _detect_file(os.path.join(root, name))
            if found > confidence:
                confidence = found
            if confidence == 1.0:
                return confidence
    return confidence


def _iter_export_files(path: str) -> Iterator[Tuple[str, str]]:
    for root, _dirs, files in os.walk(path):
        for name in sorted(files):
            suffix = os.path.splitext(name)[1].lower()
            if suffix in (".csv", ".json"):
                yield os.path.join(root, name), suffix


def _directory_pages(path: str) -> Tuple[List[_ChannelPage], List[str]]:
    pages: List[_ChannelPage] = []
    files: List[str] = []
    for file_path, suffix in _iter_export_files(path):
        if suffix == ".csv":
            try:
                pages.append(_csv_page(file_path))
            except ValueError:
                continue
        else:
            pages.extend(_load_json_pages(file_path))
        files.append(file_path)
    return pages, files


def _composite_export_sha(files: List[str]) -> str:
    digest = hashlib.blake2b()
    for file_path in files:
        digest.update(os.path.basename(file_path).encode("utf-8"))
        digest.update(b"\0")
        with open(file_path, "rb") as handle:
            while chunk := handle.read(EXPORT_SHA_CHUNK_BYTES):
                digest.update(chunk)
        digest.update(b"\0")
    return digest.hexdigest()


def _sorted_messages(messages: List[_Message]) -> List[_Message]:
    return sorted(
        messages,
        key=lambda message: (
            message.timestamp is None,
            message.timestamp or datetime.min,
        ),
    )


def _group_pages(pages: List[_ChannelPage]) -> Dict[str, _ChannelGroup]:
    groups: Dict[str, _ChannelGroup] = {}
    for page in pages:
        group = groups.get(page.channel_key)
        if group is None:
            groups[page.channel_key] = _ChannelGroup(
                guild_id=page.guild_id,
                guild_name=page.guild_name,
                channel_name=page.channel_name,
                messages=list(page.messages),
            )
            continue
        if not group.guild_id:
            group.guild_id = page.guild_id
        if group.guild_name is None:
            group.guild_name = page.guild_name
        if group.channel_name is None:
            group.channel_name = page.channel_name
        group.messages.extend(page.messages)
    for group in groups.values():
        group.messages[:] = _sorted_messages(group.messages)
    return {channel_key: groups[channel_key] for channel_key in sorted(groups)}


def _channel_title(group: _ChannelGroup, channel_key: str) -> str:
    parts = []
    if group.guild_name:
        parts.append(group.guild_name)
    parts.append(f"#{group.channel_name or channel_key}")
    return " — ".join(parts)


class DiscordProvider:
    """ChatProvider implementation for DiscordChatExporter exports."""

    provider_id = PROVIDER_ID
    export_format_version = EXPORT_FORMAT_VERSION

    def __init__(
        self,
        own_author_ids: Iterable[str] = (),
        allowed_author_ids: Iterable[str] = (),
        allowed_author_ids_by_channel: Optional[Mapping[str, Iterable[str]]] = None,
    ) -> None:
        self._own = frozenset(str(author_id) for author_id in own_author_ids)
        self._allowed_global = frozenset(
            str(author_id) for author_id in allowed_author_ids
        )
        self._allowed_by_channel = {
            str(channel_key): frozenset(str(author_id) for author_id in authors)
            for channel_key, authors in (allowed_author_ids_by_channel or {}).items()
        }

    def detect(self, path: str) -> float:
        if os.path.isdir(path):
            return _detect_directory(path)
        if os.path.isfile(path):
            return _detect_file(path)
        return 0.0

    def parse(self, path: str) -> Iterator[ChatRecord]:
        if os.path.isdir(path):
            yield from self._parse_directory(path)
            return
        try:
            yield from self._parse_file(path)
        except (OSError, UnicodeDecodeError) as error:
            raise ValueError(f"not a Discord export: {path!r}") from error

    def _parse_file(self, path: str) -> Iterator[ChatRecord]:
        suffix = os.path.splitext(path)[1].lower()
        if suffix == ".csv":
            pages = [_csv_page(path)]
        elif suffix == ".json":
            try:
                with open(path, "rb") as handle:
                    payload = json.load(handle)
            except ValueError as error:
                raise ValueError(f"not a Discord export: {path!r}") from error
            pages = _json_pages(payload)
            if not pages:
                raise ValueError(f"not a Discord export: {path!r}")
        else:
            raise ValueError(f"not a Discord export: {path!r}")
        digest = export_sha(path)
        for channel_key, group in _group_pages(pages).items():
            record = self._record(channel_key, group, digest)
            if record is not None:
                yield record

    def _parse_directory(self, path: str) -> Iterator[ChatRecord]:
        pages, files = _directory_pages(path)
        if not files:
            raise ValueError(f"not a Discord export: {path!r}")
        digest = _composite_export_sha(files)
        for channel_key, group in _group_pages(pages).items():
            record = self._record(channel_key, group, digest)
            if record is not None:
                yield record

    def _included_messages(
        self, channel_key: str, messages: List[_Message]
    ) -> List[_Message]:
        allowed = self._allowed_global | self._allowed_by_channel.get(
            channel_key, frozenset()
        )
        return [
            message
            for message in messages
            if message.author_id in self._own or message.author_id in allowed
        ]

    def _record(
        self,
        channel_key: str,
        group: _ChannelGroup,
        digest: str,
    ) -> Optional[ChatRecord]:
        included = self._included_messages(channel_key, group.messages)
        if not included:
            return None
        counts: Dict[str, int] = {}
        turns: List[GistTurn] = []
        for message in included:
            role = YOU_ROLE if message.author_id in self._own else message.handle
            counts[role] = counts.get(role, 0) + 1
            if any(character.isalnum() for character in message.text):
                turns.append(GistTurn(role=role, text=message.text))
        title = _channel_title(group, channel_key)
        timestamps = [
            message.timestamp for message in included if message.timestamp
        ]
        created = min(timestamps) if timestamps else None
        updated = max(timestamps) if timestamps else None
        provenance = {
            "export_sha": digest,
            "channel_id": channel_key,
        }
        if group.guild_id:
            provenance["guild_id"] = group.guild_id
        return ChatRecord(
            conversation_id=channel_key,
            source=PROVIDER_ID,
            title=title,
            created=created,
            updated=updated,
            effective_time=created,
            gist=distill_gist(title, turns),
            model_era=None,
            msg_counts=counts,
            memory_scope=MEMORY_SCOPE_SOCIAL,
            confidence=1.0,
            provenance=provenance,
        )
