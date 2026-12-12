"""ChatGPT export provider — 2024 monolithic and 2026 sharded generations.

Detects export shapes from a zip central directory or a plain directory
listing without reading entry bytes, then parses conversations lazily:

- 2026 sharded: conversations-NNN.json shards in numeric order,
  conversation_summaries.json (candidate gists), user_settings.json;
  mapping nodes carry ``parent`` only, so turn order is resolved by
  walking the parent chain from ``current_node``.
- 2024 monolithic: root conversations.json; nodes carry ``parent`` and
  ``children``; the same parent-chain walk applies.

Contracts honored here:

- Streaming: 5+ GB archives are never extracted. Only the needed JSON
  entries are opened; media-heavy directories (pages/, sites/, spaces/)
  are skipped by name without a single byte read.
- Flags: conversations flagged ``is_do_not_remember`` are EMITTED marked
  on the ChatRecord — never silently dropped, never silently imported.
  Downstream consumers (consent and exclusion handling) are the
  enforcement point.
- Memory scope: the export's per-conversation ``memory_scope`` field is
  ChatGPT's ACCOUNT-level memory setting (e.g. "global_enabled"), not a
  Zara memory class. ChatGPT conversations are personal-class by
  definition — the user's own AI history — so ChatRecord.memory_scope is
  always "personal"; the raw export value survives as
  ``provenance["chatgpt_memory_scope"]`` when present.
- Counts: ``msg_counts`` is a role census of the ACTIVE turn path (the
  parent chain from ``current_node``, or mapping order when that chain is
  unusable). Regenerated side branches not on the active path are not
  counted; reasoning content (``thoughts``/``reasoning_recap``) counts
  toward its author role but never becomes a gist turn.
- Summaries: conversation_summaries.json entries are candidate gists.
  Values may be plain strings, JSON-string-encoded objects with
  ``memory``/``reason``/``confidence``, or direct objects. Confidence
  maps High→0.9, Medium→0.7, Low/unknown/missing→0.5 (conservative
  floor). A summary matched to a conversation (key equal to the
  conversation id with dashes stripped or not) becomes the gist only
  when the conversation has no usable turns — otherwise the distilled
  gist wins because it preserves real conversation timestamps and
  first-hand turn content over an undatable second-hand summary.
  Unmatched summaries become standalone undated candidate records; the
  interface's undated-confidence damping applies and dates are never
  fabricated.
- Provenance: zip exports use zara.chat_import.digest.export_sha over
  the archive bytes. Directory exports cannot use that file-only helper,
  so the provider computes a deterministic composite blake2b over the
  needed files (name + NUL + streamed bytes + NUL, in shard order).
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import zipfile
from datetime import datetime, timezone
from typing import Dict, Iterator, List, NamedTuple, Optional, Tuple

from zara.chat_import.digest import (
    DEFAULT_GIST_MAX_CHARS,
    GistTurn,
    distill_gist,
    export_sha,
)
from zara.chat_import.record import ChatRecord

PROVIDER_ID = "chatgpt"
EXPORT_FORMAT_VERSION = "2024+2026"

GENERATION_2024 = "2024"
GENERATION_2026 = "2026"

SHARD_NAME_PATTERN = re.compile(r"^conversations-(\d+)\.json$")
MONOLITH_NAME = "conversations.json"
SUMMARIES_NAME = "conversation_summaries.json"
_SETTINGS_NAME = "user_settings.json"
_FEEDBACK_NAME = "message_feedback.json"
_COMPARISONS_NAME = "model_comparisons.json"

_2026_BOOST_NAMES = frozenset({SUMMARIES_NAME, _SETTINGS_NAME})
_2024_BOOST_NAMES = frozenset({_FEEDBACK_NAME, _COMPARISONS_NAME})
MEDIA_DIR_NAMES = frozenset({"pages", "sites", "spaces"})

GIST_CONTENT_TYPES = frozenset(
    {"text", "real_time_user_audio_transcript", "multimodal_text"}
)
GIST_ROLES = frozenset({"user", "assistant", "tool"})

SUMMARY_CONFIDENCE_LEVELS = {"high": 0.9, "medium": 0.7}
DEFAULT_SUMMARY_CONFIDENCE = 0.5

MODEL_ERA_BUCKETS = (
    ("gpt-3", "gpt-3-era"),
    ("gpt-4", "gpt-4-era"),
    ("gpt-5", "gpt-5-era"),
    ("gpt-6", "gpt-6-era"),
)

UNTITLED_FALLBACK = "(untitled)"
SUMMARY_TITLE = "(memory summary)"
DEFAULT_MEMORY_SCOPE = "personal"

_EXPORT_SHA_CHUNK_BYTES = 1024 * 1024


class _SummaryCandidate(NamedTuple):
    key: str
    text: str
    confidence: float


def _entry_basename(entry_name: str) -> str:
    return entry_name.rsplit("/", 1)[-1]


def _shard_number(entry_name: str) -> Optional[int]:
    match = SHARD_NAME_PATTERN.match(_entry_basename(entry_name))
    return int(match.group(1)) if match else None


def _generation(entry_names: List[str]) -> Optional[str]:
    for name in entry_names:
        if _shard_number(name) is not None:
            return GENERATION_2026
    for name in entry_names:
        if _entry_basename(name) == MONOLITH_NAME:
            return GENERATION_2024
    return None


def _generation_confidence(entry_names: List[str]) -> float:
    basenames = [_entry_basename(name) for name in entry_names]
    generation = _generation(basenames)
    if generation == GENERATION_2026:
        boost = any(name in _2026_BOOST_NAMES for name in basenames)
        return 1.0 if boost else 0.9
    if generation == GENERATION_2024:
        boost = any(name in _2024_BOOST_NAMES for name in basenames)
        return 1.0 if boost else 0.9
    return 0.0


def _summary_confidence(value: object) -> float:
    if not isinstance(value, str):
        return DEFAULT_SUMMARY_CONFIDENCE
    return SUMMARY_CONFIDENCE_LEVELS.get(value.strip().lower(), DEFAULT_SUMMARY_CONFIDENCE)


def _summary_candidate(key: str, value: object) -> Optional[_SummaryCandidate]:
    text_value: object = value
    confidence = DEFAULT_SUMMARY_CONFIDENCE
    if isinstance(value, str) and value.lstrip().startswith("{"):
        try:
            text_value = json.loads(value)
        except ValueError:
            text_value = value
    if isinstance(text_value, dict):
        confidence = _summary_confidence(text_value.get("confidence"))
        text_value = text_value.get("memory")
    if not isinstance(text_value, str) or not text_value.strip():
        return None
    return _SummaryCandidate(key=key, text=text_value.strip(), confidence=confidence)


def _summary_index(payload: object) -> Dict[str, _SummaryCandidate]:
    index: Dict[str, _SummaryCandidate] = {}
    if not isinstance(payload, list):
        return index
    for entry in payload:
        if not isinstance(entry, dict) or not entry:
            continue
        key, value = next(iter(entry.items()))
        if not isinstance(key, str) or not key:
            continue
        candidate = _summary_candidate(key, value)
        if candidate is not None:
            index[key] = candidate
    return index


def _epoch_datetime(value: object) -> Optional[datetime]:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    return datetime.fromtimestamp(value, tz=timezone.utc)


def _model_slug_of(message: dict) -> Optional[str]:
    metadata = message.get("metadata")
    if not isinstance(metadata, dict):
        return None
    slug = metadata.get("model_slug")
    if isinstance(slug, str) and slug:
        return slug
    return None


def _model_era(conversation: Dict[str, object], messages: List[dict]) -> Optional[str]:
    slug = conversation.get("default_model_slug")
    if not isinstance(slug, str) or not slug:
        slug = next(
            (
                candidate
                for candidate in (_model_slug_of(message) for message in messages)
                if candidate is not None
            ),
            None,
        )
    if not isinstance(slug, str) or not slug:
        return None
    for prefix, era in MODEL_ERA_BUCKETS:
        if slug.startswith(prefix):
            return era
    return slug


def _ordered_messages(mapping: object, current_node: object) -> List[dict]:
    if not isinstance(mapping, dict) or not mapping:
        return []

    def node_message(node: object) -> Optional[dict]:
        if isinstance(node, dict):
            message = node.get("message")
            if isinstance(message, dict):
                return message
        return None

    chain: List[str] = []
    seen = set()
    node_id = current_node if isinstance(current_node, str) else None
    while isinstance(node_id, str) and node_id in mapping and node_id not in seen:
        seen.add(node_id)
        node = mapping[node_id]
        if not isinstance(node, dict):
            break
        chain.append(node_id)
        parent = node.get("parent")
        node_id = parent if isinstance(parent, str) else None

    messages = [message for node_id in reversed(chain) if (message := node_message(mapping[node_id]))]
    if messages:
        return messages
    return [
        message
        for node in mapping.values()
        if (message := node_message(node)) is not None
    ]


def _message_role(message: dict) -> Optional[str]:
    author = message.get("author")
    if not isinstance(author, dict):
        return None
    role = author.get("role")
    return role if isinstance(role, str) and role else None


def _turn_text(message: dict) -> str:
    content = message.get("content")
    if not isinstance(content, dict):
        return ""
    parts = content.get("parts")
    if not isinstance(parts, list):
        return ""
    return "\n".join(part for part in parts if isinstance(part, str))


def _gist_turns(messages: List[dict]) -> List[GistTurn]:
    turns: List[GistTurn] = []
    for message in messages:
        role = _message_role(message)
        if role not in GIST_ROLES:
            continue
        content = message.get("content")
        content_type = content.get("content_type") if isinstance(content, dict) else None
        if role != "tool" and content_type not in GIST_CONTENT_TYPES:
            continue
        text = _turn_text(message)
        if text.strip():
            turns.append(GistTurn(role=role, text=text))
    return turns


def _role_census(messages: List[dict]) -> Dict[str, int]:
    census: Dict[str, int] = {}
    for message in messages:
        role = _message_role(message)
        if role is not None:
            census[role] = census.get(role, 0) + 1
    return census


def _directory_scan(path: str) -> Tuple[List[Tuple[int, str]], Optional[str], Optional[str]]:
    shards: List[Tuple[int, str]] = []
    monolith: Optional[str] = None
    summaries: Optional[str] = None
    for root, dirs, files in os.walk(path):
        dirs[:] = sorted(name for name in dirs if name not in MEDIA_DIR_NAMES)
        for name in files:
            number = _shard_number(name)
            full = os.path.join(root, name)
            if number is not None:
                shards.append((number, full))
            elif name == MONOLITH_NAME and monolith is None:
                monolith = full
            elif name == SUMMARIES_NAME and summaries is None:
                summaries = full
    shards.sort()
    return shards, monolith, summaries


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


class ChatGPTProvider:
    """ChatProvider implementation for ChatGPT data exports (2024 + 2026)."""

    provider_id = PROVIDER_ID
    export_format_version = EXPORT_FORMAT_VERSION

    def detect(self, path: str) -> float:
        if os.path.isdir(path):
            return self._detect_directory(path)
        try:
            with open(path, "rb") as handle, zipfile.ZipFile(handle) as archive:
                return _generation_confidence(archive.namelist())
        except (OSError, zipfile.BadZipFile, zipfile.LargeZipFile):
            return 0.0

    def parse(self, path: str) -> Iterator[ChatRecord]:
        if os.path.isdir(path):
            yield from self._parse_directory(path)
            return
        try:
            with open(path, "rb") as handle, zipfile.ZipFile(handle) as archive:
                yield from self._parse_zip(archive, path)
        except (OSError, zipfile.BadZipFile, zipfile.LargeZipFile) as error:
            raise ValueError(f"not a ChatGPT export: {path!r}") from error

    def _detect_directory(self, path: str) -> float:
        basenames: List[str] = []
        for root, dirs, files in os.walk(path):
            dirs[:] = sorted(name for name in dirs if name not in MEDIA_DIR_NAMES)
            basenames.extend(files)
        return _generation_confidence(basenames)

    def _parse_zip(self, archive: zipfile.ZipFile, path: str) -> Iterator[ChatRecord]:
        names = archive.namelist()
        generation = _generation(names)
        if generation is None:
            raise ValueError(f"not a ChatGPT export: {path!r}")
        digest = export_sha(path)
        summaries = self._zip_summary_index(archive, names)
        if generation == GENERATION_2026:
            shard_names = sorted(
                (name for name in names if _shard_number(name) is not None),
                key=lambda name: (_shard_number(name) or 0, name),
            )
            for shard_name in shard_names:
                with archive.open(shard_name) as entry:
                    conversations = json.load(entry)
                yield from self._records(conversations, generation, digest, summaries)
        else:
            monolith = next(
                name for name in names if _entry_basename(name) == MONOLITH_NAME
            )
            with archive.open(monolith) as entry:
                conversations = json.load(entry)
            yield from self._records(conversations, generation, digest, summaries)
        yield from self._unmatched_summaries(summaries, digest, generation)

    def _zip_summary_index(
        self, archive: zipfile.ZipFile, names: List[str]
    ) -> Dict[str, _SummaryCandidate]:
        summaries_name = next(
            (name for name in names if _entry_basename(name) == SUMMARIES_NAME),
            None,
        )
        if summaries_name is None:
            return {}
        with archive.open(summaries_name) as entry:
            return _summary_index(json.load(entry))

    def _parse_directory(self, path: str) -> Iterator[ChatRecord]:
        shards, monolith, summaries_path = _directory_scan(path)
        generation = GENERATION_2026 if shards else (
            GENERATION_2024 if monolith is not None else None
        )
        if generation is None:
            raise ValueError(f"not a ChatGPT export: {path!r}")
        needed = [full for _, full in shards] if generation == GENERATION_2026 else [monolith]
        if summaries_path is not None:
            needed = needed + [summaries_path]
        digest = _composite_export_sha(needed)
        summaries: Dict[str, _SummaryCandidate] = {}
        if summaries_path is not None:
            with open(summaries_path, "rb") as handle:
                summaries = _summary_index(json.load(handle))
        conversation_files: List[str]
        if generation == GENERATION_2026:
            conversation_files = [full for _, full in shards]
        else:
            conversation_files = [monolith]
        for file_path in conversation_files:
            with open(file_path, "rb") as handle:
                conversations = json.load(handle)
            yield from self._records(conversations, generation, digest, summaries)
        yield from self._unmatched_summaries(summaries, digest, generation)

    def _records(
        self,
        conversations: object,
        generation: str,
        digest: str,
        summaries: Dict[str, _SummaryCandidate],
    ) -> Iterator[ChatRecord]:
        if not isinstance(conversations, list):
            return
        for conversation in conversations:
            record = self._conversation_record(
                conversation, generation, digest, summaries
            )
            if record is not None:
                yield record

    def _conversation_record(
        self,
        conversation: object,
        generation: str,
        digest: str,
        summaries: Dict[str, _SummaryCandidate],
    ) -> Optional[ChatRecord]:
        if not isinstance(conversation, dict):
            return None
        conversation_id = conversation.get("conversation_id") or conversation.get("id")
        if not isinstance(conversation_id, str) or not conversation_id:
            return None
        raw_title = conversation.get("title")
        title = raw_title.strip() if isinstance(raw_title, str) else ""
        if not title:
            title = UNTITLED_FALLBACK
        created = _epoch_datetime(conversation.get("create_time"))
        updated = _epoch_datetime(conversation.get("update_time"))
        mapping = conversation.get("mapping")
        messages = _ordered_messages(mapping, conversation.get("current_node"))
        gist = distill_gist(title, _gist_turns(messages))
        confidence = 1.0
        summary = summaries.pop(conversation_id, None)
        if summary is None:
            summary = summaries.pop(conversation_id.replace("-", ""), None)
        if summary is not None and gist.strip() == " ".join(title.split()):
            gist = summary.text[:DEFAULT_GIST_MAX_CHARS]
            confidence = summary.confidence
        raw_memory_scope = conversation.get("memory_scope")
        provenance = {
            "export_sha": digest,
            "export_generation": generation,
        }
        if isinstance(raw_memory_scope, str) and raw_memory_scope:
            provenance["chatgpt_memory_scope"] = raw_memory_scope
        return ChatRecord(
            conversation_id=conversation_id,
            source=PROVIDER_ID,
            title=title,
            created=created,
            updated=updated,
            effective_time=created,
            gist=gist,
            model_era=_model_era(conversation, messages),
            msg_counts=_role_census(messages),
            memory_scope=DEFAULT_MEMORY_SCOPE,
            is_do_not_remember=conversation.get("is_do_not_remember") is True,
            confidence=confidence,
            provenance=provenance,
        )

    def _unmatched_summaries(
        self,
        summaries: Dict[str, _SummaryCandidate],
        digest: str,
        generation: str,
    ) -> Iterator[ChatRecord]:
        for candidate in summaries.values():
            yield ChatRecord(
                conversation_id=candidate.key,
                source=PROVIDER_ID,
                title=SUMMARY_TITLE,
                created=None,
                updated=None,
                effective_time=None,
                gist=candidate.text[:DEFAULT_GIST_MAX_CHARS],
                model_era=None,
                msg_counts={},
                memory_scope=DEFAULT_MEMORY_SCOPE,
                is_do_not_remember=False,
                confidence=candidate.confidence,
                provenance={"export_sha": digest, "export_generation": generation},
            )
