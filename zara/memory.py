"""
Conversation memory manager with optional ChromaDB persistence.
"""

import hashlib
import json
import logging
import math
import os
import re
import urllib.request
import urllib.error
import uuid
from dataclasses import dataclass
from datetime import datetime, timezone
from typing import Any, Callable, Dict, Iterable, List, Mapping, Optional, Tuple, Union

logger = logging.getLogger(__name__)

try:
    import chromadb
    _CHROMADB_AVAILABLE = True
except ImportError:
    chromadb = None
    _CHROMADB_AVAILABLE = False

try:
    from chromadb.utils import embedding_functions
    _EMBEDDING_FUNCTIONS_AVAILABLE = True
except Exception:
    embedding_functions = None
    _EMBEDDING_FUNCTIONS_AVAILABLE = False

EmbeddingFunction = Callable[[List[str]], List[List[float]]]

_SEARCH_STOP_WORDS = {
    "a", "an", "and", "are", "about", "do", "for", "from", "how", "i",
    "in", "is", "it", "me", "my", "of", "on", "please", "that", "the",
    "to", "was", "what", "when", "where", "who", "why", "with", "you",
    "anything", "everything", "forget", "forgot", "forgotten", "know", "knew",
    "memory", "memories", "remember", "remembered",
}
_TRANSIENT_PRINCIPAL_KINDS = frozenset({"guest", "ephemeral"})
_UNDATED_RANK_DAMPING = 0.5
_LIVE_ORIGIN = "live"
_IMPORTED_ORIGIN = "imported"
_SOCIAL_ORIGIN = "social"
_PERSONAL_MEMORY_SCOPE = "personal"
_SOCIAL_MEMORY_SCOPE = "social"
_RECORD_KIND_PROJECT_CONTEXT = "project_context"
_MEMORY_FALLBACK_COLLECTION_LABEL = "memory"
DEFAULT_LIVE_RANK_WEIGHT = 1.0
DEFAULT_IMPORTED_RANK_WEIGHT = 0.7
DEFAULT_SOCIAL_RANK_WEIGHT = 0.5
IMPORTED_MEMORY_KINDS = ("imported-chat-gist", "imported-memory")
SOCIAL_GIST_KIND = "social-gist"
_IMPORT_KIND_SET = frozenset(IMPORTED_MEMORY_KINDS)
_DEFAULT_INCLUDE_KINDS = ("fact", "summary") + IMPORTED_MEMORY_KINDS


class MemoryOperationError(RuntimeError):
    """Raised when a memory mutation cannot be completed safely."""


@dataclass(frozen=True)
class SourcePurgeResult:
    """Counts describing one delete_by_source purge."""

    source: str
    deleted: int
    by_kind: Dict[str, int]
    by_collection: Dict[str, int]


@dataclass(frozen=True)
class ImportApplicationResult:
    """Truthful per-batch report of one apply_imported_records call."""

    source: str
    stored: int
    record_ids: Tuple[str, ...]
    skipped_excluded: Tuple[str, ...]
    skipped_do_not_remember: Tuple[str, ...]


@dataclass(frozen=True)
class SocialApplicationResult:
    """Truthful per-batch report of one apply_social_records call."""

    source: str
    stored: int
    record_ids: Tuple[str, ...]
    skipped_excluded: Tuple[str, ...]
    skipped_do_not_remember: Tuple[str, ...]


def _parse_iso_timestamp(value: str, field: str) -> datetime:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{field} must be a non-empty ISO-8601 timestamp")
    try:
        parsed = datetime.fromisoformat(value.strip())
    except ValueError:
        raise ValueError(f"{field} must be a valid ISO-8601 timestamp") from None
    if parsed.tzinfo is None:
        parsed = parsed.replace(tzinfo=timezone.utc)
    return parsed.astimezone(timezone.utc)


def memory_entry_date_suffix(entry: Any) -> str:
    """Render a "(YYYY-MM-DD)" suffix for a retrieval entry that carries dates.

    Candidates are parse-validated with the same parser the dated flag uses;
    unparseable stamps render no suffix instead of truncated garbage.
    """
    if not isinstance(entry, dict):
        return ""
    metadata = entry.get("metadata")
    if not isinstance(metadata, dict):
        metadata = {}
    for candidate in (
        entry.get("effective_time"),
        entry.get("created"),
        metadata.get("effective_time"),
    ):
        if not candidate:
            continue
        try:
            parsed = _parse_iso_timestamp(candidate, "effective_time")
        except ValueError:
            continue
        return f" ({parsed.date().isoformat()})"
    return ""


def social_entry_attribution(entry: Any) -> str:
    """Render a " (speakers: …)" suffix for a social retrieval entry.

    Speakers come from the msg_counts census first, then the stored author
    ids, then the handle/id — attribution never silently disappears; an
    entry with no attribution metadata at all renders "(speakers: unknown)".
    """
    if not isinstance(entry, dict):
        return ""
    speakers: Optional[List[str]] = None
    msg_counts = entry.get("msg_counts")
    if isinstance(msg_counts, Mapping):
        speakers = [str(role) for role in msg_counts if str(role)]
    if not speakers:
        authors = entry.get("author_ids")
        if isinstance(authors, (list, tuple)):
            speakers = [str(author) for author in authors if str(author)]
    if not speakers:
        handle = entry.get("author_handle") or entry.get("author_id")
        if handle:
            speakers = [str(handle)]
    if not speakers:
        return " (speakers: unknown)"
    return " (speakers: " + ", ".join(speakers) + ")"


def memory_provider_plugin(settings: Dict[str, Any]) -> Optional[str]:
    enabled = settings.get("enabled", True)
    if not isinstance(enabled, bool):
        raise ValueError("memory.enabled must be true or false")
    provider = settings.get("provider", "builtin")
    if provider == "builtin":
        return None
    if not isinstance(provider, str) or re.fullmatch(r"plugin:[a-z0-9][a-z0-9._-]{0,63}", provider) is None:
        raise ValueError("memory.provider must be builtin or plugin:<name>")
    return provider.removeprefix("plugin:") if enabled else None


def _normalize_ollama_base_url(url: str) -> str:
    cleaned = (url or "").strip().rstrip("/")
    if not cleaned:
        return "http://localhost:11434"
    if cleaned.endswith("/api/chat"):
        return cleaned[: -len("/api/chat")]
    if cleaned.endswith("/api/generate"):
        return cleaned[: -len("/api/generate")]
    if cleaned.endswith("/api/embeddings"):
        return cleaned[: -len("/api/embeddings")]
    return cleaned


def _ollama_embed(texts: List[str], base_url: str, model: str) -> List[List[float]]:
    url = _normalize_ollama_base_url(base_url) + "/api/embeddings"
    vectors: List[List[float]] = []

    for text in texts:
        payload = json.dumps({"model": model, "prompt": text}).encode("utf-8")
        request = urllib.request.Request(
            url,
            data=payload,
            headers={"Content-Type": "application/json"},
            method="POST",
        )
        with urllib.request.urlopen(request, timeout=10) as response:
            body = json.loads(response.read().decode("utf-8"))
        embedding = body.get("embedding")
        if not isinstance(embedding, list) or not embedding:
            raise ValueError("Invalid embedding response")
        vectors.append([float(v) for v in embedding])

    return vectors


def format_memory_stamp(metadata: Optional[Dict[str, Any]]) -> str:
    """Render a bounded stored/updated stamp for memory presentation surfaces."""
    if not isinstance(metadata, dict):
        return ""
    created_at = str(metadata.get("created_at") or "")
    updated_at = str(metadata.get("updated_at") or "")
    if updated_at and updated_at != created_at:
        return f"(updated {_display_instant(updated_at)} UTC)"
    if created_at:
        return f"(stored {_display_instant(created_at)} UTC)"
    return ""


def _display_instant(instant: str) -> str:
    return instant[:16].replace("T", " ")


class MemoryManager:
    """Manage conversational memory sealed to one principal."""

    def __init__(
        self,
        collection_name: str = "zara_memory",
        persist_directory: Optional[str] = None,
        embedding_model: str = "all-MiniLM-L6-v2",
        enabled: bool = True,
        top_k: int = 5,
        embedding_function: Optional[EmbeddingFunction] = None,
        settings: Optional[Dict[str, Any]] = None,
        history_collection_name: str = "zara_ai_history",
        social_collection_name: str = "zara_social",
        *,
        principal: Optional[Any] = None,
        source_rank_weights: Optional[Dict[str, float]] = None,
        social_own_author_ids: Optional[Iterable[str]] = None,
        social_allowed_author_ids: Optional[Iterable[str]] = None,
        social_allowed_author_ids_by_channel: Optional[Mapping[str, Iterable[str]]] = None,
    ) -> None:
        self.sessions: Dict[str, List[Tuple[str, str]]] = {}
        self.collection_name = collection_name
        self.history_collection_name = history_collection_name
        self.social_collection_name = social_collection_name
        self.persist_directory = persist_directory
        self.embedding_model = embedding_model
        self.enabled = enabled
        self.top_k = top_k
        self.settings = settings or {}
        self.summary_max_chars = int(self.settings.get("summary_max_chars", 4000))
        self._memories: List[Dict[str, Any]] = []
        self._history_memories: List[Dict[str, Any]] = []
        self._social_memories: List[Dict[str, Any]] = []
        self._collection = None
        self._history_collection = None
        self._social_collection = None
        self._client = None
        self._embedding_function = None
        self._local_fallback = False
        self._chat_backfill: Optional[Any] = None
        self.current_session_id: Optional[str] = None
        self.health_status = "disabled" if not self.enabled else "local_fallback"
        self.health_error: Optional[str] = None
        self.imported_sources = self._resolve_imported_sources(self.settings)
        self._source_rank_weights = self._resolve_source_rank_weights(
            self.settings, source_rank_weights
        )
        self._social_own_author_ids = self._validated_author_id_set(
            self._social_setting(social_own_author_ids, "social_own_author_ids"),
            "social_own_author_ids",
        )
        self._social_allowed_author_ids = self._validated_author_id_set(
            self._social_setting(social_allowed_author_ids, "social_allowed_author_ids"),
            "social_allowed_author_ids",
        )
        self._social_allowed_by_channel = self._validated_author_ids_by_channel(
            self._social_setting(
                social_allowed_author_ids_by_channel,
                "social_allowed_author_ids_by_channel",
            )
        )

        if principal is not None:
            # Import lazily because zara.server builds runtime backends that import
            # this module. Explicit daemon ownership must still be the canonical
            # authenticated context rather than a shaped request object.
            from zara.server import PrincipalContext

            if not isinstance(principal, PrincipalContext):
                raise TypeError("principal must be a PrincipalContext")

        self.principal = principal
        self.principal_id = self._principal_field(principal, "principal_id", f"uid:{os.getuid()}")
        self.principal_kind = self._principal_field(principal, "kind", "local-owner")
        self._transient = self.principal_kind in _TRANSIENT_PRINCIPAL_KINDS
        self._local_owner = self.principal_kind == "local-owner"
        self._effective_collection_name = self._collection_name_for_principal()

        if not self.enabled:
            self._warn_backfill_unpersisted("memory is disabled")
            return
        if self._transient:
            return
        if not _CHROMADB_AVAILABLE:
            self.health_error = "ChromaDB is unavailable"
            logger.warning("[MemoryManager] %s; using local memory", self.health_error)
            self._warn_backfill_unpersisted(self.health_error)
            return

        try:
            self._setup_chroma(embedding_function)
            self.health_status = "persistent"
        except Exception as error:
            self._use_local_fallback(error)
            self._warn_backfill_unpersisted(self.health_error)

    @staticmethod
    def _principal_field(principal: Optional[Any], name: str, default: str) -> str:
        value = getattr(principal, name, default)
        if not isinstance(value, str) or not value.strip() or value != value.strip():
            raise ValueError(f"principal {name} must be a non-empty trimmed string")
        return value

    def _collection_name_for_principal(self) -> str:
        if self._local_owner:
            return self.collection_name
        return f"{self.collection_name}_{self._principal_digest()}"

    def _history_collection_name_for_principal(self) -> str:
        if self._local_owner:
            return self.history_collection_name
        return f"{self.history_collection_name}_{self._principal_digest()}"

    def _social_collection_name_for_principal(self) -> str:
        if self._local_owner:
            return self.social_collection_name
        return f"{self.social_collection_name}_{self._principal_digest()}"

    def _principal_digest(self) -> str:
        return hashlib.blake2s(
            self.principal_id.encode("utf-8"), digest_size=10
        ).hexdigest()

    @staticmethod
    def _resolve_imported_sources(settings: Dict[str, Any]) -> Tuple[str, ...]:
        sources = settings.get("imported_sources")
        if sources is None:
            return ()
        if not isinstance(sources, (list, tuple)):
            raise ValueError("memory.imported_sources must be a list of source names")
        cleaned = []
        for source in sources:
            if (
                not isinstance(source, str)
                or not source.strip()
                or source != source.strip()
            ):
                raise ValueError(
                    "memory.imported_sources entries must be non-empty trimmed strings"
                )
            cleaned.append(source)
        return tuple(dict.fromkeys(cleaned))

    @staticmethod
    def _validated_rank_weight(name: str, value: Any) -> float:
        try:
            weight = float(value)
        except (TypeError, ValueError):
            raise ValueError(f"rank weight for {name!r} must be a number") from None
        if not math.isfinite(weight) or weight <= 0:
            raise ValueError(
                f"rank weight for {name!r} must be a finite number above zero"
            )
        return weight

    @classmethod
    def _resolve_source_rank_weights(
        cls, settings: Dict[str, Any], override: Optional[Dict[str, float]]
    ) -> Dict[str, float]:
        weights = {
            _LIVE_ORIGIN: cls._validated_rank_weight(
                _LIVE_ORIGIN,
                settings.get("live_rank_weight", DEFAULT_LIVE_RANK_WEIGHT),
            ),
            _IMPORTED_ORIGIN: cls._validated_rank_weight(
                _IMPORTED_ORIGIN,
                settings.get("imported_rank_weight", DEFAULT_IMPORTED_RANK_WEIGHT),
            ),
            _SOCIAL_ORIGIN: cls._validated_rank_weight(
                _SOCIAL_ORIGIN,
                settings.get("social_rank_weight", DEFAULT_SOCIAL_RANK_WEIGHT),
            ),
        }
        configured = settings.get("source_rank_weights") or {}
        if not isinstance(configured, dict):
            raise ValueError(
                "memory.source_rank_weights must be a mapping of source name to weight"
            )
        for name, weight in configured.items():
            weights[str(name)] = cls._validated_rank_weight(str(name), weight)
        if override is not None:
            if not isinstance(override, dict):
                raise ValueError(
                    "source_rank_weights must be a mapping of source name to weight"
                )
            for name, weight in override.items():
                weights[str(name)] = cls._validated_rank_weight(str(name), weight)
        return weights

    def _social_setting(self, explicit: Any, key: str) -> Any:
        return explicit if explicit is not None else self.settings.get(key)

    @staticmethod
    def _validated_author_id_set(value: Any, field: str) -> frozenset:
        if isinstance(value, str):
            raise ValueError(
                f"{field} must be an iterable of author ids, not a single string"
            )
        authors = set()
        for author_id in value or ():
            if (
                not isinstance(author_id, str)
                or not author_id.strip()
                or author_id != author_id.strip()
            ):
                raise ValueError(f"{field} entries must be non-empty trimmed strings")
            authors.add(author_id)
        return frozenset(authors)

    @classmethod
    def _validated_author_ids_by_channel(cls, value: Any) -> Dict[str, frozenset]:
        if value is None:
            return {}
        if not isinstance(value, Mapping):
            raise ValueError(
                "social_allowed_author_ids_by_channel must be a mapping of "
                "channel id to author ids"
            )
        channels = {}
        for channel, authors in value.items():
            if not isinstance(channel, str) or not channel.strip():
                raise ValueError(
                    "social_allowed_author_ids_by_channel keys must be "
                    "non-empty strings"
                )
            channels[channel] = cls._validated_author_id_set(
                authors, f"social_allowed_author_ids_by_channel[{channel!r}]"
            )
        return channels

    def _warn_backfill_unpersisted(self, reason: str) -> None:
        if not self.imported_sources:
            return
        logger.warning(
            "[MemoryManager] Backfill sources configured but persistent memory is "
            "unavailable (%s); imported backfill will NOT persist for: %s",
            reason,
            ", ".join(self.imported_sources),
        )

    def _setup_chroma(self, embedding_function: Optional[EmbeddingFunction]) -> None:
        if self._local_fallback:
            raise MemoryOperationError(
                "Persistent memory fell back to the local store; "
                "refusing to re-create chroma collections"
            )
        self._embedding_function = embedding_function or self._build_embedding_function()
        self._client = self._build_client()
        history_name = self._history_collection_name_for_principal()
        social_name = self._social_collection_name_for_principal()
        if self._embedding_function is not None:
            self._collection = self._client.get_or_create_collection(
                name=self._effective_collection_name,
                embedding_function=self._embedding_function,
            )
            self._history_collection = self._client.get_or_create_collection(
                name=history_name,
                embedding_function=self._embedding_function,
            )
            self._social_collection = self._client.get_or_create_collection(
                name=social_name,
                embedding_function=self._embedding_function,
            )
        else:
            self._collection = self._client.get_or_create_collection(
                name=self._effective_collection_name
            )
            self._history_collection = self._client.get_or_create_collection(
                name=history_name
            )
            self._social_collection = self._client.get_or_create_collection(
                name=social_name
            )

    def _ensure_history_collection(self):
        if self._history_collection is not None or self._client is None:
            return self._history_collection
        name = self._history_collection_name_for_principal()
        if self._embedding_function is not None:
            self._history_collection = self._client.get_or_create_collection(
                name=name,
                embedding_function=self._embedding_function,
            )
        else:
            self._history_collection = self._client.get_or_create_collection(name=name)
        return self._history_collection

    def _ensure_social_collection(self):
        if self._social_collection is not None or self._client is None:
            return self._social_collection
        name = self._social_collection_name_for_principal()
        if self._embedding_function is not None:
            self._social_collection = self._client.get_or_create_collection(
                name=name,
                embedding_function=self._embedding_function,
            )
        else:
            self._social_collection = self._client.get_or_create_collection(name=name)
        return self._social_collection

    def _build_client(self):
        if not self.persist_directory:
            return chromadb.Client()
        path = os.path.expanduser(os.path.expandvars(self.persist_directory))
        os.makedirs(path, exist_ok=True)
        return chromadb.PersistentClient(path=path)

    def _build_embedding_function(self) -> Optional[EmbeddingFunction]:
        memory_cfg = self.settings
        backend = str(memory_cfg.get("embedding_backend", "onnx")).strip().lower()

        if backend in {"onnx", "onnx_minilm", "onnx_minilm_l6_v2"}:
            return embedding_functions.ONNXMiniLM_L6_V2()

        if backend == "ollama":
            model = str(memory_cfg.get("embedding_model", "nomic-embed-text")).strip() or "nomic-embed-text"
            base_url = str(memory_cfg.get("ollama_url") or memory_cfg.get("ollama_base_url") or "").strip()
            if not base_url:
                base_url = str(os.getenv("ZARA_MEMORY_OLLAMA_URL") or os.getenv("OLLAMA_HOST") or "").strip()

            def _embed(texts: List[str]) -> List[List[float]]:
                return _ollama_embed(texts, base_url=base_url, model=model)

            return _embed

        if backend == "sentence_transformers" and _EMBEDDING_FUNCTIONS_AVAILABLE:
            return embedding_functions.SentenceTransformerEmbeddingFunction(
                model_name=self.embedding_model
            )

        return None

    def _use_local_fallback(self, error: Exception) -> None:
        self._collection = None
        self._history_collection = None
        self._social_collection = None
        self._client = None
        self._embedding_function = None
        self._local_fallback = True
        self.health_status = "local_fallback"
        self.health_error = f"{type(error).__name__}: {error}"
        logger.warning(
            "[MemoryManager] Persistent memory unavailable (%s); using local memory",
            self.health_error,
        )

    def get_health(self) -> Dict[str, Optional[str]]:
        return {
            "status": self.health_status,
            "error": self.health_error,
        }

    def start_session(self, session_id: Optional[str] = None) -> str:
        session_id = session_id or str(uuid.uuid4())
        self.sessions[session_id] = []
        self.current_session_id = session_id
        return session_id

    def add_message(self, session_id: str, role: str, content: str) -> None:
        self.sessions.setdefault(session_id, []).append((role, content))

    def summarise_session(
        self,
        session_id: str,
        summary_text: Optional[str] = None,
        source: str = "wake",
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        messages = self.sessions.get(session_id)
        if not messages:
            return None

        if summary_text is not None:
            summary = self._bounded_session_text(summary_text)
            if summary:
                self.store_session_summary(
                    session_id,
                    summary,
                    source=source,
                    created=created,
                    updated=updated,
                    effective_time=effective_time,
                )
            return summary

        transcript = self._bounded_session_text(
            "\n".join(f"{role}: {content}" for role, content in messages)
        )
        if transcript:
            self._store_memory(
                text=transcript,
                kind="transcript",
                tags=["transcript"],
                session_id=session_id,
                source=source,
                created=created,
                updated=updated,
                effective_time=effective_time,
            )
        return transcript

    def _bounded_session_text(self, text: str) -> str:
        cleaned = (text or "").strip()
        limit = max(0, self.summary_max_chars)
        if not limit:
            return ""
        return cleaned[:limit].rstrip()

    def remember_fact(
        self,
        text: str,
        tags: Optional[List[str]] = None,
        session_id: Optional[str] = None,
        source: str = "agent",
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        return self._store_memory(
            text=text,
            kind="fact",
            tags=tags,
            session_id=session_id,
            source=source,
            created=created,
            updated=updated,
            effective_time=effective_time,
        )

    def store_session_summary(
        self,
        session_id: str,
        summary_text: str,
        source: str = "wake",
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        summary = self._bounded_session_text(summary_text)
        if not summary:
            return None
        return self._store_memory(
            text=summary,
            kind="summary",
            tags=["summary"],
            session_id=session_id,
            source=source,
            created=created,
            updated=updated,
            effective_time=effective_time,
        )

    def store_imported_memory(
        self,
        text: str,
        *,
        source: str,
        kind: str,
        conversation_id: Optional[str] = None,
        export_sha: Optional[str] = None,
        title: Optional[str] = None,
        confidence: Optional[float] = None,
        tags: Optional[List[str]] = None,
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        """Store an imported/backfilled memory with full provenance metadata.

        Imports land in the per-principal imported-history collection and never
        touch the live memory collection. ``effective_time`` defaults to ABSENT:
        a real conversation timestamp must be supplied by the caller — ingest
        time is never fabricated as conversation time, and records without one
        stay undated (damped in ranking).
        """
        if not self.enabled:
            return None
        text = (text or "").strip()
        if not text:
            return None
        source = self._validated_source_name(source, "source")
        if kind not in _IMPORT_KIND_SET:
            raise ValueError(f"kind must be one of {sorted(_IMPORT_KIND_SET)}")
        confidence_value = self._validated_confidence(confidence)

        now_iso = datetime.now(timezone.utc).isoformat()
        created_iso = self._resolved_timestamp(created, "created", now_iso)
        updated_iso = self._resolved_timestamp(updated, "updated", created_iso)
        effective_iso: Optional[str] = None
        if effective_time is not None:
            _parse_iso_timestamp(effective_time, "effective_time")
            effective_iso = effective_time.strip()

        memory_id = str(uuid.uuid4())
        tag_list = self._normalize_tags(tags)
        metadata: Dict[str, Any] = {
            "kind": kind,
            "tags": ",".join(tag_list),
            "session_id": "",
            "source": source,
            "conversation_id": (conversation_id or "").strip(),
            "export_sha": (export_sha or "").strip(),
            "title": (title or "").strip(),
            "created_at": created_iso,
            "updated_at": updated_iso,
            "principal_id": self.principal_id,
        }
        if effective_iso is not None:
            metadata["effective_time"] = effective_iso
        if confidence_value is not None:
            metadata["confidence"] = confidence_value

        try:
            history = self._ensure_history_collection()
        except Exception as error:
            self._use_local_fallback(error)
            history = None
        return self._persist_record(
            history, memory_id, text, metadata, tag_list, self._history_memories
        )

    @staticmethod
    def _validated_source_name(value: Any, field: str) -> str:
        if (
            not isinstance(value, str)
            or not value.strip()
            or value != value.strip()
        ):
            raise ValueError(f"{field} must be a non-empty trimmed string")
        return value

    @staticmethod
    def _validated_confidence(value: Any) -> Optional[float]:
        if value is None:
            return None
        try:
            confidence = float(value)
        except (TypeError, ValueError):
            raise ValueError("confidence must be a number between 0 and 1") from None
        if not math.isfinite(confidence) or not 0.0 <= confidence <= 1.0:
            raise ValueError("confidence must be a number between 0 and 1")
        return confidence

    def store_social_memory(
        self,
        text: str,
        *,
        source: str,
        author_id: str,
        channel_id: str,
        author_handle: str = "",
        guild_id: str = "",
        conversation_id: Optional[str] = None,
        author_ids: Optional[Iterable[str]] = None,
        export_sha: Optional[str] = None,
        title: Optional[str] = None,
        msg_counts: Optional[Mapping[str, int]] = None,
        confidence: Optional[float] = None,
        tags: Optional[List[str]] = None,
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        """Store one social-corpus record with speaker attribution and consent.

        Social records land only in the per-principal social collection and
        are never mixed into personal memory. Consent is enforced here at
        store time: an ``author_id`` that is neither a configured own author
        (own messages are in by default) nor explicitly opted in — globally
        or for the record's channel — is refused with ValueError. The ``own``
        flag is derived from the manager's own-author set, never asserted by
        the caller. ``effective_time`` defaults to ABSENT: a real
        conversation timestamp must be supplied by the caller — ingest time
        is never fabricated as conversation time, and records without one
        stay undated (damped in ranking).
        """
        if not self.enabled:
            return None
        text = (text or "").strip()
        if not text:
            return None
        source = self._validated_source_name(source, "source")
        channel_id = self._validated_source_name(channel_id, "channel_id")
        author_id = self._validated_source_name(author_id, "author_id")
        extra_ids = self._validated_author_id_set(author_ids, "author_ids")
        all_ids = extra_ids | {author_id}
        for consented_id in sorted(all_ids):
            if not self._social_consented(consented_id, channel_id):
                raise ValueError(
                    f"refusing to store social record from author "
                    f"{consented_id!r} without opt-in"
                )
        own = any(member in self._social_own_author_ids for member in all_ids)
        confidence_value = self._validated_confidence(confidence)
        counts_value = self._validated_msg_counts(msg_counts)

        now_iso = datetime.now(timezone.utc).isoformat()
        created_iso = self._resolved_timestamp(created, "created", now_iso)
        updated_iso = self._resolved_timestamp(updated, "updated", created_iso)
        effective_iso: Optional[str] = None
        if effective_time is not None:
            _parse_iso_timestamp(effective_time, "effective_time")
            effective_iso = effective_time.strip()

        memory_id = str(uuid.uuid4())
        tag_list = self._normalize_tags(tags)
        metadata: Dict[str, Any] = {
            "kind": SOCIAL_GIST_KIND,
            "tags": ",".join(tag_list),
            "session_id": "",
            "source": source,
            "conversation_id": (conversation_id or channel_id).strip(),
            "channel_id": channel_id,
            "guild_id": (guild_id or "").strip(),
            "author_id": author_id,
            "author_ids": ",".join(sorted(all_ids)),
            "author_handle": (author_handle or "").strip(),
            "own": own,
            "msg_counts": json.dumps(counts_value) if counts_value else "",
            "export_sha": (export_sha or "").strip(),
            "title": (title or "").strip(),
            "created_at": created_iso,
            "updated_at": updated_iso,
            "principal_id": self.principal_id,
        }
        if effective_iso is not None:
            metadata["effective_time"] = effective_iso
        if confidence_value is not None:
            metadata["confidence"] = confidence_value

        try:
            social = self._ensure_social_collection()
        except Exception as error:
            self._use_local_fallback(error)
            social = None
        return self._persist_record(
            social, memory_id, text, metadata, tag_list, self._social_memories
        )

    def _social_consented(self, author_id: str, channel_id: str) -> bool:
        if author_id in self._social_own_author_ids:
            return True
        if author_id in self._social_allowed_author_ids:
            return True
        return author_id in self._social_allowed_by_channel.get(channel_id, frozenset())

    @staticmethod
    def _validated_msg_counts(value: Any) -> Optional[Dict[str, int]]:
        if value is None:
            return None
        if not isinstance(value, Mapping):
            raise ValueError("msg_counts must be a mapping of role name to count")
        counts: Dict[str, int] = {}
        for role, count in value.items():
            if not isinstance(role, str) or not role.strip():
                raise ValueError("msg_counts keys must be non-empty strings")
            if isinstance(count, bool) or not isinstance(count, int) or count < 0:
                raise ValueError(f"msg_counts[{role!r}] must be a non-negative int")
            counts[role] = count
        return counts

    def delete_by_source(
        self, source: str, *, conversation_id: Optional[str] = None
    ) -> SourcePurgeResult:
        """Purge every imported or social record of one source; live memories
        are untouched.

        ``source`` matches the source axis exactly ("chatgpt", "claude",
        "discord", ...). Pass ``conversation_id`` (the channel key) to revoke
        a single channel within the source instead of the whole source.
        Records are selected by a read-only owned+source-filtered pass over
        BOTH the imported-history and the social store before anything is
        mutated; each collection is then removed with one id-scoped atomic
        delete. A failure during the reads or a delete raises
        :class:`MemoryOperationError` with the in-memory mirrors untouched;
        should a cross-collection purge fail after the first collection's
        atomic delete succeeded, re-running the same purge completes it
        (purges are idempotent).
        """
        source = self._validated_source_name(source, "source")
        if conversation_id is not None:
            conversation_id = self._validated_source_name(
                conversation_id, "conversation_id"
            )
        if not self.enabled:
            return SourcePurgeResult(source=source, deleted=0, by_kind={}, by_collection={})

        def selected(records: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
            chosen = []
            for record in records:
                metadata = record.get("metadata", {})
                if not record.get("id") or not self._metadata_owned(metadata):
                    continue
                if metadata.get("source") != source:
                    continue
                if (
                    conversation_id is not None
                    and metadata.get("conversation_id") != conversation_id
                ):
                    continue
                chosen.append(record)
            return chosen

        history_selected = selected(self._history_records())
        social_selected = selected(self._social_records())
        history_ids = [record["id"] for record in history_selected]
        social_ids = [record["id"] for record in social_selected]
        if not history_ids and not social_ids:
            return SourcePurgeResult(source=source, deleted=0, by_kind={}, by_collection={})
        if self._history_collection is not None and history_ids:
            try:
                self._history_collection.delete(ids=history_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Imported source purge failed: {error}"
                ) from error
        if self._social_collection is not None and social_ids:
            try:
                self._social_collection.delete(ids=social_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Imported source purge failed: {error}"
                ) from error
        history_set = set(history_ids)
        social_set = set(social_ids)
        self._history_memories = [
            record
            for record in self._history_memories
            if record.get("id") not in history_set
        ]
        self._social_memories = [
            record
            for record in self._social_memories
            if record.get("id") not in social_set
        ]
        by_kind: Dict[str, int] = {}
        for record in history_selected + social_selected:
            kind = record.get("metadata", {}).get("kind") or "unknown"
            by_kind[kind] = by_kind.get(kind, 0) + 1
        by_collection: Dict[str, int] = {}
        if history_ids:
            label = (
                self._history_collection_name_for_principal()
                if self._history_collection is not None
                else _MEMORY_FALLBACK_COLLECTION_LABEL
            )
            by_collection[label] = by_collection.get(label, 0) + len(history_ids)
        if social_ids:
            label = (
                self._social_collection_name_for_principal()
                if self._social_collection is not None
                else _MEMORY_FALLBACK_COLLECTION_LABEL
            )
            by_collection[label] = by_collection.get(label, 0) + len(social_ids)
        return SourcePurgeResult(
            source=source,
            deleted=len(history_ids) + len(social_ids),
            by_kind=by_kind,
            by_collection=by_collection,
        )

    def rebuild_imported_source(self, source: str) -> int:
        """Wipe one imported source's records; live memories are never touched.

        This is the wipe half of a rebuild: callers re-derive the source by
        storing records again through ``store_imported_memory`` afterwards.
        """
        return self.delete_by_source(source).deleted

    def _history_records(self) -> List[Dict[str, Any]]:
        if self._history_collection is None:
            return [dict(record) for record in self._history_memories]
        try:
            result = self._history_collection.get(include=["documents", "metadatas"])
        except Exception as error:
            raise MemoryOperationError(
                f"Imported memory could not be read: {error}"
            ) from error
        ids = result.get("ids") or []
        documents = result.get("documents") or []
        metadatas = result.get("metadatas") or []
        return [
            {
                "id": memory_id,
                "text": documents[index] if index < len(documents) else "",
                "metadata": metadatas[index] if index < len(metadatas) else {},
            }
            for index, memory_id in enumerate(ids)
        ]

    def _social_records(self) -> List[Dict[str, Any]]:
        if self._social_collection is None:
            return [dict(record) for record in self._social_memories]
        try:
            result = self._social_collection.get(include=["documents", "metadatas"])
        except Exception as error:
            raise MemoryOperationError(
                f"Social memory could not be read: {error}"
            ) from error
        ids = result.get("ids") or []
        documents = result.get("documents") or []
        metadatas = result.get("metadatas") or []
        return [
            {
                "id": memory_id,
                "text": documents[index] if index < len(documents) else "",
                "metadata": metadatas[index] if index < len(metadatas) else {},
            }
            for index, memory_id in enumerate(ids)
        ]

    def apply_imported_records(
        self,
        records: Iterable[Any],
        *,
        source: str,
        exclude_conversation_ids: Optional[Iterable[str]] = None,
    ) -> ImportApplicationResult:
        """Apply parsed import records to the store with per-record exclusion.

        Records are ChatRecord objects (or any object with the same fields)
        from a chat_import provider. ``source`` is the provider source axis
        value and every record must agree with it. Conversations listed in
        ``exclude_conversation_ids`` (the plugin/UI inverse-exclusion list,
        an iterable of ids — a bare string is rejected) and records the
        parser flagged ``is_do_not_remember`` never reach the store; the
        exclusion list is honored first when both apply. Flagged records
        without a string conversation_id are skipped unlisted (contract-valid
        ChatRecords always carry non-empty ids). The whole
        pending batch is validated before anything is stored, so an invalid
        record raises ValueError without storing anything. A
        ``memory_scope`` other than "personal" is refused: social corpora
        never merge into personal memory. ``provenance["record_kind"] ==
        "project_context"`` stores kind "imported-memory"; everything else
        stores "imported-chat-gist".
        """
        source = self._validated_source_name(source, "source")
        excluded_ids = self._validated_exclusion_set(exclude_conversation_ids)
        pending = []
        skipped_excluded: List[str] = []
        skipped_do_not_remember: List[str] = []
        for record in records:
            conversation_id = getattr(record, "conversation_id", None)
            if isinstance(conversation_id, str) and conversation_id in excluded_ids:
                skipped_excluded.append(conversation_id)
                continue
            if getattr(record, "is_do_not_remember", False):
                if isinstance(conversation_id, str):
                    skipped_do_not_remember.append(conversation_id)
                continue
            pending.append(record)
        for record in pending:
            self._validated_import_record(record, source)
        record_ids: List[str] = []
        for record in pending:
            memory_id = self.store_imported_memory(
                text=record.gist,
                source=source,
                kind=self._import_record_kind(record),
                conversation_id=record.conversation_id,
                export_sha=self._import_export_sha(record),
                title=getattr(record, "title", ""),
                confidence=getattr(record, "confidence", None),
                created=self._imported_timestamp(record.created),
                updated=self._imported_timestamp(record.updated),
                effective_time=self._imported_timestamp(record.effective_time),
            )
            if memory_id:
                record_ids.append(memory_id)
                self._record_chat_backfill(record, memory_id)
        return ImportApplicationResult(
            source=source,
            stored=len(record_ids),
            record_ids=tuple(record_ids),
            skipped_excluded=tuple(skipped_excluded),
            skipped_do_not_remember=tuple(skipped_do_not_remember),
        )

    def bind_chat_backfill(self, writer: Optional[Any]) -> None:
        """Write imported conversations into the file-backed chat store (#541)."""

        self._chat_backfill = writer

    def _record_chat_backfill(self, record: Any, memory_id: str) -> None:
        """Best-effort file-backed backfill; the import itself always wins."""

        if self._chat_backfill is None:
            return
        try:
            self._chat_backfill.record_imported(record, memory_id)
        except Exception as error:
            logger.warning(
                "[MemoryManager] chat backfill failed for %s: %s",
                getattr(record, "conversation_id", "?"),
                error,
            )

    @staticmethod
    def _validated_exclusion_set(
        exclude_conversation_ids: Optional[Iterable[str]],
    ) -> set:
        if isinstance(exclude_conversation_ids, str):
            raise ValueError(
                "exclude_conversation_ids must be an iterable of conversation "
                "ids, not a single string"
            )
        excluded: set = set()
        for conversation_id in exclude_conversation_ids or ():
            if (
                not isinstance(conversation_id, str)
                or not conversation_id.strip()
                or conversation_id != conversation_id.strip()
            ):
                raise ValueError(
                    "exclude_conversation_ids entries must be non-empty trimmed strings"
                )
            excluded.add(conversation_id)
        return excluded

    def _validated_import_record(self, record: Any, source: str) -> None:
        conversation_id = getattr(record, "conversation_id", None)
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise ValueError(
                "imported record conversation_id must be a non-empty string"
            )
        record_source = getattr(record, "source", None)
        if record_source != source:
            raise ValueError(
                f"imported record source {record_source!r} does not match "
                f"import source {source!r}"
            )
        scope = getattr(record, "memory_scope", _PERSONAL_MEMORY_SCOPE)
        if scope != _PERSONAL_MEMORY_SCOPE:
            raise ValueError(
                f"refusing to import {scope!r}-scoped conversation "
                f"{conversation_id!r} into personal memory"
            )
        gist = getattr(record, "gist", "")
        if not isinstance(gist, str) or not gist.strip():
            raise ValueError(
                f"imported conversation {conversation_id!r} has no gist content"
            )
        title = getattr(record, "title", "")
        if not isinstance(title, str):
            raise ValueError("imported record title must be a string")
        provenance = getattr(record, "provenance", None)
        if provenance is None:
            provenance = {}
        if not isinstance(provenance, Mapping):
            raise ValueError("imported record provenance must be a mapping")
        export_sha = provenance.get("export_sha")
        if export_sha is not None and not isinstance(export_sha, str):
            raise ValueError("imported record export_sha must be a string")
        for field in ("created", "updated", "effective_time"):
            value = getattr(record, field, None)
            if value is not None and not isinstance(value, datetime):
                raise ValueError(f"imported record {field} must be a datetime or None")
        self._validated_confidence(getattr(record, "confidence", None))

    @staticmethod
    def _import_record_kind(record: Any) -> str:
        provenance = getattr(record, "provenance", None) or {}
        if provenance.get("record_kind") == _RECORD_KIND_PROJECT_CONTEXT:
            return "imported-memory"
        return "imported-chat-gist"

    @staticmethod
    def _import_export_sha(record: Any) -> Optional[str]:
        provenance = getattr(record, "provenance", None) or {}
        return provenance.get("export_sha")

    @staticmethod
    def _imported_timestamp(value: Optional[datetime]) -> Optional[str]:
        return value.isoformat() if value is not None else None

    def apply_social_records(
        self,
        records: Iterable[Any],
        *,
        source: str,
        author_ids_by_conversation: Optional[Mapping[str, Iterable[str]]] = None,
        exclude_conversation_ids: Optional[Iterable[str]] = None,
    ) -> SocialApplicationResult:
        """Apply parsed social records to the social corpus with consent.

        Records are ChatRecord objects (or any object with the same fields)
        with ``memory_scope == "social"`` — personal-scoped records are
        refused with ValueError. ``author_ids_by_conversation`` maps each
        conversation id to the participating author ids (the same consent
        lists the caller configured the provider with); a conversation with
        no identity entry, or with any author id the manager's consent
        config does not accept, is refused. Conversations listed in
        ``exclude_conversation_ids`` and records flagged
        ``is_do_not_remember`` never reach the store. The whole pending
        batch is validated before anything is stored, so an invalid record
        raises ValueError without storing anything.
        """
        source = self._validated_source_name(source, "source")
        excluded_ids = self._validated_exclusion_set(exclude_conversation_ids)
        identities = self._validated_author_identity_mapping(
            author_ids_by_conversation
        )
        pending = []
        skipped_excluded: List[str] = []
        skipped_do_not_remember: List[str] = []
        for record in records:
            conversation_id = getattr(record, "conversation_id", None)
            if isinstance(conversation_id, str) and conversation_id in excluded_ids:
                skipped_excluded.append(conversation_id)
                continue
            if getattr(record, "is_do_not_remember", False):
                if isinstance(conversation_id, str):
                    skipped_do_not_remember.append(conversation_id)
                continue
            pending.append(record)
        for record in pending:
            self._validated_social_record(record, source, identities)
        record_ids: List[str] = []
        for record in pending:
            memory_id = self._store_social_chat_record(
                record, source, identities[record.conversation_id]
            )
            if memory_id:
                record_ids.append(memory_id)
        return SocialApplicationResult(
            source=source,
            stored=len(record_ids),
            record_ids=tuple(record_ids),
            skipped_excluded=tuple(skipped_excluded),
            skipped_do_not_remember=tuple(skipped_do_not_remember),
        )

    def _validated_author_identity_mapping(
        self, value: Any
    ) -> Dict[str, Tuple[str, ...]]:
        if value is None:
            return {}
        if not isinstance(value, Mapping):
            raise ValueError(
                "author_ids_by_conversation must be a mapping of conversation "
                "id to author ids"
            )
        identities: Dict[str, Tuple[str, ...]] = {}
        for conversation_id, authors in value.items():
            if not isinstance(conversation_id, str) or not conversation_id.strip():
                raise ValueError(
                    "author_ids_by_conversation keys must be non-empty strings"
                )
            if isinstance(authors, str):
                raise ValueError(
                    "author_ids_by_conversation values must be iterables of "
                    "author ids, not a single string"
                )
            authors = tuple(self._validated_author_id_set(authors, "author ids"))
            if not authors:
                raise ValueError(
                    f"conversation {conversation_id!r} has no author ids"
                )
            identities[conversation_id] = authors
        return identities

    def _validated_social_record(
        self, record: Any, source: str, identities: Mapping[str, Tuple[str, ...]]
    ) -> None:
        conversation_id = getattr(record, "conversation_id", None)
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise ValueError("social record conversation_id must be a non-empty string")
        record_source = getattr(record, "source", None)
        if record_source != source:
            raise ValueError(
                f"social record source {record_source!r} does not match "
                f"social source {source!r}"
            )
        scope = getattr(record, "memory_scope", None)
        if scope != _SOCIAL_MEMORY_SCOPE:
            raise ValueError(
                f"refusing to store {scope!r}-scoped conversation "
                f"{conversation_id!r} in the social corpus"
            )
        gist = getattr(record, "gist", "")
        if not isinstance(gist, str) or not gist.strip():
            raise ValueError(
                f"social conversation {conversation_id!r} has no gist content"
            )
        title = getattr(record, "title", "")
        if not isinstance(title, str):
            raise ValueError("social record title must be a string")
        provenance = getattr(record, "provenance", None)
        if provenance is None:
            provenance = {}
        if not isinstance(provenance, Mapping):
            raise ValueError("social record provenance must be a mapping")
        export_sha = provenance.get("export_sha")
        if export_sha is not None and not isinstance(export_sha, str):
            raise ValueError("social record export_sha must be a string")
        for field in ("created", "updated", "effective_time"):
            value = getattr(record, field, None)
            if value is not None and not isinstance(value, datetime):
                raise ValueError(f"social record {field} must be a datetime or None")
        self._validated_confidence(getattr(record, "confidence", None))
        self._validated_msg_counts(getattr(record, "msg_counts", None))
        author_ids = identities.get(conversation_id)
        if not author_ids:
            raise ValueError(
                f"social conversation {conversation_id!r} has no author "
                f"identity; refusing to store without consent evidence"
            )
        for author_id in author_ids:
            if not self._social_consented(author_id, conversation_id):
                raise ValueError(
                    f"refusing to store social conversation "
                    f"{conversation_id!r}: author {author_id!r} is not opted in"
                )

    def _store_social_chat_record(
        self, record: Any, source: str, author_ids: Tuple[str, ...]
    ) -> Optional[str]:
        provenance = getattr(record, "provenance", None) or {}
        return self.store_social_memory(
            text=record.gist,
            source=source,
            author_id=self._social_primary_author(author_ids),
            channel_id=provenance.get("channel_id") or record.conversation_id,
            guild_id=provenance.get("guild_id") or "",
            conversation_id=record.conversation_id,
            author_ids=author_ids,
            export_sha=provenance.get("export_sha"),
            title=getattr(record, "title", ""),
            msg_counts=getattr(record, "msg_counts", None),
            confidence=getattr(record, "confidence", None),
            created=self._imported_timestamp(record.created),
            updated=self._imported_timestamp(record.updated),
            effective_time=self._imported_timestamp(record.effective_time),
        )

    def _social_primary_author(self, author_ids: Tuple[str, ...]) -> str:
        own_ids = [
            author_id
            for author_id in sorted(author_ids)
            if author_id in self._social_own_author_ids
        ]
        if own_ids:
            return own_ids[0]
        return sorted(author_ids)[0]

    def import_source_summaries(self) -> List[Dict[str, Any]]:
        """Answer "what did I import" per source: counts, kinds, date windows.

        One summary per imported source present in this principal's history
        store, sorted by source name. Windows come from parsed
        ``effective_time`` stamps only (UTC-normalized ISO); records without
        one are counted as ``undated`` and never widen the window. Live
        memories are not part of the import manifest.
        """
        grouped: Dict[str, Dict[str, Any]] = {}
        for record in self._history_records():
            metadata = record.get("metadata", {})
            if not self._metadata_owned(metadata):
                continue
            source = metadata.get("source")
            if not source:
                continue
            summary = grouped.setdefault(
                source,
                {
                    "source": source,
                    "records": 0,
                    "conversations": set(),
                    "kinds": {},
                    "undated": 0,
                    "earliest": None,
                    "latest": None,
                    "export_shas": set(),
                },
            )
            summary["records"] += 1
            kind = metadata.get("kind") or "unknown"
            summary["kinds"][kind] = summary["kinds"].get(kind, 0) + 1
            conversation_id = metadata.get("conversation_id")
            if conversation_id:
                summary["conversations"].add(conversation_id)
            export_sha = metadata.get("export_sha")
            if export_sha:
                summary["export_shas"].add(export_sha)
            effective = self._parsed_effective_time(metadata)
            if effective is None:
                summary["undated"] += 1
            else:
                if summary["earliest"] is None or effective < summary["earliest"]:
                    summary["earliest"] = effective
                if summary["latest"] is None or effective > summary["latest"]:
                    summary["latest"] = effective
        summaries = []
        for source in sorted(grouped):
            summary = grouped[source]
            summary["conversations"] = len(summary["conversations"])
            summary["export_shas"] = sorted(summary["export_shas"])
            summary["kinds"] = dict(sorted(summary["kinds"].items()))
            if summary["earliest"] is not None:
                summary["earliest"] = summary["earliest"].isoformat()
            if summary["latest"] is not None:
                summary["latest"] = summary["latest"].isoformat()
            summaries.append(summary)
        return summaries

    def retrieve(
        self,
        query: str,
        k: Optional[int] = None,
        include_kinds: Optional[Iterable[str]] = _DEFAULT_INCLUDE_KINDS,
        tags: Optional[List[str]] = None,
        *,
        time_start: Optional[str] = None,
        time_end: Optional[str] = None,
        sort_by_time: bool = False,
    ) -> List[Dict[str, Any]]:
        """Retrieve memories by similarity, merged across sources.

        Live memories and imported backfill are queried and merged with
        per-source rank weights (live outranks imported at equal similarity by
        default). Similarity stays the primary ranking signal; time bounds
        filter dated records, undated records are damped instead of hidden or
        fabricated. ``sort_by_time`` flips the ordering to newest-first
        (undated last).
        """
        if not self.enabled:
            return []
        query = query.strip()
        if not query:
            return []

        start_bound = (
            _parse_iso_timestamp(time_start, "time_start")
            if time_start is not None
            else None
        )
        end_bound = (
            _parse_iso_timestamp(time_end, "time_end")
            if time_end is not None
            else None
        )
        if start_bound is not None and end_bound is not None and start_bound > end_bound:
            raise ValueError("time_start must not be after time_end")

        limit = int(k or self.top_k)
        kinds = set(include_kinds) if include_kinds else None
        tag_list = self._normalize_tags(tags)

        if self._collection is None:
            return self._retrieve_local(
                query, limit, kinds, tag_list, start_bound, end_bound, sort_by_time
            )
        try:
            return self._retrieve_chroma(
                query, limit, kinds, tag_list, start_bound, end_bound, sort_by_time
            )
        except Exception as error:
            self._use_local_fallback(error)
            return self._retrieve_local(
                query, limit, kinds, tag_list, start_bound, end_bound, sort_by_time
            )

    def retrieve_social(self, query: str, k: Optional[int] = None) -> List[Dict[str, Any]]:
        """Retrieve social-corpus records as attributed extra context.

        Queries only the social collection; results never enter
        ``retrieve()`` and injection renders them under the distinct
        "Social context:" block, never as the user's own statements or
        preferences. Entries carry speaker attribution (``author_id``,
        ``author_ids``, ``author_handle``, ``own``), channel and guild
        context, and real timestamps; undated entries are damped and never
        assigned a fabricated date. Social records rank below live and
        imported memories by default weight.
        """
        if not self.enabled:
            return []
        query = query.strip()
        if not query:
            return []
        limit = int(k or self.top_k)
        if self._social_collection is None:
            return self._retrieve_social_local(query, limit)
        try:
            return self._retrieve_social_chroma(query, limit)
        except Exception as error:
            self._use_local_fallback(error)
            return self._retrieve_social_local(query, limit)

    def _retrieve_social_chroma(self, query: str, limit: int) -> List[Dict[str, Any]]:
        candidate_count = max(limit * 3, limit)
        entries = self._query_social_collection(
            self._social_collection, query, candidate_count
        )
        return self._apply_time_awareness(
            entries, limit, None, None, False, distance_scores=True
        )

    def _query_social_collection(
        self, collection, query: str, candidate_count: int
    ) -> List[Dict[str, Any]]:
        query_kwargs: Dict[str, Any] = {
            "query_texts": [query],
            "n_results": candidate_count,
        }
        if not self._local_owner:
            query_kwargs["where"] = {"principal_id": self.principal_id}
        result = collection.query(**query_kwargs)
        documents = (result.get("documents") or [[]])[0]
        ids = (result.get("ids") or [[]])[0]
        metadatas = (result.get("metadatas") or [[]])[0]
        distances = (result.get("distances") or [[]])[0]
        return [
            self._social_entry(
                ids[index] if index < len(ids) else None,
                text,
                metadatas[index] if index < len(metadatas) else {},
                distances[index] if index < len(distances) else None,
            )
            for index, text in enumerate(documents)
        ]

    def _retrieve_social_local(self, query: str, limit: int) -> List[Dict[str, Any]]:
        query_lower = self._normalize_text(query)
        query_terms = self._search_terms(query)
        entries = []
        for record in self._social_memories:
            text = record.get("text", "")
            if not text:
                continue
            normalized_text = self._normalize_text(text)
            phrase_hits = normalized_text.count(query_lower)
            if phrase_hits:
                score = -float(phrase_hits)
            else:
                text_terms = set(self._search_terms(text))
                overlap = len(set(query_terms) & text_terms)
                if overlap == 0:
                    continue
                score = -(overlap / max(1, len(set(query_terms))))
            entries.append(
                self._social_entry(
                    record.get("id"), text, record.get("metadata", {}), score
                )
            )
        return self._apply_time_awareness(
            entries, limit, None, None, False, distance_scores=False
        )

    def _social_entry(
        self,
        memory_id: Optional[str],
        text: str,
        metadata: Dict[str, Any],
        score: Optional[float],
    ) -> Dict[str, Any]:
        entry = self._retrieve_entry(memory_id, text, metadata, score)
        entry["origin"] = _SOCIAL_ORIGIN
        entry["rank_weight"] = self._rank_weight_for(
            _SOCIAL_ORIGIN, metadata.get("source")
        )
        entry["author_id"] = metadata.get("author_id") or None
        entry["author_handle"] = metadata.get("author_handle") or None
        entry["author_ids"] = self._parsed_author_ids(metadata.get("author_ids"))
        entry["own"] = bool(metadata.get("own", False))
        entry["channel_id"] = metadata.get("channel_id") or None
        entry["guild_id"] = metadata.get("guild_id") or None
        entry["msg_counts"] = self._parsed_msg_counts(metadata.get("msg_counts"))
        return entry

    @staticmethod
    def _parsed_author_ids(value: Any) -> Tuple[str, ...]:
        if not isinstance(value, str) or not value:
            return ()
        return tuple(
            dict.fromkeys(
                part for part in (item.strip() for item in value.split(",")) if part
            )
        )

    @staticmethod
    def _parsed_msg_counts(value: Any) -> Optional[Dict[str, int]]:
        if not isinstance(value, str) or not value:
            return None
        try:
            parsed = json.loads(value)
        except ValueError:
            return None
        if not isinstance(parsed, dict):
            return None
        return parsed

    def list_memories(
        self,
        limit: int = 50,
        include_kinds: Optional[Iterable[str]] = None,
        tags: Optional[List[str]] = None,
        session_id: Optional[str] = None,
    ) -> List[Dict[str, Any]]:
        """List stored memories newest-first without semantic ranking."""
        if not self.enabled:
            return []
        kinds = set(include_kinds) if include_kinds else None
        tag_list = self._normalize_tags(tags)
        records = self._all_records(require_persistent=True) + self._history_records()
        matches = [
            record
            for record in records
            if self._matches_filters(record.get("metadata", {}), kinds, tag_list)
            and (
                session_id is None
                or record.get("metadata", {}).get("session_id") == session_id
            )
        ]
        matches.sort(key=self._created_sort_key, reverse=True)
        return matches[:max(0, int(limit))]

    @staticmethod
    def _created_sort_key(record: Dict[str, Any]) -> datetime:
        value = record.get("metadata", {}).get("created_at")
        if value:
            try:
                return _parse_iso_timestamp(value, "created_at")
            except ValueError:
                return datetime.min.replace(tzinfo=timezone.utc)
        return datetime.min.replace(tzinfo=timezone.utc)

    def forget(
        self,
        *,
        memory_id: Optional[str] = None,
        query: Optional[str] = None,
        session_id: Optional[str] = None,
        all_memories: bool = False,
        include_kinds: Optional[Iterable[str]] = None,
        tags: Optional[List[str]] = None,
        return_records: bool = False,
    ) -> Union[int, List[Dict[str, Any]]]:
        """Permanently delete memories selected by one explicit scope.

        With ``return_records=True`` the return value is one receipt dict
        (id, kind, bounded text) per deleted record instead of the count.
        """
        selectors = sum(
            bool(value)
            for value in (memory_id, (query or "").strip(), session_id, all_memories)
        )
        if selectors != 1:
            raise ValueError("Choose exactly one memory deletion scope")
        if not self.enabled:
            return 0

        kinds = set(include_kinds) if include_kinds else None
        tag_list = self._normalize_tags(tags)
        records = self._all_records(require_persistent=True)
        selected_ids = []
        receipts = []
        for record in records:
            metadata = record.get("metadata", {})
            if not self._matches_filters(metadata, kinds, tag_list):
                continue
            if memory_id and record.get("id") != memory_id:
                continue
            if session_id and metadata.get("session_id") != session_id:
                continue
            if query and not self._text_matches_query(record.get("text", ""), query):
                continue
            selected_ids.append(record.get("id"))
            if return_records:
                receipts.append(
                    {
                        "id": record.get("id"),
                        "kind": metadata.get("kind", ""),
                        "text": record.get("text", "")[:120],
                    }
                )

        selected_ids = [memory_id for memory_id in selected_ids if memory_id]
        if self._collection is not None and selected_ids:
            try:
                self._collection.delete(ids=selected_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Persistent memory deletion failed: {error}"
                ) from error

        selected = set(selected_ids)
        self._memories = [
            record for record in self._memories if record.get("id") not in selected
        ]
        if session_id:
            self.sessions.pop(session_id, None)
            if self.current_session_id == session_id:
                self.current_session_id = None
        if all_memories:
            self.sessions.clear()
            self.current_session_id = None
        if return_records:
            return receipts
        return len(selected_ids)

    def clear_principal_state(self) -> None:
        """Destroy all state owned by this bound principal."""
        if self._collection is not None:
            try:
                records = self._all_records(require_persistent=True)
                ids = [record.get("id") for record in records if record.get("id")]
                owned_ids = [
                    memory_id
                    for memory_id, record in zip(ids, [r for r in records if r.get("id")])
                    if self._metadata_owned(record.get("metadata", {}))
                ]
                if owned_ids:
                    self._collection.delete(ids=owned_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Principal memory teardown failed: {error}"
                ) from error
        if self._history_collection is not None:
            try:
                records = self._history_records()
                owned_ids = [
                    record["id"]
                    for record in records
                    if record.get("id")
                    and self._metadata_owned(record.get("metadata", {}))
                ]
                if owned_ids:
                    self._history_collection.delete(ids=owned_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Principal memory teardown failed: {error}"
                ) from error
        if self._social_collection is not None:
            try:
                records = self._social_records()
                owned_ids = [
                    record["id"]
                    for record in records
                    if record.get("id")
                    and self._metadata_owned(record.get("metadata", {}))
                ]
                if owned_ids:
                    self._social_collection.delete(ids=owned_ids)
            except Exception as error:
                raise MemoryOperationError(
                    f"Principal memory teardown failed: {error}"
                ) from error
        self._memories.clear()
        self._history_memories.clear()
        self._social_memories.clear()
        self.sessions.clear()
        self.current_session_id = None

    def _all_records(self, require_persistent: bool = False) -> List[Dict[str, Any]]:
        if self._collection is None:
            if require_persistent and self.persist_directory and self.health_error:
                raise MemoryOperationError("Persistent memory is unavailable")
            return [dict(record) for record in self._memories]
        try:
            result = self._collection.get(include=["documents", "metadatas"])
            ids = result.get("ids") or []
            documents = result.get("documents") or []
            metadatas = result.get("metadatas") or []
            return [
                {
                    "id": memory_id,
                    "text": documents[index] if index < len(documents) else "",
                    "metadata": metadatas[index] if index < len(metadatas) else {},
                }
                for index, memory_id in enumerate(ids)
            ]
        except Exception as error:
            if require_persistent:
                raise MemoryOperationError(
                    f"Persistent memory could not be read: {error}"
                ) from error
            self._use_local_fallback(error)
            return [dict(record) for record in self._memories]

    def _retrieve_chroma(
        self,
        query: str,
        limit: int,
        kinds: Optional[set[str]],
        tags: List[str],
        start_bound: Optional[datetime],
        end_bound: Optional[datetime],
        sort_by_time: bool,
    ) -> List[Dict[str, Any]]:
        candidate_count = max(limit * 3, limit)
        entries: List[Dict[str, Any]] = []
        for collection, origin in self._chroma_targets():
            entries.extend(
                self._query_source_collection(
                    collection, origin, query, candidate_count, kinds, tags
                )
            )
        return self._apply_time_awareness(
            entries, limit, start_bound, end_bound, sort_by_time, distance_scores=True
        )

    def _chroma_targets(self) -> List[Tuple[Any, str]]:
        targets = [(self._collection, _LIVE_ORIGIN)]
        if self._history_collection is not None:
            targets.append((self._history_collection, _IMPORTED_ORIGIN))
        return targets

    def _query_source_collection(
        self,
        collection,
        origin: str,
        query: str,
        candidate_count: int,
        kinds: Optional[set[str]],
        tags: List[str],
    ) -> List[Dict[str, Any]]:
        query_kwargs: Dict[str, Any] = {
            "query_texts": [query],
            "n_results": candidate_count,
        }
        if not self._local_owner:
            query_kwargs["where"] = {"principal_id": self.principal_id}
        result = collection.query(**query_kwargs)
        documents = (result.get("documents") or [[]])[0]
        ids = (result.get("ids") or [[]])[0]
        metadatas = (result.get("metadatas") or [[]])[0]
        distances = (result.get("distances") or [[]])[0]

        entries = []
        for idx, text in enumerate(documents):
            metadata = metadatas[idx] if idx < len(metadatas) else {}
            if not self._matches_filters(metadata, kinds, tags):
                continue
            entry = self._retrieve_entry(
                ids[idx] if idx < len(ids) else None,
                text,
                metadata,
                distances[idx] if idx < len(distances) else None,
            )
            entry["origin"] = origin
            entry["rank_weight"] = self._rank_weight_for(origin, metadata.get("source"))
            entries.append(entry)
        return entries

    def _rank_weight_for(self, origin: str, source_name: Optional[str]) -> float:
        if source_name:
            weight = self._source_rank_weights.get(source_name)
            if weight is not None:
                return weight
        if origin == _LIVE_ORIGIN:
            return self._source_rank_weights.get(_LIVE_ORIGIN, DEFAULT_LIVE_RANK_WEIGHT)
        if origin == _SOCIAL_ORIGIN:
            return self._source_rank_weights.get(
                _SOCIAL_ORIGIN, DEFAULT_SOCIAL_RANK_WEIGHT
            )
        return self._source_rank_weights.get(
            _IMPORTED_ORIGIN, DEFAULT_IMPORTED_RANK_WEIGHT
        )

    def _retrieve_local(
        self,
        query: str,
        limit: int,
        kinds: Optional[set[str]],
        tags: List[str],
        start_bound: Optional[datetime],
        end_bound: Optional[datetime],
        sort_by_time: bool,
    ) -> List[Dict[str, Any]]:
        query_lower = self._normalize_text(query)
        query_terms = self._search_terms(query)
        entries = []
        for store, origin in (
            (self._memories, _LIVE_ORIGIN),
            (self._history_memories, _IMPORTED_ORIGIN),
        ):
            for record in store:
                metadata = record.get("metadata", {})
                if not self._matches_filters(metadata, kinds, tags):
                    continue
                text = record.get("text", "")
                if not text:
                    continue
                normalized_text = self._normalize_text(text)
                phrase_hits = normalized_text.count(query_lower)
                if phrase_hits:
                    score = -float(phrase_hits)
                else:
                    text_terms = set(self._search_terms(text))
                    overlap = len(set(query_terms) & text_terms)
                    if overlap == 0:
                        continue
                    score = -(overlap / max(1, len(set(query_terms))))
                entry = self._retrieve_entry(record.get("id"), text, metadata, score)
                entry["origin"] = origin
                entry["rank_weight"] = self._rank_weight_for(
                    origin, metadata.get("source")
                )
                entries.append(entry)

        return self._apply_time_awareness(
            entries, limit, start_bound, end_bound, sort_by_time, distance_scores=False
        )

    def _retrieve_entry(
        self,
        memory_id: Optional[str],
        text: str,
        metadata: Dict[str, Any],
        score: Optional[float],
    ) -> Dict[str, Any]:
        created = metadata.get("created") or metadata.get("created_at")
        updated = metadata.get("updated") or metadata.get("updated_at") or created
        effective_time = metadata.get("effective_time")
        confidence = metadata.get("confidence")
        return {
            "id": memory_id,
            "text": text,
            "metadata": metadata,
            "score": score,
            "created": created,
            "updated": updated,
            "effective_time": effective_time,
            "dated": self._parsed_effective_time(metadata) is not None,
            "origin": _LIVE_ORIGIN,
            "source": metadata.get("source"),
            "conversation_id": metadata.get("conversation_id") or None,
            "export_sha": metadata.get("export_sha") or None,
            "title": metadata.get("title") or None,
            "confidence": float(confidence) if confidence is not None else None,
        }

    def _parsed_effective_time(self, metadata: Dict[str, Any]) -> Optional[datetime]:
        value = metadata.get("effective_time")
        if not value:
            return None
        try:
            return _parse_iso_timestamp(value, "effective_time")
        except ValueError:
            return None

    def _apply_time_awareness(
        self,
        entries: List[Dict[str, Any]],
        limit: int,
        start_bound: Optional[datetime],
        end_bound: Optional[datetime],
        sort_by_time: bool,
        *,
        distance_scores: bool,
    ) -> List[Dict[str, Any]]:
        kept = []
        for entry in entries:
            effective = self._parsed_effective_time(entry["metadata"])
            if effective is not None:
                if start_bound is not None and effective < start_bound:
                    continue
                if end_bound is not None and effective > end_bound:
                    continue
            kept.append((entry, effective))

        if sort_by_time:
            ranked = self._sorted_by_time(kept, distance_scores=distance_scores)
        else:
            ranked = self._ranked_with_time_damping(
                kept, distance_scores=distance_scores
            )
        return [self._public_entry(entry) for entry in ranked[:limit]]

    @staticmethod
    def _public_entry(entry: Dict[str, Any]) -> Dict[str, Any]:
        return {key: value for key, value in entry.items() if key != "rank_weight"}

    def _sorted_by_time(
        self,
        kept: List[Tuple[Dict[str, Any], Optional[datetime]]],
        *,
        distance_scores: bool,
    ) -> List[Dict[str, Any]]:
        ordered = sorted(
            kept,
            key=lambda pair: self._weighted_similarity_key(
                pair[0], distance_scores=distance_scores
            ),
        )
        dated = [pair for pair in ordered if pair[1] is not None]
        undated = [pair for pair in ordered if pair[1] is None]
        dated.sort(key=lambda pair: pair[1], reverse=True)
        return [entry for entry, _ in dated + undated]

    def _ranked_with_time_damping(
        self,
        kept: List[Tuple[Dict[str, Any], Optional[datetime]]],
        *,
        distance_scores: bool,
    ) -> List[Dict[str, Any]]:
        def order_key(pair: Tuple[Dict[str, Any], Optional[datetime]]) -> Tuple[float, float]:
            entry, effective = pair
            weighted = self._weighted_similarity_key(
                entry, distance_scores=distance_scores
            )
            if effective is not None:
                damped = weighted
            elif distance_scores:
                damped = weighted / _UNDATED_RANK_DAMPING
            else:
                damped = weighted * _UNDATED_RANK_DAMPING
            recency = -effective.timestamp() if effective is not None else float("inf")
            return (damped, recency)

        return [entry for entry, _ in sorted(kept, key=order_key)]

    def _weighted_similarity_key(
        self, entry: Dict[str, Any], *, distance_scores: bool
    ) -> float:
        raw = self._similarity_key(entry)
        weight = entry.get("rank_weight")
        if weight is None:
            return raw
        return raw / weight if distance_scores else raw * weight

    @staticmethod
    def _similarity_key(entry: Dict[str, Any]) -> float:
        score = entry.get("score")
        return float(score) if score is not None else 0.0

    def _store_memory(
        self,
        text: str,
        kind: str,
        tags: Optional[List[str]],
        session_id: Optional[str],
        source: str,
        created: Optional[str] = None,
        updated: Optional[str] = None,
        effective_time: Optional[str] = None,
    ) -> Optional[str]:
        if not self.enabled:
            return None
        text = (text or "").strip()
        if not text:
            return None

        now_iso = datetime.now(timezone.utc).isoformat()
        created_iso = self._resolved_timestamp(created, "created", now_iso)
        updated_iso = self._resolved_timestamp(updated, "updated", created_iso)
        effective_iso = self._resolved_timestamp(
            effective_time, "effective_time", created_iso
        )

        if kind == "fact":
            duplicate_id = self._find_duplicate_fact(text)
            if duplicate_id is not None:
                return duplicate_id

        memory_id = str(uuid.uuid4())
        tag_list = self._normalize_tags(tags)
        tag_string = ",".join(tag_list)
        metadata = {
            "kind": kind,
            "tags": tag_string,
            "session_id": session_id or "",
            "source": source,
            "created_at": created_iso,
            "updated_at": updated_iso,
            "effective_time": effective_iso,
            "principal_id": self.principal_id,
        }

        return self._persist_record(
            self._collection, memory_id, text, metadata, tag_list, self._memories
        )

    def _persist_record(
        self,
        collection,
        memory_id: str,
        text: str,
        metadata: Dict[str, Any],
        tag_list: List[str],
        fallback_store: List[Dict[str, Any]],
    ) -> str:
        if collection is None:
            fallback_store.append(
                {
                    "id": memory_id,
                    "text": text,
                    "metadata": {**metadata, "tags": tag_list},
                }
            )
            return memory_id
        try:
            collection.upsert(
                ids=[memory_id],
                documents=[text],
                metadatas=[metadata],
            )
            return memory_id
        except Exception as error:
            self._use_local_fallback(error)
            fallback_store.append(
                {
                    "id": memory_id,
                    "text": text,
                    "metadata": {**metadata, "tags": tag_list},
                }
            )
            return memory_id

    @staticmethod
    def _resolved_timestamp(value: Optional[str], field: str, default: str) -> str:
        if value is None:
            return default
        _parse_iso_timestamp(value, field)
        return value.strip()

    def _find_duplicate_fact(self, text: str) -> Optional[str]:
        normalized = self._normalize_text(text)
        try:
            records = self._all_records()
        except Exception:
            return None
        for record in records:
            metadata = record.get("metadata", {})
            if not self._metadata_owned(metadata):
                continue
            if metadata.get("kind") != "fact":
                continue
            if self._normalize_text(record.get("text", "")) == normalized:
                return record.get("id")
        return None

    def _metadata_owned(self, metadata: Dict[str, Any]) -> bool:
        owner = metadata.get("principal_id")
        if owner == self.principal_id:
            return True
        return self._local_owner and not owner

    @staticmethod
    def _normalize_text(text: str) -> str:
        return " ".join((text or "").casefold().split())

    @classmethod
    def _search_terms(cls, text: str) -> List[str]:
        words = re.findall(r"[\w'-]+", cls._normalize_text(text))
        meaningful = [
            word for word in words if len(word) > 1 and word not in _SEARCH_STOP_WORDS
        ]
        return meaningful or words

    @classmethod
    def _text_matches_query(cls, text: str, query: str) -> bool:
        normalized_text = cls._normalize_text(text)
        normalized_query = cls._normalize_text(query)
        if normalized_query and normalized_query in normalized_text:
            return True
        query_terms = set(cls._search_terms(query))
        return bool(query_terms) and query_terms.issubset(set(cls._search_terms(text)))

    def _normalize_tags(self, tags: Optional[List[str]]) -> List[str]:
        if not tags:
            return []
        cleaned = [str(tag).strip() for tag in tags if str(tag).strip()]
        return list(dict.fromkeys(cleaned))

    def _matches_filters(
        self,
        metadata: Dict[str, Any],
        kinds: Optional[set[str]],
        tags: List[str],
    ) -> bool:
        if not self._metadata_owned(metadata):
            return False
        if kinds is not None:
            kind_value = metadata.get("kind")
            if kind_value not in kinds:
                return False
        if not tags:
            return True
        stored_tags = metadata.get("tags")
        if isinstance(stored_tags, str):
            stored = {tag.strip() for tag in stored_tags.split(",") if tag.strip()}
        elif isinstance(stored_tags, list):
            stored = {str(tag).strip() for tag in stored_tags if str(tag).strip()}
        else:
            stored = set()
        return all(tag in stored for tag in tags)


def build_memory_manager(
    config: Optional[Dict[str, Any]] = None,
    embedding_function: Optional[EmbeddingFunction] = None,
    *,
    principal: Optional[Any] = None,
) -> MemoryManager:
    settings = config or {}
    return MemoryManager(
        collection_name=settings.get("collection_name", "zara_memory"),
        persist_directory=settings.get("persist_directory"),
        embedding_model=settings.get("embedding_model") or "nomic-embed-text",
        enabled=bool(settings.get("enabled", True)),
        top_k=int(settings.get("top_k", 5)),
        embedding_function=embedding_function,
        settings=settings,
        history_collection_name=settings.get("history_collection_name", "zara_ai_history"),
        social_collection_name=settings.get("social_collection_name", "zara_social"),
        principal=principal,
        source_rank_weights=settings.get("source_rank_weights"),
        social_own_author_ids=settings.get("social_own_author_ids"),
        social_allowed_author_ids=settings.get("social_allowed_author_ids"),
        social_allowed_author_ids_by_channel=settings.get(
            "social_allowed_author_ids_by_channel"
        ),
    )
