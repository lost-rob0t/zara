"""ChatRecord — the normalized conversation contract shared by every chat importer.

A ChatRecord is the provider-independent projection of one imported
conversation. Providers convert format-specific archives (ChatGPT exports,
Discord dumps, ...) into ChatRecords; memory-side consumers (dated memory
records, imported-history collections) consume them without knowing the
source format.

Undated conversations: real exports contain conversations whose timestamps
were lost (imports, shared chats, storage migrations). A ChatRecord never
fabricates dates — created/updated/effective_time stay None — and its
confidence is deterministically damped by
UNDATED_RECORD_CONFIDENCE_DAMPING so downstream retrieval ranks undated
backfill below dated content of equal similarity. Any single datetime
anchor (created, updated, or effective_time) suppresses the damping.
"""

from __future__ import annotations

from dataclasses import dataclass
from datetime import datetime
from types import MappingProxyType
from typing import Mapping, Optional

UNDATED_RECORD_CONFIDENCE_DAMPING = 0.5


def _require_non_empty_str(field_name: str, value: object) -> None:
    if not isinstance(value, str) or not value:
        raise ValueError(f"{field_name} must be a non-empty string")


@dataclass(frozen=True)
class ChatRecord:
    """One imported conversation, normalized across providers.

    provenance must carry at least an "export_sha" entry (see
    zara.chat_import.digest.export_sha) so imported content stays
    traceable to the exact archive bytes it was derived from.
    """

    conversation_id: str
    source: str
    title: str
    created: Optional[datetime]
    updated: Optional[datetime]
    effective_time: Optional[datetime]
    gist: str
    model_era: Optional[str]
    msg_counts: Mapping[str, int]
    memory_scope: str = "personal"
    is_do_not_remember: bool = False
    confidence: float = 1.0
    provenance: Mapping[str, str] = MappingProxyType({})

    def __post_init__(self) -> None:
        _require_non_empty_str("conversation_id", self.conversation_id)
        _require_non_empty_str("source", self.source)
        _require_non_empty_str("title", self.title)
        _require_non_empty_str("memory_scope", self.memory_scope)
        for field_name in ("created", "updated", "effective_time"):
            value = getattr(self, field_name)
            if value is not None and not isinstance(value, datetime):
                raise ValueError(f"{field_name} must be a datetime or None")
        if not isinstance(self.gist, str):
            raise ValueError("gist must be a string")
        if self.model_era is not None and not isinstance(self.model_era, str):
            raise ValueError("model_era must be a string or None")
        if not isinstance(self.is_do_not_remember, bool):
            raise ValueError("is_do_not_remember must be a bool")
        _validate_msg_counts(self.msg_counts)
        _validate_provenance(self.provenance)
        _validate_confidence(self.confidence)
        if self._is_undated():
            damped = self.confidence * UNDATED_RECORD_CONFIDENCE_DAMPING
            object.__setattr__(self, "confidence", damped)
        object.__setattr__(
            self, "msg_counts", MappingProxyType(dict(self.msg_counts))
        )
        object.__setattr__(
            self, "provenance", MappingProxyType(dict(self.provenance))
        )

    def _is_undated(self) -> bool:
        return (
            self.created is None
            and self.updated is None
            and self.effective_time is None
        )


def _validate_msg_counts(msg_counts: object) -> None:
    if not isinstance(msg_counts, Mapping):
        raise ValueError("msg_counts must be a mapping of role name to count")
    for role, count in msg_counts.items():
        if not isinstance(role, str) or not role:
            raise ValueError("msg_counts keys must be non-empty strings")
        if isinstance(count, bool) or not isinstance(count, int) or count < 0:
            raise ValueError(f"msg_counts[{role!r}] must be a non-negative int")


def _validate_provenance(provenance: object) -> None:
    if not isinstance(provenance, Mapping):
        raise ValueError("provenance must be a mapping of string facts")
    for key, value in provenance.items():
        if not isinstance(key, str) or not key:
            raise ValueError("provenance keys must be non-empty strings")
        if not isinstance(value, str):
            raise ValueError(f"provenance[{key!r}] must be a string")
    export_sha = provenance.get("export_sha")
    if not isinstance(export_sha, str) or not export_sha:
        raise ValueError("provenance must include a non-empty export_sha")


def _validate_confidence(confidence: object) -> None:
    if isinstance(confidence, bool) or not isinstance(confidence, (int, float)):
        raise ValueError("confidence must be a float in [0.0, 1.0]")
    if not 0.0 <= float(confidence) <= 1.0:
        raise ValueError(f"confidence must be within [0.0, 1.0], got {confidence!r}")
