"""Desktop-neutral commands accepted by :class:`RuntimeHost`.

Commands describe user/application intent. They do not expose Qt widgets,
LangChain objects, PySWIP queries, or concrete tool implementations.
"""

from __future__ import annotations

import re
import uuid
from dataclasses import dataclass, field
from typing import Any, Iterable, Optional

from zara.agent.approval_policy import APPROVAL_POLICY_NAMES
from zara.agent.context import ContextUsageSnapshot
from zara.context import (
    ContextAttachmentError, ContextSensitivity, validate_context_acquisition, validate_context_reference,
)
from zara.llm import (
    ProviderCatalogEntry,
    ProviderSelectionError,
    SUPPORTED_LLM_PROVIDERS,
)

MAX_CONTEXT_IDS = 32
MAX_CONTEXT_ID_CHARS = 128
PROVIDER_ID_MAX_BYTES = 64
CONVERSATION_ID_MAX_BYTES = 128
MODEL_ID_MAX_BYTES = 128


def _validate_provider_name(value: Any, label: str) -> str:
    if not isinstance(value, str) or not value:
        raise ValueError(f"{label} must be a non-empty string")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ValueError(f"{label} must contain valid UTF-8") from None
    if len(encoded) > PROVIDER_ID_MAX_BYTES:
        raise ValueError(f"{label} exceeds the byte limit")
    if value not in SUPPORTED_LLM_PROVIDERS:
        raise ValueError(
            "provider must be one of: " + ", ".join(SUPPORTED_LLM_PROVIDERS)
        )
    return value


def _validate_model_name(value: Any) -> Optional[str]:
    if value is None:
        return None
    if not isinstance(value, str) or not value.strip():
        raise ValueError("model must be a non-empty string when set")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ValueError("model must contain valid UTF-8") from None
    if len(encoded) > MODEL_ID_MAX_BYTES:
        raise ValueError("model exceeds the byte limit")
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        raise ValueError("model must not contain control characters")
    return value


def _request_id() -> str:
    return uuid.uuid4().hex


def _normalize_context_ids(values: Iterable[str]) -> tuple[str, ...]:
    """Return bounded opaque context ids or fail closed before dispatch."""
    context_ids = tuple(values)
    if len(context_ids) > MAX_CONTEXT_IDS:
        raise ValueError(f"context_ids exceeds maximum count {MAX_CONTEXT_IDS}")

    normalized: list[str] = []
    for index, value in enumerate(context_ids):
        label = f"context_ids[{index}]"
        if not isinstance(value, str):
            raise ValueError(f"{label} must be a string")
        context_id = value.strip()
        if not context_id:
            raise ValueError(f"{label} must not be empty")
        if "\x00" in context_id:
            raise ValueError(f"{label} must not contain NUL")
        if len(context_id) > MAX_CONTEXT_ID_CHARS:
            raise ValueError(
                f"{label} exceeds maximum length {MAX_CONTEXT_ID_CHARS}"
            )
        normalized.append(context_id)
    return tuple(normalized)


@dataclass(frozen=True, kw_only=True)
class RuntimeCommand:
    """Base command carrying a stable request correlation id."""

    request_id: str = field(default_factory=_request_id)


@dataclass(frozen=True, kw_only=True)
class SubmitTurn(RuntimeCommand):
    text: str
    conversation_id: Optional[str] = None
    context_ids: tuple[str, ...] = ()
    regenerate_of_turn: Optional[str] = None

    def __post_init__(self) -> None:
        if not self.text.strip():
            raise ValueError("turn text must not be empty")
        if self.regenerate_of_turn is not None and (
            not isinstance(self.regenerate_of_turn, str) or not self.regenerate_of_turn.strip()
        ):
            raise ValueError("regenerate_of_turn must be a non-empty turn id when set")
        object.__setattr__(self, "context_ids", _normalize_context_ids(self.context_ids))


@dataclass(frozen=True, kw_only=True)
class AcquireTextContext(RuntimeCommand):
    text: str = field(repr=False)
    conversation_id: str = field(repr=False)
    display_name: str = field(default="Context", repr=False)
    sensitivity: ContextSensitivity = ContextSensitivity.PRIVATE

    def __post_init__(self) -> None:
        try:
            validate_context_acquisition(self.text, self.conversation_id, self.display_name, self.sensitivity)
        except ContextAttachmentError as error:
            raise ValueError(str(error)) from None


@dataclass(frozen=True, kw_only=True)
class RevokeTextContext(RuntimeCommand):
    context_id: str
    conversation_id: str = field(repr=False)

    def __post_init__(self) -> None:
        validate_context_reference(self.context_id, self.conversation_id)


@dataclass(frozen=True, kw_only=True)
class CancelTurn(RuntimeCommand):
    turn_id: str

    def __post_init__(self) -> None:
        if not self.turn_id:
            raise ValueError("turn_id must not be empty")


@dataclass(frozen=True, kw_only=True)
class FetchContextUsage(RuntimeCommand):
    """Bounded usage snapshot request; ``None`` means the active context."""

    conversation_id: Optional[str] = None

    def __post_init__(self) -> None:
        if self.conversation_id is not None and (
            not isinstance(self.conversation_id, str) or not self.conversation_id.strip()
        ):
            raise ValueError("conversation_id must be a non-empty string when set")


@dataclass(frozen=True, kw_only=True)
class CompactContext(RuntimeCommand):
    """Manual compaction of the active conversation context."""

    conversation_id: Optional[str] = None

    def __post_init__(self) -> None:
        if self.conversation_id is not None and (
            not isinstance(self.conversation_id, str) or not self.conversation_id.strip()
        ):
            raise ValueError("conversation_id must be a non-empty string when set")


@dataclass(frozen=True, kw_only=True)
class SetContextAutoCompact(RuntimeCommand):
    """Toggle the runtime-owned auto-compaction switch."""

    enabled: bool

    def __post_init__(self) -> None:
        if type(self.enabled) is not bool:
            raise ValueError("enabled must be a boolean")


@dataclass(frozen=True, kw_only=True)
class StartVoice(RuntimeCommand):
    pass


@dataclass(frozen=True, kw_only=True)
class StopVoice(RuntimeCommand):
    pass


@dataclass(frozen=True, kw_only=True)
class MuteSpeech(RuntimeCommand):
    enabled: bool


@dataclass(frozen=True, kw_only=True)
class ApproveTool(RuntimeCommand):
    tool_run_id: str

    def __post_init__(self) -> None:
        if not self.tool_run_id:
            raise ValueError("tool_run_id must not be empty")


@dataclass(frozen=True, kw_only=True)
class RejectTool(RuntimeCommand):
    tool_run_id: str
    reason: str = ""

    def __post_init__(self) -> None:
        if not self.tool_run_id:
            raise ValueError("tool_run_id must not be empty")


def _require_bounded_name(value: str, label: str) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{label} must not be empty")


@dataclass(frozen=True, kw_only=True)
class AllowToolAlways(RuntimeCommand):
    conversation_id: str
    tool_name: str
    tool_run_id: Optional[str] = None

    def __post_init__(self) -> None:
        _require_bounded_name(self.conversation_id, "conversation_id")
        _require_bounded_name(self.tool_name, "tool_name")


@dataclass(frozen=True, kw_only=True)
class ClearToolAlways(RuntimeCommand):
    """Revoke one per-chat allow-always grant from a trusted surface."""

    conversation_id: str
    tool_name: str

    def __post_init__(self) -> None:
        _require_bounded_name(self.conversation_id, "conversation_id")
        _require_bounded_name(self.tool_name, "tool_name")


@dataclass(frozen=True, kw_only=True)
class SetChatApprovalPolicy(RuntimeCommand):
    conversation_id: str
    policy: str

    def __post_init__(self) -> None:
        _require_bounded_name(self.conversation_id, "conversation_id")
        if self.policy not in APPROVAL_POLICY_NAMES:
            raise ValueError(
                "policy must be one of: " + ", ".join(APPROVAL_POLICY_NAMES)
            )


@dataclass(frozen=True, kw_only=True)
class FetchChatApprovalPolicy(RuntimeCommand):
    conversation_id: str

    def __post_init__(self) -> None:
        _require_bounded_name(self.conversation_id, "conversation_id")


@dataclass(frozen=True, kw_only=True)
class FetchApprovalInputs(RuntimeCommand):
    tool_run_id: str

    def __post_init__(self) -> None:
        if not self.tool_run_id:
            raise ValueError("tool_run_id must not be empty")


@dataclass(frozen=True, kw_only=True)
class RestartRuntime(RuntimeCommand):
    reason: str = "user-requested restart"


@dataclass(frozen=True, kw_only=True)
class ShutdownRuntime(RuntimeCommand):
    reason: str = "user-requested shutdown"


@dataclass(frozen=True, kw_only=True)
class RunPrologQuery(RuntimeCommand):
    goal: str
    max_solutions: int = 50

    def __post_init__(self) -> None:
        if not isinstance(self.goal, str) or not self.goal.strip():
            raise ValueError("Prolog goal must be non-empty text")
        if "\x00" in self.goal or len(self.goal.encode("utf-8")) > 4096:
            raise ValueError("Prolog goal exceeds the 4096-byte limit")
        if type(self.max_solutions) is not int or not 1 <= self.max_solutions <= 100:
            raise ValueError("max_solutions must be between 1 and 100")


@dataclass(frozen=True, kw_only=True)
class RequestPluginCatalog(RuntimeCommand):
    """Read-only projection request; never loads, enables, or authorizes."""

    health: Optional[Any] = None


@dataclass(frozen=True)
class ListPeerChats(RuntimeCommand):
    """Read-only listing of the chats a connected peer holds."""

    device_id: Optional[str] = None

    def __post_init__(self) -> None:
        if self.device_id is not None and (
            not isinstance(self.device_id, str) or not self.device_id.strip()
        ):
            raise ValueError("device_id must be a non-empty string when set")


@dataclass(frozen=True)
class ReadPeerChat(RuntimeCommand):
    """Read-only fetch of one chat record a connected peer holds."""

    conversation_id: str

    def __post_init__(self) -> None:
        if not isinstance(self.conversation_id, str) or not self.conversation_id.strip():
            raise ValueError("conversation_id must be a non-empty string")


@dataclass(frozen=True)
class CommandReceipt:
    """Immediate acknowledgement that a runtime command was accepted."""

    request_id: str
    turn_id: Optional[str] = None
    detail: str = ""


@dataclass(frozen=True)
class PrologQueryReceipt(CommandReceipt):
    solutions: tuple[dict[str, Any], ...] = ()


@dataclass(frozen=True)
class PluginCatalogReceipt(CommandReceipt):
    entries: tuple[Any, ...] = ()
    truncated: bool = False


@dataclass(frozen=True)
class ChatListReceipt(CommandReceipt):
    chats: tuple[Any, ...] = ()
    truncated: bool = False


@dataclass(frozen=True)
class ChatRecordReceipt(CommandReceipt):
    record: Any = None


@dataclass(frozen=True)
class ContextAcquiredReceipt(CommandReceipt):
    context_id: str = ""
    conversation_id: str = ""


@dataclass(frozen=True)
class ContextRevokedReceipt(CommandReceipt):
    context_id: str = ""
    revoked: bool = False


@dataclass(frozen=True)
class ApprovalPolicyReceipt(CommandReceipt):
    conversation_id: str = ""
    policy: str = ""
    allowed_tools: tuple[str, ...] = ()
    revoked: bool = True


_EMPTY_CONTEXT_USAGE_SNAPSHOT = ContextUsageSnapshot(
    used_tokens=0,
    budget_tokens=0,
    auto_compact=False,
    auto_compact_threshold=0.0,
    compaction_supported=False,
    active_conversation_id="",
)


@dataclass(frozen=True)
class ContextUsageReceipt(CommandReceipt):
    snapshot: ContextUsageSnapshot = _EMPTY_CONTEXT_USAGE_SNAPSHOT


@dataclass(frozen=True)
class ContextCompactedReceipt(CommandReceipt):
    snapshot: ContextUsageSnapshot = _EMPTY_CONTEXT_USAGE_SNAPSHOT
    changed: bool = False
    before_tokens: int = 0
    after_tokens: int = 0


@dataclass(frozen=True)
class ContextAutoCompactReceipt(CommandReceipt):
    snapshot: ContextUsageSnapshot = _EMPTY_CONTEXT_USAGE_SNAPSHOT


@dataclass(frozen=True)
class ApprovalInputsReceipt(CommandReceipt):
    tool_name: str = ""
    inputs: str = ""


@dataclass(frozen=True)
class FileAccessReceipt(CommandReceipt):
    conversation_id: str = ""
    mode: str = ""
    revision: int = 0


@dataclass(frozen=True)
class ImportUploadAcceptedReceipt(CommandReceipt):
    upload_id: str = ""
    chunk_size: int = 0


@dataclass(frozen=True)
class ImportUploadChunkAcceptedReceipt(CommandReceipt):
    upload_id: str = ""
    seq: int = 0
    received_bytes: int = 0


@dataclass(frozen=True)
class ImportUploadCommittedReceipt(CommandReceipt):
    upload_id: str = ""
    received_bytes: int = 0
    sha256_verified: bool = False


@dataclass(frozen=True)
class ImportUploadCancelledReceipt(CommandReceipt):
    upload_id: str = ""


@dataclass(frozen=True)
class ImportResultReceipt(CommandReceipt):
    result: Any = None


@dataclass(frozen=True)
class FetchFileAccess(RuntimeCommand):
    conversation_id: str

    def __post_init__(self) -> None:
        if not isinstance(self.conversation_id, str) or not self.conversation_id.strip():
            raise ValueError("conversation_id must be a non-empty string")


IMPORT_UPLOAD_ID_PATTERN = "^[A-Za-z0-9_.:-]+$"
IMPORT_UPLOAD_ID_MAX_CHARS = 64
IMPORT_UPLOAD_ID_MAX_BYTES = 64
IMPORT_ARCHIVE_NAME_MAX_BYTES = 256
IMPORT_SHA256_PATTERN = "^[0-9a-f]{64}$"
IMPORT_EXCLUDE_ID_MAX_BYTES = 256
IMPORT_MAX_EXCLUDE_IDS = 500
IMPORT_SOURCE_MAX_BYTES = 128
IMPORT_CHANNEL_ID_MAX_BYTES = 256
IMPORT_MAX_CHUNK_BYTES = 1024 * 1024


def _require_import_token(value: Any, label: str) -> str:
    if not isinstance(value, str) or not value:
        raise ValueError(f"{label} must be a non-empty string")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ValueError(f"{label} must contain valid UTF-8") from None
    if len(encoded) > IMPORT_UPLOAD_ID_MAX_BYTES:
        raise ValueError(f"{label} exceeds byte limit")
    if not re.fullmatch(IMPORT_UPLOAD_ID_PATTERN, value):
        raise ValueError(f"{label} has invalid characters")
    return value


@dataclass(frozen=True)
class ImportUploadBegin(RuntimeCommand):
    upload_id: str
    name: str
    size_bytes: int

    def __post_init__(self) -> None:
        _require_import_token(self.upload_id, "upload_id")
        if not isinstance(self.name, str) or not self.name:
            raise ValueError("name must be a non-empty string")
        try:
            name_bytes = self.name.encode("utf-8")
        except UnicodeError:
            raise ValueError("name must contain valid UTF-8") from None
        if len(name_bytes) > IMPORT_ARCHIVE_NAME_MAX_BYTES:
            raise ValueError("name exceeds byte limit")
        if type(self.size_bytes) is not int or self.size_bytes < 0:
            raise ValueError("size_bytes must be a non-negative integer")


@dataclass(frozen=True)
class ImportUploadChunk(RuntimeCommand):
    upload_id: str
    seq: int
    payload: bytes = field(repr=False)

    def __post_init__(self) -> None:
        _require_import_token(self.upload_id, "upload_id")
        if type(self.seq) is not int or self.seq < 1:
            raise ValueError("chunk seq must start at 1")
        if not isinstance(self.payload, bytes) or not self.payload:
            raise ValueError("chunk must carry bytes")
        if len(self.payload) > IMPORT_MAX_CHUNK_BYTES:
            raise ValueError("chunk exceeds the byte limit")


@dataclass(frozen=True)
class ImportUploadCommit(RuntimeCommand):
    upload_id: str
    sha256: str

    def __post_init__(self) -> None:
        _require_import_token(self.upload_id, "upload_id")
        if not isinstance(self.sha256, str) or not re.fullmatch(
            IMPORT_SHA256_PATTERN, self.sha256
        ):
            raise ValueError("sha256 must be 64 lowercase hex characters")


@dataclass(frozen=True)
class ImportUploadCancel(RuntimeCommand):
    upload_id: str

    def __post_init__(self) -> None:
        _require_import_token(self.upload_id, "upload_id")


@dataclass(frozen=True)
class ImportRun(RuntimeCommand):
    upload_id: str
    provider: str
    dry_run: bool
    consent: bool
    exclude_conversation_ids: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        _require_import_token(self.upload_id, "upload_id")
        if not isinstance(self.provider, str) or not self.provider:
            raise ValueError("provider must be a non-empty string")
        try:
            provider_bytes = self.provider.encode("utf-8")
        except UnicodeError:
            raise ValueError("provider must contain valid UTF-8") from None
        if self.provider != "auto":
            if len(provider_bytes) > 128:
                raise ValueError("provider exceeds byte limit")
            if not re.fullmatch(IMPORT_UPLOAD_ID_PATTERN, self.provider):
                raise ValueError("provider must be auto or a provider id")
        if type(self.dry_run) is not bool or type(self.consent) is not bool:
            raise ValueError("dry_run and consent must be booleans")
        exclusions = tuple(self.exclude_conversation_ids)
        if len(exclusions) > IMPORT_MAX_EXCLUDE_IDS:
            raise ValueError("exclusion list exceeds the limit")
        for exclusion in exclusions:
            if not isinstance(exclusion, str) or not exclusion:
                raise ValueError("excluded conversation ids must be non-empty strings")
            try:
                encoded = exclusion.encode("utf-8")
            except UnicodeError:
                raise ValueError("excluded conversation ids must contain valid UTF-8") from None
            if len(encoded) > IMPORT_EXCLUDE_ID_MAX_BYTES:
                raise ValueError("excluded conversation ids exceed the byte limit")
        object.__setattr__(self, "exclude_conversation_ids", exclusions)


@dataclass(frozen=True)
class ImportForget(RuntimeCommand):
    source: str
    channel_id: str = ""
    consent: bool = False

    def __post_init__(self) -> None:
        if not isinstance(self.source, str) or not self.source:
            raise ValueError("source must be a non-empty string")
        try:
            source_bytes = self.source.encode("utf-8")
        except UnicodeError:
            raise ValueError("source must contain valid UTF-8") from None
        if len(source_bytes) > IMPORT_SOURCE_MAX_BYTES:
            raise ValueError("source exceeds byte limit")
        if not isinstance(self.channel_id, str) or (
            self.channel_id and len(self.channel_id.encode("utf-8")) > IMPORT_CHANNEL_ID_MAX_BYTES
        ):
            raise ValueError("channel_id exceeds byte limit")
        if type(self.consent) is not bool:
            raise ValueError("consent must be a boolean")


@dataclass(frozen=True)
class SetFileAccess(RuntimeCommand):
    conversation_id: str
    mode: str
    expected_revision: Optional[int] = None

    def __post_init__(self) -> None:
        if not isinstance(self.conversation_id, str) or not self.conversation_id.strip():
            raise ValueError("conversation_id must be a non-empty string")
        if self.mode not in ("readonly", "ask", "sandbox", "full"):
            raise ValueError("mode must be one of: readonly, ask, sandbox, full")
        if self.expected_revision is not None and (
            isinstance(self.expected_revision, bool) or not isinstance(self.expected_revision, int)
        ):
            raise ValueError("expected_revision must be an integer when set")


@dataclass(frozen=True, kw_only=True)
class SelectProvider(RuntimeCommand):
    """Switch the session's live LLM provider/model between turns."""

    provider: str
    model: Optional[str] = None

    def __post_init__(self) -> None:
        _validate_provider_name(self.provider, "provider")
        object.__setattr__(self, "model", _validate_model_name(self.model))


@dataclass(frozen=True, kw_only=True)
class RequestProviderCatalog(RuntimeCommand):
    """Read-only provider/model catalog request for the picker."""


@dataclass(frozen=True)
class ProviderSelectionReceipt(CommandReceipt):
    provider: str = ""
    model: str = ""
    applied: bool = False
    error: str = ""


@dataclass(frozen=True)
class ProviderCatalogReceipt(CommandReceipt):
    providers: tuple[Any, ...] = ()
    active_provider: Optional[str] = None
    active_model: Optional[str] = None


def _validate_conversation_id(value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError("conversation_id must be a non-empty string")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ValueError("conversation_id must contain valid UTF-8") from None
    if len(encoded) > CONVERSATION_ID_MAX_BYTES:
        raise ValueError("conversation_id exceeds the byte limit")
    return value


@dataclass(frozen=True, kw_only=True)
class PinConversation(RuntimeCommand):
    """Pin a resolved provider snapshot onto one conversation only."""

    conversation_id: str
    provider: str
    model: Optional[str] = None

    def __post_init__(self) -> None:
        _validate_conversation_id(self.conversation_id)
        _validate_provider_name(self.provider, "provider")
        object.__setattr__(self, "model", _validate_model_name(self.model))


@dataclass(frozen=True, kw_only=True)
class RequestConversationPin(RuntimeCommand):
    """Read-only pin snapshot request for one conversation."""

    conversation_id: str

    def __post_init__(self) -> None:
        _validate_conversation_id(self.conversation_id)


@dataclass(frozen=True)
class PinConversationReceipt(CommandReceipt):
    conversation_id: str = ""
    provider: str = ""
    model: str = ""
    endpoint: str = ""
    key_source: str = ""
    applied: bool = False
    error: str = ""


@dataclass(frozen=True)
class ConversationPinReceipt(CommandReceipt):
    conversation_id: str = ""
    provider: str = ""
    model: str = ""
    endpoint: str = ""
    key_source: str = ""


MAX_SKILL_SELECTION = 64
SKILL_NAME_MAX_BYTES = 128


def _validate_skill_names(skills: Any) -> Optional[tuple[str, ...]]:
    if skills is None:
        return None
    if not isinstance(skills, tuple):
        raise ValueError("skills must be a tuple of names or None")
    if len(skills) > MAX_SKILL_SELECTION:
        raise ValueError(f"skills exceeds maximum count {MAX_SKILL_SELECTION}")
    names: list[str] = []
    for name in skills:
        if not isinstance(name, str) or not name.strip():
            raise ValueError("each skill name must be a non-empty string")
        try:
            encoded = name.encode("utf-8")
        except UnicodeError:
            raise ValueError("skill names must contain valid UTF-8") from None
        if len(encoded) > SKILL_NAME_MAX_BYTES:
            raise ValueError("skill name exceeds the byte limit")
        if any(ord(character) < 0x20 or ord(character) == 0x7F for character in name):
            raise ValueError("skill names must not contain control characters")
        names.append(name)
    if len(set(names)) != len(names):
        raise ValueError("skill selection must not contain duplicates")
    return tuple(names)


@dataclass(frozen=True, kw_only=True)
class SetConversationSkills(RuntimeCommand):
    """Scope one conversation's loaded skills; ``None`` inherits the default."""

    conversation_id: str
    skills: Optional[tuple[str, ...]] = None

    def __post_init__(self) -> None:
        _validate_conversation_id(self.conversation_id)
        object.__setattr__(self, "skills", _validate_skill_names(self.skills))


@dataclass(frozen=True)
class RequestSkillCatalog(RuntimeCommand):
    """Read-only discovered-skill catalog request for the picker."""


@dataclass(frozen=True)
class SkillCatalogEntry:
    name: str
    description: str


@dataclass(frozen=True)
class ConversationSkillsReceipt(CommandReceipt):
    conversation_id: str = ""
    skills: tuple[str, ...] = ()
    applied: bool = False
    error: str = ""


@dataclass(frozen=True)
class SkillCatalogReceipt(CommandReceipt):
    skills: tuple[SkillCatalogEntry, ...] = ()