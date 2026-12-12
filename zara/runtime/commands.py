"""Desktop-neutral commands accepted by :class:`RuntimeHost`.

Commands describe user/application intent. They do not expose Qt widgets,
LangChain objects, PySWIP queries, or concrete tool implementations.
"""

from __future__ import annotations

import uuid
from dataclasses import dataclass, field
from typing import Any, Iterable, Optional

from zara.agent.approval_policy import APPROVAL_POLICY_NAMES
from zara.context import (
    ContextAttachmentError, ContextSensitivity, validate_context_acquisition, validate_context_reference,
)

MAX_CONTEXT_IDS = 32
MAX_CONTEXT_ID_CHARS = 128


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
class FetchFileAccess(RuntimeCommand):
    conversation_id: str

    def __post_init__(self) -> None:
        if not isinstance(self.conversation_id, str) or not self.conversation_id.strip():
            raise ValueError("conversation_id must be a non-empty string")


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