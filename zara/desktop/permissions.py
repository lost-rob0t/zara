"""Per-chat approval policy control for desktop surfaces.

The port keeps Qt widgets out of the approval authority: surfaces render the
effective per-chat policy and submit typed mutations. When the runtime runs in
another process (daemon mode) no port exists yet and surfaces honestly hide
the selector instead of inventing success.
"""

from __future__ import annotations

from typing import Optional, Protocol

from zara.runtime.commands import (
    ApprovalPolicyReceipt,
    FetchChatApprovalPolicy,
    FetchFileAccess,
    FileAccessReceipt,
    SetChatApprovalPolicy,
    SetFileAccess,
)

APPROVAL_POLICY_ITEMS: tuple[tuple[str, str], ...] = (
    ("ask", "Ask"),
    ("allow_all", "Allow all"),
)

APPROVAL_POLICY_DESCRIPTIONS: dict[str, str] = {
    "ask": "Prompt before tools with side effects",
    "allow_all": "Allow every command in this chat without asking (YOLO)",
}


class ApprovalControl(Protocol):
    """Read and mutate the effective per-chat approval policy."""

    def policy_for(self, conversation_id: str) -> str: ...

    def set_policy(self, conversation_id: str, policy: str) -> str:
        """Apply one mutation; return an empty string or an error message."""
        ...

    def allowed_tools(self, conversation_id: str) -> tuple[str, ...]: ...

    def available(self) -> bool: ...


class InProcessApprovalControl:
    """Drive the runtime's ChatApprovalPolicy store directly."""

    def __init__(self, policy) -> None:
        self._policy = policy

    def policy_for(self, conversation_id: str) -> str:
        return self._policy.policy_for(conversation_id)

    def set_policy(self, conversation_id: str, policy: str) -> str:
        try:
            self._policy.set_policy(conversation_id, policy, actor="desktop")
        except Exception as error:
            return f"Approval policy change failed: {error}"
        return ""

    def allowed_tools(self, conversation_id: str) -> tuple[str, ...]:
        return self._policy.allowed_tools(conversation_id)

    def available(self) -> bool:
        return True


def approval_control_for_host(host) -> Optional[ApprovalControl]:
    """Resolve the port for an in-process runtime host; None when remote."""

    backend = getattr(host, "backend", None)
    policy = getattr(backend, "approval_policy", None)
    if policy is None:
        return None
    return InProcessApprovalControl(policy)


class RemoteApprovalControl:
    """Approval control over the daemon wire: cached reads, submitted writes.

    The cache seeds at ``ask`` and corrects itself: every conversation bind
    primes a fetch, receipts ingest through :meth:`ingest_receipt`, and failed
    mutations revert the optimistic write through :meth:`handle_failure`.
    Submits against a not-ready daemon client are swallowed and retried on the
    next sync — startup ordering must never crash a surface. Nothing here
    touches Qt; windows ingest receipts on the GUI thread through the shared
    receipt path.
    """

    DEFAULT_POLICY = "ask"

    def __init__(self, client) -> None:
        self._client = client
        self._policies: dict[str, str] = {}
        self._allowed: dict[str, tuple[str, ...]] = {}
        self._pending: dict[str, str] = {}
        self._primed: set[str] = set()

    def _submit(self, command) -> str:
        try:
            self._client.submit(command)
        except Exception:
            return "Zara runtime is not connected yet; try again once it is ready"
        return ""

    def available(self) -> bool:
        return True

    def policy_for(self, conversation_id: str) -> str:
        return self._policies.get(conversation_id, self.DEFAULT_POLICY)

    def allowed_tools(self, conversation_id: str) -> tuple[str, ...]:
        return self._allowed.get(conversation_id, ())

    def set_policy(self, conversation_id: str, policy: str) -> str:
        if policy not in ("ask", "allow_all"):
            return f"Approval policy change failed: unknown policy {policy!r}"
        command = SetChatApprovalPolicy(
            conversation_id=conversation_id, policy=policy
        )
        self._pending[command.request_id] = (conversation_id, self.policy_for(conversation_id))
        self._policies[conversation_id] = policy
        error = self._submit(command)
        if error:
            self._policies[conversation_id] = self._pending.pop(command.request_id)[1]
            return error
        return ""

    def known(self, conversation_id: str) -> bool:
        return conversation_id in self._policies

    def needs_prime(self, conversation_id: str) -> bool:
        return conversation_id not in self._primed or not self.known(conversation_id)

    def prime(self, conversation_id: str) -> None:
        command = FetchChatApprovalPolicy(conversation_id=conversation_id)
        if self._submit(command):
            return
        self._primed.add(conversation_id)

    def ingest_receipt(self, receipt) -> bool:
        if not isinstance(receipt, ApprovalPolicyReceipt):
            return False
        if not receipt.conversation_id:
            return False
        self._pending.pop(receipt.request_id, None)
        self._policies[receipt.conversation_id] = receipt.policy
        self._allowed[receipt.conversation_id] = tuple(receipt.allowed_tools)
        return True

    def handle_failure(self, request_id: str) -> bool:
        pending = self._pending.pop(request_id, None)
        if pending is None:
            return False
        conversation_id, previous = pending
        self._policies[conversation_id] = previous
        return True


class RemoteFileAccessControl:
    """File access control over the daemon wire: cached reads, submitted writes.

    Mirrors RemoteApprovalControl: one priming fetch per chat, optimistic mode
    writes that revert when the receipt fails, revision kept from the last
    receipt. Wire file.access sets re-read the revision server-side (the body
    carries only the mode), so the cached revision is informational.
    """

    DEFAULT_MODE = "sandbox"

    def __init__(self, client) -> None:
        self._client = client
        self._modes: dict[str, str] = {}
        self._revisions: dict[str, int] = {}
        self._pending: dict[str, str] = {}
        self._primed: set[str] = set()

    def _submit(self, command) -> str:
        try:
            self._client.submit(command)
        except Exception:
            return "Zara runtime is not connected yet; try again once it is ready"
        return ""

    def available(self) -> bool:
        return True

    def mode_for(self, conversation_id: str) -> str:
        return self._modes.get(conversation_id, self.DEFAULT_MODE)

    def set_mode(self, conversation_id: str, mode: str) -> str:
        if mode not in ("readonly", "ask", "sandbox", "full"):
            return f"File access change failed: unknown mode {mode!r}"
        command = SetFileAccess(conversation_id=conversation_id, mode=mode)
        self._pending[command.request_id] = (conversation_id, self.mode_for(conversation_id))
        self._modes[conversation_id] = mode
        error = self._submit(command)
        if error:
            self._modes[conversation_id] = self._pending.pop(command.request_id)[1]
            return error
        return ""

    def known(self, conversation_id: str) -> bool:
        return conversation_id in self._modes

    def needs_prime(self, conversation_id: str) -> bool:
        return conversation_id not in self._primed or not self.known(conversation_id)

    def prime(self, conversation_id: str) -> None:
        command = FetchFileAccess(conversation_id=conversation_id)
        if self._submit(command):
            return
        self._primed.add(conversation_id)

    def ingest_receipt(self, receipt) -> bool:
        if not isinstance(receipt, FileAccessReceipt):
            return False
        if not receipt.conversation_id:
            return False
        self._pending.pop(receipt.request_id, None)
        self._modes[receipt.conversation_id] = receipt.mode
        self._revisions[receipt.conversation_id] = receipt.revision
        return True

    def handle_failure(self, request_id: str) -> bool:
        pending = self._pending.pop(request_id, None)
        if pending is None:
            return False
        conversation_id, previous = pending
        self._modes[conversation_id] = previous
        return True


__all__ = [
    "APPROVAL_POLICY_DESCRIPTIONS",
    "APPROVAL_POLICY_ITEMS",
    "ApprovalControl",
    "InProcessApprovalControl",
    "RemoteApprovalControl",
    "RemoteFileAccessControl",
    "approval_control_for_host",
]
