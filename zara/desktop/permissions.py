"""Per-chat approval policy control for desktop surfaces.

The port keeps Qt widgets out of the approval authority: surfaces render the
effective per-chat policy and submit typed mutations. When the runtime runs in
another process (daemon mode) no port exists yet and surfaces honestly hide
the selector instead of inventing success.
"""

from __future__ import annotations

from typing import Optional, Protocol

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


__all__ = [
    "APPROVAL_POLICY_DESCRIPTIONS",
    "APPROVAL_POLICY_ITEMS",
    "ApprovalControl",
    "InProcessApprovalControl",
    "approval_control_for_host",
]
