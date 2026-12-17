"""Application-service backends owned by :class:`zara.runtime.host.RuntimeHost`.

RuntimeHost owns lifecycle, threading, turn correlation, and cancellation.
Backends own the application services used to execute a turn. LangGraph is the
canonical conversational backend.
"""

from __future__ import annotations

import asyncio
import hashlib
import hmac
import json
import logging
import os
import re
import threading
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Callable, Optional

from .. import command_gate
from ..agent.context import ContextError, ContextUsageSnapshot
from ..context import ContextAttachmentStore, ContextAttachmentScope, ContextSensitivity, validate_context_acquisition
from ..principals import PrincipalContext
from ..latency import LatencyTrace
from ..protocol import IMPORT_MAX_CHUNK_BYTES
from . import events

logger = logging.getLogger(__name__)

IMPORT_UPLOAD_TTL_SECONDS = 6 * 3600
_IMPORT_TOKEN_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")


def _require_import_token(value: Any) -> str:
    if not isinstance(value, str) or not value:
        raise ValueError("upload_id must be a non-empty string")
    try:
        encoded = value.encode("utf-8")
    except UnicodeError:
        raise ValueError("upload_id must contain valid UTF-8") from None
    if len(encoded) > 64:
        raise ValueError("upload_id exceeds byte limit")
    if _IMPORT_TOKEN_RE.fullmatch(value) is None:
        raise ValueError("upload_id has invalid characters")
    return value


def _parse_plugin_result(payload: Any) -> dict:
    if isinstance(payload, bytes):
        payload = payload.decode("utf-8", errors="strict")
    if isinstance(payload, str):
        try:
            payload = json.loads(payload)
        except ValueError as error:
            raise ValueError("import tool returned a non-JSON payload") from error
    if not isinstance(payload, dict):
        raise ValueError("import tool returned a non-object payload")
    return payload

SYMBOLIC_COMMAND_UNAVAILABLE = (
    "I can't handle commands right now: symbolic mode is active and its "
    "command handling is unavailable. Try again in a moment, or switch "
    "Zara's conversation execution policy to standard mode."
)
SYMBOLIC_COMMAND_REFUSED = (
    "I couldn't complete that command while symbolic mode is active. Try "
    "rephrasing it as a direct command, or switch Zara's conversation "
    "execution policy to standard mode."
)


def conversation_policy_fail_closed(config=None) -> bool:
    """True when the configured conversation policy forbids the model fallback.

    The fail-closed LLM-fallback refusal applies only to the explicitly
    configured symbolic mode (``[conversation].execution_policy = "pure_symbolic"``);
    normal mode falls back to the LLM conversation path on deterministic misses.
    """
    if config is None:
        from zara.config import get_config

        config = get_config()
    policy = str(config.get("conversation", "execution_policy", "standard"))
    return policy.strip().lower() == "pure_symbolic"


class UnsupportedRuntimeCommand(RuntimeError):
    """Raised when a backend does not implement an optional capability."""


class ImportUploadError(RuntimeError):
    """Raised when an import upload is unknown, unverified, or stale."""


@dataclass
class _ImportUpload:
    path: Path
    digest: Any
    received_bytes: int = 0
    next_seq: int = 1
    verified: bool = False
    last_activity: float = 0.0


class ImportUploadRegistry:
    """Daemon-private scratch registry for chunked chat-import uploads.

    Uploads live as ``<upload_id>.part`` files (mode 0600) under a
    daemon-private state directory (mode 0700) keyed by the wire upload_id.
    ``begin`` clamps the negotiated chunk size to the server payload-frame
    limit — ``import.upload.accepted.chunk_size`` is the authoritative
    negotiation; there is no hello-time import negotiation. The TTL reaper
    removes uploads abandoned between chunks (client disconnect) and runs
    lazily on ``begin``; construction sweeps leftovers from a previous
    process lifetime, which are unreachable because their registry entries
    died with the process.
    """

    def __init__(
        self,
        state_dir,
        *,
        ttl_seconds: int = IMPORT_UPLOAD_TTL_SECONDS,
    ) -> None:
        self.state_dir = Path(state_dir)
        self.state_dir.mkdir(parents=True, exist_ok=True, mode=0o700)
        self.state_dir.chmod(0o700)
        self._ttl_seconds = max(1, int(ttl_seconds))
        self._uploads: dict[str, _ImportUpload] = {}
        self._lock = threading.Lock()
        self._sweep_leftovers()

    def _sweep_leftovers(self) -> None:
        for leftover in self.state_dir.glob("*.part"):
            try:
                leftover.unlink()
            except OSError:
                logger.warning("Could not remove import scratch file %s", leftover)

    def _require_upload(self, upload_id: str) -> _ImportUpload:
        upload = self._uploads.get(upload_id)
        if upload is None:
            raise ImportUploadError(f"unknown upload_id: {upload_id!r}")
        return upload

    @staticmethod
    def _scratch_path(state_dir: Path, upload_id: str) -> Path:
        return state_dir / f"{upload_id}.part"

    def begin(
        self,
        upload_id: str,
        name: str,
        size_bytes: int,
        *,
        max_chunk_bytes: int = IMPORT_MAX_CHUNK_BYTES,
    ) -> int:
        _require_import_token(upload_id)
        with self._lock:
            self._reap_locked()
            path = self._scratch_path(self.state_dir, upload_id)
            handle = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
            os.close(handle)
            os.chmod(path, 0o600)
            self._uploads[upload_id] = _ImportUpload(
                path=path,
                digest=hashlib.sha256(),
                last_activity=time.monotonic(),
            )
            return max(1, min(int(max_chunk_bytes), IMPORT_MAX_CHUNK_BYTES))

    def append(self, upload_id: str, seq: int, payload: bytes) -> int:
        with self._lock:
            upload = self._require_upload(upload_id)
            if seq != upload.next_seq:
                raise ImportUploadError(
                    f"chunk seq out of order for {upload_id!r}: expected {upload.next_seq}"
                )
            with open(upload.path, "ab") as handle:
                handle.write(payload)
            upload.digest.update(payload)
            upload.received_bytes += len(payload)
            upload.next_seq += 1
            upload.last_activity = time.monotonic()
            return upload.received_bytes

    def commit(self, upload_id: str, sha256: str) -> tuple[int, bool]:
        with self._lock:
            upload = self._require_upload(upload_id)
            verified = hmac.compare_digest(upload.digest.hexdigest(), str(sha256))
            upload.verified = verified
            upload.last_activity = time.monotonic()
            return upload.received_bytes, verified

    def cancel(self, upload_id: str) -> None:
        with self._lock:
            upload = self._uploads.pop(upload_id, None)
        if upload is not None:
            upload.path.unlink(missing_ok=True)

    def path(self, upload_id: str) -> Path:
        with self._lock:
            return self._require_upload(upload_id).path

    def verified_path(self, upload_id: str) -> Path:
        with self._lock:
            upload = self._require_upload(upload_id)
            if not upload.verified:
                raise ImportUploadError(
                    f"upload {upload_id!r} has no verified digest; commit the streaming sha256 first"
                )
            return upload.path

    def reap(self, now: Optional[float] = None) -> int:
        with self._lock:
            return self._reap_locked(now)

    def _reap_locked(self, now: Optional[float] = None) -> int:
        moment = time.monotonic() if now is None else now
        stale = [
            upload_id
            for upload_id, upload in self._uploads.items()
            if moment - upload.last_activity > self._ttl_seconds
        ]
        for upload_id in stale:
            upload = self._uploads.pop(upload_id)
            upload.path.unlink(missing_ok=True)
        return len(stale)


@dataclass(frozen=True)
class RuntimeTurnResult:
    response: str = ""
    tool_results: tuple[dict[str, Any], ...] = field(default_factory=tuple)
    metadata: dict[str, Any] = field(default_factory=dict)


class RuntimeBackend:
    """Async application-service contract used by RuntimeHost."""

    @property
    def principal_id(self) -> str:
        raise UnsupportedRuntimeCommand(
            "principal identity is not available in this runtime backend"
        )

    @property
    def file_access_policy(self):
        """Per-chat file access policy when this backend owns one; else None."""
        return None

    def bind_event_publisher(self, publisher) -> None:
        pass

    async def start(self) -> None:
        pass

    def bind_context_summary_work(self, work=None):
        return work

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        context_ids: tuple[str, ...] = (),
        system_context: Optional[str] = None,
        conversation_history: Optional[list] = None,
        latency_trace: Optional[LatencyTrace] = None,
        regenerate_of_turn: Optional[str] = None,
    ) -> RuntimeTurnResult:
        raise NotImplementedError

    def commit_turn_result(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
    ) -> None:
        """Commit backend-owned durable turn metadata after stale-turn fencing.

        RuntimeHost calls this synchronously only while the canonical turn
        capability lease is still active. Backends must keep this hook bounded
        and local; provider/tool effects do not belong here.
        """
        del result, turn_id, conversation_id

    def context_usage(self) -> ContextUsageSnapshot:
        """Bounded usage snapshot for the prompt-area meter.

        Backends without a token-counted compaction target (prolog_rlm,
        pure-symbolic) report ``compaction_supported=False`` with zeroed
        numbers; surfaces render the meter honestly disabled there.
        """
        return ContextUsageSnapshot(
            used_tokens=0,
            budget_tokens=0,
            auto_compact=False,
            auto_compact_threshold=0.0,
            compaction_supported=False,
            active_conversation_id="",
        )

    async def compact_context(
        self, conversation_id: Optional[str]
    ) -> tuple[bool, int, int]:
        """Compact the active conversation context; ``None`` targets the active one."""
        raise UnsupportedRuntimeCommand(
            "context compaction is not available in this runtime backend"
        )

    def set_context_auto_compact(self, enabled: bool) -> ContextUsageSnapshot:
        raise UnsupportedRuntimeCommand(
            "context compaction policy is not available in this runtime backend"
        )

    async def cancel_turn(self, turn_id: str) -> None:
        pass

    def register_tools(self, tools) -> None:
        """Register a complete batch atomically, preserving existing tools on failure."""
        raise UnsupportedRuntimeCommand(
            "tool registration is not available in this runtime backend"
        )

    def unregister_tools(self, names) -> None:
        pass

    async def finalize_tools(self) -> None:
        pass

    def requires_composed_tool_approval(self, name: str) -> bool:
        raise UnsupportedRuntimeCommand(
            "composed tool policy is not available in this runtime backend"
        )

    def invoke_composed_tool(
        self,
        principal_id: str,
        name: str,
        request: dict[str, Any],
    ) -> Any:
        raise UnsupportedRuntimeCommand(
            "composed tool invocation is not available in this runtime backend"
        )

    def register_agent_loop_advice(
        self,
        kind: str,
        owner: str,
        priority: int,
        callback: Callable[..., Any],
    ) -> int:
        raise UnsupportedRuntimeCommand(
            "agent-loop advice is not available in this runtime backend"
        )

    def unregister_agent_loop_advice(self, registration_id: int) -> bool:
        return False

    def customization_diagnostics(self):
        raise UnsupportedRuntimeCommand(
            "customization diagnostics are not available in this runtime backend"
        )

    async def start_voice(self) -> None:
        raise UnsupportedRuntimeCommand("voice start is not available in this runtime backend")

    async def stop_voice(self) -> None:
        raise UnsupportedRuntimeCommand("voice stop is not available in this runtime backend")

    async def mute_speech(self, enabled: bool) -> None:
        raise UnsupportedRuntimeCommand("speech mute is not available in this runtime backend")

    async def approve_tool(self, tool_run_id: str) -> None:
        raise UnsupportedRuntimeCommand("tool approval is not available in this runtime backend")

    async def reject_tool(self, tool_run_id: str, reason: str = "") -> None:
        raise UnsupportedRuntimeCommand("tool rejection is not available in this runtime backend")

    @property
    def approval_policy(self):
        """Per-chat approval policy when this backend owns one; else None."""
        return None

    async def allow_tool_always(
        self,
        conversation_id: str,
        tool_name: str,
        tool_run_id: Optional[str] = None,
    ) -> None:
        raise UnsupportedRuntimeCommand(
            "tool allow-always is not available in this runtime backend"
        )

    def clear_tool_always(
        self, conversation_id: str, tool_name: str, actor: str = "desktop"
    ) -> tuple[bool, str, tuple[str, ...]]:
        raise UnsupportedRuntimeCommand(
            "tool allow-always revocation is not available in this runtime backend"
        )

    def set_chat_approval_policy(
        self, conversation_id: str, policy: str, actor: str = "desktop"
    ) -> tuple[str, tuple[str, ...]]:
        raise UnsupportedRuntimeCommand(
            "approval policy mutation is not available in this runtime backend"
        )

    def chat_approval_policy(self, conversation_id: str) -> tuple[str, tuple[str, ...]]:
        raise UnsupportedRuntimeCommand(
            "approval policy is not available in this runtime backend"
        )

    def file_access_state(self, conversation_id: str) -> tuple[str, int]:
        raise UnsupportedRuntimeCommand(
            "file access state is not available in this runtime backend"
        )

    def set_file_access(
        self,
        conversation_id: str,
        mode: str,
        expected_revision: Optional[int] = None,
    ) -> tuple[str, int]:
        raise UnsupportedRuntimeCommand(
            "file access mutation is not available in this runtime backend"
        )

    def approval_inputs(self, tool_run_id: str) -> tuple[str, str]:
        raise UnsupportedRuntimeCommand(
            "approval inputs are not available in this runtime backend"
        )

    def select_provider(
        self,
        provider: str,
        model: Optional[str] = None,
    ) -> tuple[str, Optional[str]]:
        """Switch the session's live LLM provider/model between turns."""
        raise UnsupportedRuntimeCommand(
            "provider selection is not available in this runtime backend"
        )

    def provider_catalog(
        self,
    ) -> tuple[tuple[Any, ...], Optional[str], Optional[str]]:
        """Return (entries, active_provider, active_model) for the gadget."""
        raise UnsupportedRuntimeCommand(
            "provider catalog is not available in this runtime backend"
        )

    def pin_conversation_provider(
        self,
        conversation_id: str,
        provider: str,
        model: Optional[str] = None,
    ) -> tuple[str, Optional[str]]:
        """Pin a resolved provider snapshot onto one conversation."""
        raise UnsupportedRuntimeCommand(
            "per-conversation provider pinning is not available in this runtime backend"
        )

    def conversation_pin(self, conversation_id: str) -> dict[str, Any]:
        """Return the resolved pin snapshot for one conversation."""
        raise UnsupportedRuntimeCommand(
            "per-conversation provider pinning is not available in this runtime backend"
        )

    def set_conversation_skills(
        self,
        conversation_id: str,
        skills: Optional[tuple[str, ...]],
    ) -> Optional[tuple[str, ...]]:
        """Scope one conversation's loaded skills; ``None`` inherits all."""
        raise UnsupportedRuntimeCommand(
            "per-conversation skill selection is not available in this runtime backend"
        )

    def conversation_skills(self, conversation_id: str) -> Optional[tuple[str, ...]]:
        raise UnsupportedRuntimeCommand(
            "per-conversation skill selection is not available in this runtime backend"
        )

    def skill_catalog(self) -> tuple[Any, ...]:
        raise UnsupportedRuntimeCommand(
            "per-conversation skill selection is not available in this runtime backend"
        )

    async def query_prolog(
        self,
        goal: str,
        max_solutions: int,
    ) -> tuple[dict[str, Any], ...]:
        raise UnsupportedRuntimeCommand("Prolog queries are not available in this runtime backend")

    async def stop(self) -> None:
        pass

    async def bind_memory_provider(self, provider) -> None:
        raise UnsupportedRuntimeCommand("plugin memory is not available in this runtime backend")

    def acquire_text_context(
        self, text: str, *, conversation_id: str, display_name: str,
        sensitivity: ContextSensitivity,
    ) -> str:
        raise UnsupportedRuntimeCommand("text context acquisition is not available in this runtime backend")

    def revoke_text_context(self, context_id: str, *, conversation_id: str) -> bool:
        raise UnsupportedRuntimeCommand("text context revocation is not available in this runtime backend")

    def import_upload_begin(self, upload_id: str, name: str, size_bytes: int) -> int:
        raise UnsupportedRuntimeCommand("import uploads are not available in this runtime backend")

    def import_upload_chunk(self, upload_id: str, seq: int, payload: bytes) -> int:
        raise UnsupportedRuntimeCommand("import uploads are not available in this runtime backend")

    def import_upload_commit(self, upload_id: str, sha256: str) -> tuple[int, bool]:
        raise UnsupportedRuntimeCommand("import uploads are not available in this runtime backend")

    def import_upload_cancel(self, upload_id: str) -> None:
        raise UnsupportedRuntimeCommand("import uploads are not available in this runtime backend")

    def import_upload_path(self, upload_id: str) -> Path:
        raise UnsupportedRuntimeCommand("import uploads are not available in this runtime backend")

    async def run_import(
        self,
        upload_id: str,
        provider: str,
        dry_run: bool,
        consent: bool,
        exclude_conversation_ids: tuple[str, ...] = (),
    ) -> dict:
        raise UnsupportedRuntimeCommand("chat import is not available in this runtime backend")

    async def run_forget(self, source: str, channel_id: str = "", consent: bool = False) -> dict:
        raise UnsupportedRuntimeCommand("chat import forget is not available in this runtime backend")


class LangGraphRuntimeBackend(RuntimeBackend):
    """Thin adapter over Zara's existing :class:`AgentManager`."""

    _memory_binding_lock = threading.Lock()

    def __init__(
        self,
        manager_factory: Optional[Callable[[], Any]] = None,
        *,
        router=None,
        semantic_first: bool = False,
        attachment_store: Optional[ContextAttachmentStore] = None,
        fail_closed: bool = False,
    ) -> None:
        self._manager_factory = manager_factory
        self._manager = None
        self._publisher = None
        self._background_runs = None
        self._router = router
        self._semantic_first = bool(semantic_first)
        self._fail_closed = bool(fail_closed)
        self._memory_session: Optional[str] = None
        if attachment_store is not None and not isinstance(attachment_store, ContextAttachmentStore):
            raise TypeError("attachment_store must be a ContextAttachmentStore")
        self._attachment_store = attachment_store
        self._owns_attachment_store = False
        self._attachment_owner = object()
        self._import_registry: Optional[ImportUploadRegistry] = None
        self._auto_compact_task: Optional[asyncio.Task] = None

    @property
    def principal_id(self) -> str:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        principal = getattr(manager, "principal", None)
        principal_id = getattr(principal, "principal_id", None)
        if not isinstance(principal_id, str) or not principal_id.strip():
            raise RuntimeError("runtime backend manager has no principal identity")
        return principal_id

    @property
    def file_access_policy(self):
        manager = self._manager
        if manager is None:
            return None
        registry = getattr(manager, "tool_registry", None)
        if registry is None:
            return None
        return registry.file_access_policy

    @property
    def tool_registry(self):
        """The manager's tool registry when this backend owns one; else None."""
        manager = self._manager
        if manager is None:
            return None
        return getattr(manager, "tool_registry", None)

    @property
    def approval_policy(self):
        manager = self._manager
        if manager is None:
            return None
        registry = getattr(manager, "tool_registry", None)
        if registry is None:
            return None
        return registry.approval_policy

    def _require_approval_policy(self):
        policy = self.approval_policy
        if policy is None:
            raise UnsupportedRuntimeCommand(
                "approval policy is not available in this runtime backend"
            )
        return policy

    def set_chat_approval_policy(
        self, conversation_id: str, policy: str, actor: str = "desktop"
    ) -> tuple[str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        applied = policy_store.set_policy(conversation_id, policy, actor=actor)
        return applied, policy_store.allowed_tools(conversation_id)

    def chat_approval_policy(self, conversation_id: str) -> tuple[str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        return policy_store.policy_for(conversation_id), policy_store.allowed_tools(
            conversation_id
        )

    async def allow_tool_always(
        self,
        conversation_id: str,
        tool_name: str,
        tool_run_id: Optional[str] = None,
    ) -> None:
        policy_store = self._require_approval_policy()
        policy_store.allow_tool_always(conversation_id, tool_name, actor="desktop")
        if tool_run_id:
            await self.approve_tool(tool_run_id)

    def clear_tool_always(
        self, conversation_id: str, tool_name: str, actor: str = "desktop"
    ) -> tuple[bool, str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        revoked = policy_store.forget_tool_always(conversation_id, tool_name, actor=actor)
        return revoked, policy_store.policy_for(conversation_id), policy_store.allowed_tools(
            conversation_id
        )

    def file_access_state(self, conversation_id: str) -> tuple[str, int]:
        policy = self.file_access_policy
        if policy is None:
            raise UnsupportedRuntimeCommand(
                "file access is not available in this runtime backend"
            )
        return policy.effective_mode(conversation_id).value, policy.revision(conversation_id)

    def set_file_access(
        self,
        conversation_id: str,
        mode: str,
        expected_revision: Optional[int] = None,
    ) -> tuple[str, int]:
        policy = self.file_access_policy
        if policy is None:
            raise UnsupportedRuntimeCommand(
                "file access is not available in this runtime backend"
            )
        if expected_revision is None:
            expected_revision = policy.revision(conversation_id)
        applied = policy.set_mode(
            conversation_id, mode, expected_revision=expected_revision, actor="desktop"
        )
        return applied.value, policy.revision(conversation_id)

    def approval_inputs(self, tool_run_id: str) -> tuple[str, str]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        controller = getattr(manager, "approval_controller", None)
        if controller is None:
            raise UnsupportedRuntimeCommand(
                "approval inputs are not available in this runtime backend"
            )
        inputs = controller.pending_inputs(tool_run_id)
        if inputs is None:
            from ..agent.approval import ToolApprovalError

            raise ToolApprovalError("tool approval is not pending")
        tool_name = controller.pending_tool_name(tool_run_id) or ""
        return tool_name, inputs

    def select_provider(
        self,
        provider: str,
        model: Optional[str] = None,
    ) -> tuple[str, Optional[str]]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        return manager.select_provider(provider, model)

    def pin_conversation_provider(
        self,
        conversation_id: str,
        provider: str,
        model: Optional[str] = None,
    ) -> tuple[str, Optional[str]]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        pin = getattr(manager, "pin_conversation", None)
        if pin is None:
            raise UnsupportedRuntimeCommand(
                "per-conversation provider pinning is not available in this backend"
            )
        return pin(conversation_id, provider, model)

    def conversation_pin(self, conversation_id: str) -> dict[str, Any]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        snapshot = getattr(manager, "conversation_snapshot", None)
        if snapshot is None:
            raise UnsupportedRuntimeCommand(
                "per-conversation provider pinning is not available in this backend"
            )
        return snapshot(conversation_id)

    def set_conversation_skills(
        self,
        conversation_id: str,
        skills: Optional[tuple[str, ...]],
    ) -> Optional[tuple[str, ...]]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        setter = getattr(manager, "set_conversation_skills", None)
        if setter is None:
            raise UnsupportedRuntimeCommand(
                "per-conversation skill selection is not available in this backend"
            )
        setter(conversation_id, skills)
        return skills

    def conversation_skills(self, conversation_id: str) -> Optional[tuple[str, ...]]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        getter = getattr(manager, "conversation_skills", None)
        if getter is None:
            raise UnsupportedRuntimeCommand(
                "per-conversation skill selection is not available in this backend"
            )
        selection = getter(conversation_id)
        return tuple(sorted(selection)) if selection is not None else None

    def skill_catalog(self) -> tuple[Any, ...]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        entries = getattr(manager, "skill_browser_entries", None)
        if entries is None:
            raise UnsupportedRuntimeCommand(
                "per-conversation skill selection is not available in this backend"
            )
        return tuple(entries())

    def provider_catalog(
        self,
    ) -> tuple[tuple[Any, ...], Optional[str], Optional[str]]:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        return manager.provider_catalog()

    def bind_event_publisher(self, publisher) -> None:
        self._publisher = publisher
        if self._manager is not None:
            bind = getattr(self._manager, "bind_event_publisher", None)
            if bind is not None:
                bind(publisher)

    def bind_background_runs(self, background_runs) -> None:
        """Bind the shared background-run seam (#654) onto the agent."""
        self._background_runs = background_runs
        if self._manager is not None:
            setter = getattr(self._manager, "bind_background_runs", None)
            if callable(setter):
                setter(background_runs)

    def enqueue_background_notice(self, text: str) -> bool:
        """Queue one background-run result for the active conversation."""
        manager = self._manager
        if manager is None:
            return False
        owner = getattr(manager, "context_manager", None)
        enqueue = getattr(owner, "enqueue_background_notice", None)
        if not callable(enqueue):
            return False
        return bool(enqueue(text))

    def commit_turn_result(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
    ) -> None:
        manager = self._manager
        if manager is None:
            return
        snapshot = manager.context_usage()
        self._maybe_schedule_auto_compact(manager, snapshot, conversation_id)

    def _maybe_schedule_auto_compact(
        self,
        manager,
        snapshot: ContextUsageSnapshot,
        conversation_id: Optional[str],
    ) -> None:
        policy = getattr(manager, "context_compaction_policy", None)
        if policy is None or not policy.enabled or not snapshot.compaction_supported:
            return
        if snapshot.budget_tokens <= 0:
            return
        active = snapshot.active_conversation_id
        if not active or (conversation_id is not None and conversation_id != active):
            return
        if snapshot.used_tokens < policy.threshold * snapshot.budget_tokens:
            return
        if self._auto_compact_task is not None and not self._auto_compact_task.done():
            return
        try:
            loop = asyncio.get_running_loop()
        except RuntimeError:
            return
        self._auto_compact_task = loop.create_task(self._auto_compact(conversation_id))

    async def _auto_compact(self, conversation_id: Optional[str]) -> None:
        manager = self._manager
        if manager is None:
            return
        try:
            result = await manager.compact_context(conversation_id, reason="auto")
        except ContextError as error:
            logger.info("[LangGraphBackend] auto-compaction skipped: %s", error)
            return
        except Exception as error:
            logger.warning("[LangGraphBackend] auto-compaction failed: %s", error)
            return
        logger.info(
            "[LangGraphBackend] auto-compacted conversation context: %s -> %s tokens",
            result.before_tokens,
            result.after_tokens,
        )

    def context_usage(self) -> ContextUsageSnapshot:
        manager = self._require_started_manager()
        return manager.context_usage()

    async def compact_context(
        self, conversation_id: Optional[str]
    ) -> tuple[bool, int, int]:
        manager = self._require_started_manager()
        result = await manager.compact_context(conversation_id, reason="manual")
        return result.changed, result.before_tokens, result.after_tokens

    def set_context_auto_compact(self, enabled: bool) -> ContextUsageSnapshot:
        if type(enabled) is not bool:
            raise ValueError("auto_compact must be a boolean")
        manager = self._require_started_manager()
        manager.context_compaction_policy.set_enabled(enabled)
        return manager.context_usage()

    def _require_started_manager(self):
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        return manager

    async def start(self) -> None:
        if self._manager is not None:
            return
        if self._manager_factory is None:
            from zara.agent import AgentManager

            self._manager_factory = lambda: AgentManager(principal=PrincipalContext.local_owner())
        manager = self._manager_factory()
        if self._attachment_store is not None:
            try:
                if getattr(manager, "principal", None) != self._attachment_store.principal:
                    raise ValueError("context store principal does not match runtime principal")
                self._attachment_store.bind_runtime(self._attachment_owner)
            except Exception:
                shutdown = getattr(manager, "shutdown_async", None)
                try:
                    if shutdown is not None:
                        await shutdown()
                    else:
                        exit_conversation = getattr(manager, "exit_conversation", None)
                        if exit_conversation is not None:
                            exit_conversation()
                except Exception:
                    logger.warning("Rejected context owner manager cleanup failed")
                raise
            self._owns_attachment_store = True
        self._manager = manager
        if self._publisher is not None:
            bind = getattr(self._manager, "bind_event_publisher", None)
            if bind is not None:
                bind(self._publisher)

    def bind_context_summary_work(self, work=None):
        binder = getattr(self._manager, "bind_context_summary_work", None)
        return binder(work) if callable(binder) else work

    def _context_acquisition_store(self) -> ContextAttachmentStore:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        principal = getattr(manager, "principal", None)
        if not isinstance(principal, PrincipalContext):
            raise ValueError("context acquisition requires a canonical runtime principal")
        store = self._attachment_store
        if store is None:
            store = ContextAttachmentStore(principal=principal)
            store.bind_runtime(self._attachment_owner)
            self._attachment_store = store
            self._owns_attachment_store = True
        if store.principal != principal:
            raise ValueError("context store principal does not match runtime principal")
        return store

    def acquire_text_context(
        self, text: str, *, conversation_id: str, display_name: str,
        sensitivity: ContextSensitivity,
    ) -> str:
        validate_context_acquisition(text, conversation_id, display_name, sensitivity)
        store = self._context_acquisition_store()
        return store.acquire_text(
            text, conversation_id=conversation_id, display_name=display_name,
            sensitivity=sensitivity, scope=ContextAttachmentScope.CONVERSATION,
        ).id

    def revoke_text_context(self, context_id: str, *, conversation_id: str) -> bool:
        return self._context_acquisition_store().revoke_conversation(context_id, conversation_id=conversation_id)

    def _require_import_registry(self) -> ImportUploadRegistry:
        if self._import_registry is not None:
            return self._import_registry
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        config = getattr(manager, "config", None)
        config_dir = getattr(config, "config_dir", None)
        if not config_dir:
            raise UnsupportedRuntimeCommand(
                "import uploads require a daemon-private state directory"
            )
        self._import_registry = ImportUploadRegistry(Path(config_dir) / "import_uploads")
        return self._import_registry

    def _import_tool(self, name: str):
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        registry = getattr(manager, "tool_registry", None)
        tool = registry.get_tool(name) if registry is not None else None
        if tool is None:
            raise UnsupportedRuntimeCommand(
                f"{name} is not available in this runtime backend"
            )
        return tool

    def import_upload_begin(self, upload_id: str, name: str, size_bytes: int) -> int:
        return self._require_import_registry().begin(upload_id, name, size_bytes)

    def import_upload_chunk(self, upload_id: str, seq: int, payload: bytes) -> int:
        return self._require_import_registry().append(upload_id, seq, payload)

    def import_upload_commit(self, upload_id: str, sha256: str) -> tuple[int, bool]:
        return self._require_import_registry().commit(upload_id, sha256)

    def import_upload_cancel(self, upload_id: str) -> None:
        self._require_import_registry().cancel(upload_id)

    def import_upload_path(self, upload_id: str) -> Path:
        return self._require_import_registry().path(upload_id)

    async def run_import(
        self,
        upload_id: str,
        provider: str,
        dry_run: bool,
        consent: bool,
        exclude_conversation_ids: tuple[str, ...] = (),
    ) -> dict:
        scratch = self._require_import_registry().verified_path(upload_id)
        tool = self._import_tool("chat_import.import")
        payload = await asyncio.to_thread(
            tool.invoke,
            {
                "path_or_uri": str(scratch),
                "provider": provider,
                "dry_run": bool(dry_run),
                "consent": bool(consent),
                "exclude_conversation_ids": list(exclude_conversation_ids),
            },
        )
        return _parse_plugin_result(payload)

    async def run_forget(self, source: str, channel_id: str = "", consent: bool = False) -> dict:
        tool = self._import_tool("chat_import.forget")
        payload = await asyncio.to_thread(
            tool.invoke,
            {"source": source, "channel_id": channel_id, "consent": bool(consent)},
        )
        return _parse_plugin_result(payload)

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        context_ids: tuple[str, ...] = (),
        system_context: Optional[str] = None,
        conversation_history: Optional[list] = None,
        latency_trace: Optional[LatencyTrace] = None,
        regenerate_of_turn: Optional[str] = None,
        tool_allowlist: Optional[tuple[str, ...]] = None,
    ) -> RuntimeTurnResult:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        store = self._attachment_store
        if store is not None and getattr(self._manager, "principal", None) != store.principal:
            raise ValueError("context store principal does not match runtime principal")
        lease = (store.begin_turn(conversation_id=conversation_id, turn_id=turn_id)
                 if store is not None and conversation_id else None)
        try:
            attachment_context = None
            if context_ids:
                if store is None:
                    raise UnsupportedRuntimeCommand(
                        "context attachments require an explicitly configured owner"
                    )
                attachment_context = store.render(
                    context_ids, conversation_id=conversation_id, turn_id=turn_id,
                )
            return await self._submit_turn(
                text, turn_id=turn_id, conversation_id=conversation_id,
                system_context=system_context, conversation_history=conversation_history,
                latency_trace=latency_trace, attachment_context=attachment_context,
                regenerate_of_turn=regenerate_of_turn,
                tool_allowlist=tool_allowlist,
            )
        finally:
            if lease is not None:
                store.finish_turn(lease)

    async def _submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        system_context: Optional[str] = None,
        conversation_history: Optional[list] = None,
        latency_trace: Optional[LatencyTrace] = None,
        attachment_context: Optional[str] = None,
        regenerate_of_turn: Optional[str] = None,
        tool_allowlist: Optional[tuple[str, ...]] = None,
    ) -> RuntimeTurnResult:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        task_turn = conversation_history is not None or system_context is not None
        command_like = command_gate.looks_like_command(text)

        if (
            self._semantic_first
            and not task_turn
            and self._router is None
            and command_like
        ):
            if self._fail_closed:
                logger.warning(
                    "Symbolic mode refuses the model fallback because the "
                    "semantic router is unavailable: %r",
                    text,
                )
                return RuntimeTurnResult(
                    response=SYMBOLIC_COMMAND_UNAVAILABLE,
                    metadata={"route": "deterministic_unavailable"},
                )
            logger.info(
                "Command-shaped turn falls back to the model because the "
                "semantic router is unavailable: %r",
                text,
            )

        if self._router is not None and not task_turn:
            conversation_manager = self._manager.conversation_manager
            in_conversation = bool(getattr(conversation_manager, "in_conversation", False))
            state = "conversation" if in_conversation else "passive"
            decision = await self._router.route(
                text,
                state=state,
                latency_trace=latency_trace,
                conversation_id=conversation_id,
            )
            if decision.action == "greeting":
                conversation_manager.enter_conversation()
                conversation_manager.conversation_history.clear()
                return RuntimeTurnResult(response=decision.response)
            if decision.action == "end_conversation":
                conversation_manager.exit_conversation()
                await self._rotate_memory_session()
                return RuntimeTurnResult(response=decision.response)
            if decision.action == "respond":
                self._commit_symbolic_turn(
                    text,
                    decision.response,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    conversation_manager=conversation_manager,
                    in_conversation=in_conversation,
                )
                await self._persist_turn(text, decision.response)
                return RuntimeTurnResult(response=decision.response)
            if (
                self._semantic_first
                and decision.action == "delegate"
                and command_like
            ):
                if self._fail_closed:
                    logger.warning(
                        "Symbolic mode refuses the model fallback after "
                        "deterministic command routing did not complete: %r",
                        text,
                    )
                    await self._persist_turn(text, SYMBOLIC_COMMAND_REFUSED)
                    return RuntimeTurnResult(
                        response=SYMBOLIC_COMMAND_REFUSED,
                        metadata={"route": "deterministic_failed"},
                    )
                logger.info(
                    "Deterministic command routing did not complete; "
                    "falling back to the model: %r",
                    text,
                )
            if not in_conversation:
                conversation_manager.enter_conversation()
                conversation_manager.conversation_history.clear()

        attachment_kwargs = {"attachment_context": attachment_context} if attachment_context else {}
        if tool_allowlist is not None:
            allowlist_kwargs = {"tool_allowlist": tuple(tool_allowlist)}
        else:
            allowlist_kwargs = {}
        result = await self._manager.process_async(
            text,
            turn_id=turn_id,
            conversation_id=conversation_id,
            latency_trace=latency_trace,
            stream_publisher=self._stream_publisher(turn_id, conversation_id),
            conversation_history=conversation_history,
            extra_system_context=system_context,
            regenerate_of_turn=regenerate_of_turn,
            background_runs=self._background_runs,
            **allowlist_kwargs,
            **attachment_kwargs,
        )
        raw_tool_results = result.get("tool_results", [])
        response = str(result.get("response", ""))
        self._publish_tool_results(
            raw_tool_results,
            turn_id=turn_id,
            conversation_id=conversation_id,
        )
        if not task_turn:
            await self._persist_turn(text, response)
        return RuntimeTurnResult(
            response=response,
            tool_results=tuple(
                item if isinstance(item, dict) else {"result": item}
                for item in raw_tool_results
            ),
        )

    def _publish_tool_results(
        self,
        raw_tool_results,
        *,
        turn_id: str,
        conversation_id: Optional[str],
    ) -> None:
        publisher = self._publisher
        if publisher is None or not raw_tool_results:
            return
        for item in raw_tool_results:
            if not isinstance(item, dict):
                continue
            payload = item.get("result", "")
            result_text = payload if isinstance(payload, str) else str(payload)
            tool_name = str(item.get("tool") or "tool")
            common = {
                "turn_id": turn_id,
                "conversation_id": conversation_id,
                "tool_run_id": None,
                "tool_name": tool_name,
            }
            if item.get("success", True):
                publisher(
                    events.ToolCompleted(success=True, result=result_text, **common)
                )
            else:
                publisher(events.ToolFailed(result=result_text, **common))

    async def cancel_turn(self, turn_id: str) -> None:
        if self._manager is not None:
            cancel = getattr(self._manager, "cancel_turn", None)
            if cancel is not None:
                await cancel(turn_id)

    def _memory_manager(self):
        if self._manager is None:
            return None
        return getattr(self._manager, "memory_manager", None)

    async def bind_memory_provider(self, provider) -> None:
        from zara.principals import PrincipalContext

        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        manager = self._manager
        principal = manager.principal or PrincipalContext.local_owner()
        if not isinstance(principal, PrincipalContext):
            raise TypeError("memory provider requires a canonical principal")
        bind = getattr(provider, "bind_principal", None)
        if not callable(bind):
            raise TypeError("memory provider must implement bind_principal")
        cancelled = threading.Event()
        try:
            await asyncio.to_thread(self._bind_memory_principal, provider, principal, cancelled)
        finally:
            cancelled.set()
        if self._manager is not manager:
            raise RuntimeError("runtime changed while binding memory provider")
        manager.replace_memory_manager(provider)
        self._memory_session = None

    @classmethod
    def _bind_memory_principal(cls, provider, principal, cancelled) -> None:
        from zara.principals import PrincipalContext

        if not cls._memory_binding_lock.acquire(timeout=1.0):
            raise RuntimeError("memory provider binding is busy")
        try:
            if cancelled.is_set():
                raise RuntimeError("memory provider binding was cancelled")
            previous = getattr(provider, "principal", None)
            previous_id = getattr(provider, "principal_id", None)
            if (previous is not None and previous != principal) or (
                previous_id is not None and previous_id != principal.principal_id
            ):
                raise ValueError("memory provider is already bound to another principal")
            provider.bind_principal(principal)
            if cancelled.is_set():
                raise RuntimeError("memory provider binding was cancelled")
            bound = getattr(provider, "principal", None)
            if (
                not isinstance(bound, PrincipalContext)
                or bound != principal
                or getattr(provider, "principal_id", None) != principal.principal_id
            ):
                raise ValueError("memory provider principal does not match runtime principal")
        finally:
            cls._memory_binding_lock.release()

    def _commit_symbolic_turn(
        self,
        text: str,
        response: str,
        *,
        turn_id: str,
        conversation_id: Optional[str],
        conversation_manager,
        in_conversation: bool,
    ) -> None:
        if not response:
            return
        manager = self._manager
        if manager is None:
            return
        context_owner = getattr(manager, "context_manager", None)
        if context_owner is None or getattr(context_owner, "busy", False):
            return
        try:
            if not in_conversation:
                conversation_manager.enter_conversation()
            if conversation_id != getattr(manager, "_context_conversation_id", None):
                context_owner.clear()
            manager._context_conversation_id = conversation_id
            from langchain_core.messages import AIMessage, HumanMessage

            messages = [
                *context_owner.history,
                HumanMessage(content=text),
                AIMessage(content=response),
            ]
            lease = context_owner.begin_turn(turn_id)
            context_owner.commit_result(lease, messages)
        except Exception:
            logger.warning(
                "History commit failed for deterministic turn %s",
                turn_id,
                exc_info=True,
            )

    async def _persist_turn(self, text: str, response: str) -> None:
        memory = self._memory_manager()
        if memory is None:
            return
        try:
            if self._memory_session is None:
                self._memory_session = await asyncio.to_thread(memory.start_session)
            await asyncio.to_thread(
                memory.add_message, self._memory_session, "user", text
            )
            if response:
                await asyncio.to_thread(
                    memory.add_message, self._memory_session, "assistant", response
                )
        except Exception:
            logger.warning("Memory persistence failed for daemon turn", exc_info=True)

    async def _rotate_memory_session(self) -> None:
        memory = self._memory_manager()
        if memory is None:
            return
        try:
            session = self._memory_session
            if session is not None:
                await asyncio.to_thread(memory.summarise_session, session)
            self._memory_session = await asyncio.to_thread(memory.start_session)
        except Exception:
            logger.warning(
                "Memory session rotation failed on conversation end", exc_info=True
            )

    def _stream_publisher(self, turn_id: str, conversation_id: Optional[str]):
        publisher = self._publisher
        if publisher is None:
            return None
        from ..agent import stream_events

        started = False
        thought_started = False

        def publish(event) -> None:
            nonlocal started, thought_started
            try:
                if type(event) is stream_events.ThoughtDelta:
                    if not thought_started:
                        thought_started = True
                        publisher(
                            events.ReasoningStarted(
                                turn_id=turn_id,
                                conversation_id=conversation_id,
                                label="agent",
                            )
                        )
                    publisher(
                        events.ReasoningDelta(
                            turn_id=turn_id,
                            conversation_id=conversation_id,
                            label="agent",
                            text=event.text,
                        )
                    )
                elif type(event) is stream_events.ThoughtCompleted:
                    if thought_started:
                        thought_started = False
                        publisher(
                            events.ReasoningCompleted(
                                turn_id=turn_id,
                                conversation_id=conversation_id,
                                label="agent",
                            )
                        )
                elif type(event) is stream_events.SentenceReady:
                    if not started:
                        started = True
                        publisher(
                            events.AssistantStarted(
                                turn_id=turn_id,
                                conversation_id=conversation_id,
                                label="agent",
                            )
                        )
                    publisher(
                        events.AssistantDelta(
                            turn_id=turn_id,
                            conversation_id=conversation_id,
                            label="agent",
                            text=event.text,
                        )
                    )
                elif type(event) is stream_events.Completed:
                    publisher(
                        events.AssistantComplete(
                            turn_id=turn_id,
                            conversation_id=conversation_id,
                            label="agent",
                            text=event.full_text,
                        )
                    )
            except Exception:
                logger.debug(
                    "Assistant stream event publication failed for turn %s",
                    turn_id,
                    exc_info=True,
                )

        return publish

    async def approve_tool(self, tool_run_id: str) -> None:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        approve = getattr(self._manager, "approve_tool", None)
        if approve is None:
            raise UnsupportedRuntimeCommand("tool approval is not available in this runtime backend")
        await approve(tool_run_id)

    async def reject_tool(self, tool_run_id: str, reason: str = "") -> None:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        reject = getattr(self._manager, "reject_tool", None)
        if reject is None:
            raise UnsupportedRuntimeCommand("tool rejection is not available in this runtime backend")
        await reject(tool_run_id, reason)

    async def query_prolog(
        self,
        goal: str,
        max_solutions: int,
    ) -> tuple[dict[str, Any], ...]:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        engine = getattr(self._manager, "prolog_engine", None)
        if engine is None:
            raise UnsupportedRuntimeCommand("the running Zara backend has no Prolog engine")
        return tuple(engine.query_all(goal, max_solutions=max_solutions))

    def register_tools(self, tools) -> None:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        self._manager.tool_registry.register_tools(list(tools))

    def unregister_tools(self, names) -> None:
        if self._manager is not None:
            self._manager.tool_registry.unregister_tools(list(names))

    def requires_composed_tool_approval(self, name: str) -> bool:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        return bool(manager.tool_registry.requires_approval(name))

    def invoke_composed_tool(
        self,
        principal_id: str,
        name: str,
        request: dict[str, Any],
    ) -> Any:
        manager = self._manager
        if manager is None:
            raise RuntimeError("runtime backend is not started")
        if principal_id != self.principal_id:
            raise PermissionError("composed tool invocation principal does not own this runtime")
        return manager.tool_registry.invoke_composed_tool(name, request)

    def register_agent_loop_advice(
        self,
        kind: str,
        owner: str,
        priority: int,
        callback: Callable[..., Any],
    ) -> int:
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        registry = getattr(self._manager, "agent_loop_advice", None)
        if registry is None:
            raise UnsupportedRuntimeCommand(
                "agent-loop advice is not available in this runtime backend"
            )
        return registry.register(
            kind,
            owner=owner,
            priority=priority,
            callback=callback,
        )

    def unregister_agent_loop_advice(self, registration_id: int) -> bool:
        if self._manager is None:
            return False
        registry = getattr(self._manager, "agent_loop_advice", None)
        if registry is None:
            return False
        return bool(registry.unregister(registration_id))

    def customization_diagnostics(self):
        if self._manager is None:
            raise RuntimeError("runtime backend is not started")
        diagnostics = getattr(self._manager, "customization_diagnostics", None)
        if diagnostics is None:
            raise UnsupportedRuntimeCommand(
                "customization diagnostics are not available in this runtime backend"
            )
        return diagnostics()

    async def stop(self) -> None:
        manager = self._manager
        self._manager = None
        if self._owns_attachment_store:
            self._attachment_store.unbind_runtime(self._attachment_owner)
            self._owns_attachment_store = False
        if manager is None:
            return
        shutdown = getattr(manager, "shutdown_async", None)
        if shutdown is not None:
            await shutdown()
        else:
            manager.exit_conversation()


def _prolog_rlm_approval_policy(config):
    """Build the per-chat approval authority the sidecar shares with the registry.

    Mirrors the AgentManager registry construction: same config section, same
    persistent store file, so every surface in the process consults one
    authority. Backends without the policy config keep the fail-closed
    always-ask sidecar behavior.
    """

    approval_config = getattr(config, "get_approval_policy_config", None)
    if not callable(approval_config):
        return None
    from ..agent.approval_policy import ChatApprovalPolicy

    config_dir = getattr(config, "config_dir", None)
    return ChatApprovalPolicy(
        default_enabled=approval_config()["approvals_enabled"],
        store_path=Path(config_dir) / "approval_policies.json" if config_dir else None,
    )


def create_runtime_backend(
    config=None,
    *,
    semantic_first: bool = False,
    fail_closed: Optional[bool] = None,
) -> RuntimeBackend:
    """Create Zara's canonical conversational backend."""

    if config is None:
        from zara.config import get_config

        config = get_config()

    backend_name = str(config.get("agent", "backend", "langgraph")).strip().lower()
    if backend_name in {"prolog_rlm", "prolog-rlm"}:
        from .prolog_rlm import PrologRLMRuntimeBackend

        principal = PrincipalContext.local_owner()
        return PrologRLMRuntimeBackend(
            str(config.get("agent", "prolog_rlm_endpoint", "http://127.0.0.1:18765/zara-runtime/v1")),
            principal_id=principal.principal_id,
            principal=principal,
            attachment_store=ContextAttachmentStore(principal=principal),
            approval_watchdog_seconds=config.get("agent", "prolog_rlm_approval_watchdog_seconds", 120.0),
            approval_policy=_prolog_rlm_approval_policy(config),
        )
    if backend_name != "langgraph":
        raise ValueError(
            f"Unsupported agent backend {backend_name!r}; choose 'langgraph'"
        )

    def manager_factory():
        from zara.agent import AgentManager

        return AgentManager(config=config, principal=PrincipalContext.local_owner())

    return LangGraphRuntimeBackend(
        manager_factory,
        semantic_first=semantic_first,
        fail_closed=(
            conversation_policy_fail_closed(config)
            if fail_closed is None
            else bool(fail_closed)
        ),
    )


class AgentRuntimeBackend(RuntimeBackend):
    """Backward-compatible facade over Zara's canonical LangGraph backend.

    RuntimeHost historically constructed ``AgentRuntimeBackend`` directly. The
    facade preserves that API while keeping backend construction in one place.
    Supplying ``manager_factory`` explicitly remains supported for tests and
    embedders.
    """

    def __init__(
        self,
        manager_factory: Optional[Callable[[], Any]] = None,
        *,
        config=None,
        router=None,
        semantic_first: bool = True,
        fail_closed: Optional[bool] = None,
    ) -> None:
        if manager_factory is not None:
            self._delegate: RuntimeBackend = LangGraphRuntimeBackend(
                manager_factory,
                router=router,
                semantic_first=semantic_first,
                fail_closed=bool(fail_closed) if fail_closed is not None else False,
            )
        else:
            self._delegate = create_runtime_backend(
                config,
                semantic_first=semantic_first,
                fail_closed=fail_closed,
            )

    @property
    def principal_id(self) -> str:
        return self._delegate.principal_id

    def bind_event_publisher(self, publisher) -> None:
        self._delegate.bind_event_publisher(publisher)

    async def start(self) -> None:
        await self._delegate.start()

    def bind_context_summary_work(self, work=None):
        return self._delegate.bind_context_summary_work(work)

    def context_usage(self) -> ContextUsageSnapshot:
        return self._delegate.context_usage()

    async def compact_context(
        self, conversation_id: Optional[str]
    ) -> tuple[bool, int, int]:
        return await self._delegate.compact_context(conversation_id)

    def set_context_auto_compact(self, enabled: bool) -> ContextUsageSnapshot:
        return self._delegate.set_context_auto_compact(enabled)

    async def bind_memory_provider(self, provider) -> None:
        await self._delegate.bind_memory_provider(provider)

    def acquire_text_context(
        self, text: str, *, conversation_id: str, display_name: str,
        sensitivity: ContextSensitivity,
    ) -> str:
        return self._delegate.acquire_text_context(
            text, conversation_id=conversation_id, display_name=display_name, sensitivity=sensitivity,
        )

    def revoke_text_context(self, context_id: str, *, conversation_id: str) -> bool:
        return self._delegate.revoke_text_context(context_id, conversation_id=conversation_id)

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        context_ids: tuple[str, ...] = (),
        system_context: Optional[str] = None,
        conversation_history: Optional[list] = None,
        latency_trace: Optional[LatencyTrace] = None,
        regenerate_of_turn: Optional[str] = None,
    ) -> RuntimeTurnResult:
        return await self._delegate.submit_turn(
            text,
            turn_id=turn_id,
            conversation_id=conversation_id,
            context_ids=context_ids,
            system_context=system_context,
            conversation_history=conversation_history,
            latency_trace=latency_trace,
            regenerate_of_turn=regenerate_of_turn,
        )

    async def cancel_turn(self, turn_id: str) -> None:
        await self._delegate.cancel_turn(turn_id)

    def register_tools(self, tools) -> None:
        self._delegate.register_tools(tools)

    def unregister_tools(self, names) -> None:
        self._delegate.unregister_tools(names)

    def requires_composed_tool_approval(self, name: str) -> bool:
        return self._delegate.requires_composed_tool_approval(name)

    def invoke_composed_tool(
        self,
        principal_id: str,
        name: str,
        request: dict[str, Any],
    ) -> Any:
        return self._delegate.invoke_composed_tool(principal_id, name, request)

    def register_agent_loop_advice(
        self,
        kind: str,
        owner: str,
        priority: int,
        callback: Callable[..., Any],
    ) -> int:
        return self._delegate.register_agent_loop_advice(
            kind,
            owner=owner,
            priority=priority,
            callback=callback,
        )

    def unregister_agent_loop_advice(self, registration_id: int) -> bool:
        return self._delegate.unregister_agent_loop_advice(registration_id)

    def customization_diagnostics(self):
        return self._delegate.customization_diagnostics()

    async def start_voice(self) -> None:
        await self._delegate.start_voice()

    async def stop_voice(self) -> None:
        await self._delegate.stop_voice()

    async def mute_speech(self, enabled: bool) -> None:
        await self._delegate.mute_speech(enabled)

    async def approve_tool(self, tool_run_id: str) -> None:
        await self._delegate.approve_tool(tool_run_id)

    async def reject_tool(self, tool_run_id: str, reason: str = "") -> None:
        await self._delegate.reject_tool(tool_run_id, reason)

    async def allow_tool_always(
        self,
        conversation_id: str,
        tool_name: str,
        tool_run_id: Optional[str] = None,
    ) -> None:
        await self._delegate.allow_tool_always(
            conversation_id, tool_name, tool_run_id=tool_run_id
        )

    def clear_tool_always(
        self, conversation_id: str, tool_name: str, actor: str = "desktop"
    ) -> tuple[bool, str, tuple[str, ...]]:
        return self._delegate.clear_tool_always(conversation_id, tool_name, actor=actor)

    def set_chat_approval_policy(
        self, conversation_id: str, policy: str, actor: str = "desktop"
    ) -> tuple[str, tuple[str, ...]]:
        return self._delegate.set_chat_approval_policy(conversation_id, policy, actor=actor)

    def chat_approval_policy(self, conversation_id: str) -> tuple[str, tuple[str, ...]]:
        return self._delegate.chat_approval_policy(conversation_id)

    def file_access_state(self, conversation_id: str) -> tuple[str, int]:
        return self._delegate.file_access_state(conversation_id)

    def set_file_access(
        self,
        conversation_id: str,
        mode: str,
        expected_revision: Optional[int] = None,
    ) -> tuple[str, int]:
        return self._delegate.set_file_access(
            conversation_id, mode, expected_revision=expected_revision
        )

    def approval_inputs(self, tool_run_id: str) -> tuple[str, str]:
        return self._delegate.approval_inputs(tool_run_id)

    async def query_prolog(
        self,
        goal: str,
        max_solutions: int,
    ) -> tuple[dict[str, Any], ...]:
        return await self._delegate.query_prolog(goal, max_solutions)

    def import_upload_begin(self, upload_id: str, name: str, size_bytes: int) -> int:
        return self._delegate.import_upload_begin(upload_id, name, size_bytes)

    def import_upload_chunk(self, upload_id: str, seq: int, payload: bytes) -> int:
        return self._delegate.import_upload_chunk(upload_id, seq, payload)

    def import_upload_commit(self, upload_id: str, sha256: str) -> tuple[int, bool]:
        return self._delegate.import_upload_commit(upload_id, sha256)

    def import_upload_cancel(self, upload_id: str) -> None:
        self._delegate.import_upload_cancel(upload_id)

    def import_upload_path(self, upload_id: str) -> Path:
        return self._delegate.import_upload_path(upload_id)

    async def run_import(
        self,
        upload_id: str,
        provider: str,
        dry_run: bool,
        consent: bool,
        exclude_conversation_ids: tuple[str, ...] = (),
    ) -> dict:
        return await self._delegate.run_import(
            upload_id, provider, dry_run, consent, exclude_conversation_ids
        )

    async def run_forget(self, source: str, channel_id: str = "", consent: bool = False) -> dict:
        return await self._delegate.run_forget(source, channel_id, consent=consent)

    async def stop(self) -> None:
        await self._delegate.stop()


__all__ = [
    "AgentRuntimeBackend",
    "LangGraphRuntimeBackend",
    "RuntimeBackend",
    "RuntimeTurnResult",
    "UnsupportedRuntimeCommand",
    "conversation_policy_fail_closed",
    "create_runtime_backend",
]
