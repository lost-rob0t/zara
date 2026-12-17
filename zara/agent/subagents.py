"""Bounded subagents riding the background-run seam (#647, seam from #654).

A subagent is a child conversation with a scoped task: it runs through the
same isolated submit path long-horizon tasks use (own context window, fresh
turn id, no shared mutable conversation state), and the parent receives one
bounded synthesized result with provenance — never a raw transcript dump.

Parallel subagents are bounded by configuration. Tool policy is inherited but
restricted: approval-requiring tools and the subagent tool family are dropped
deny-by-default, so a child can never open a new approval channel or spawn
further subagents. Failure and cancellation propagate to the parent as
structured results, never as a silent hang.
"""

from __future__ import annotations

import asyncio
import logging
import time
import uuid
from contextvars import ContextVar, Token
from dataclasses import dataclass
from typing import Any, Awaitable, Callable, Iterable, Optional

from ..latency import LatencyTrace
from ..runtime import events
from .background_runs import BackgroundRun, BackgroundRunManager

logger = logging.getLogger(__name__)

SUBAGENT_TOOL_LABEL = "subagent"
SUBAGENT_RESULT_MAX_CHARS = 4000
SUBAGENT_TASK_MAX_CHARS = 2000

SUBAGENT_TOOL_NAMES = ("spawn_subagent", "subagent_status", "subagent_cancel")

_PARENT_TURN: ContextVar[str] = ContextVar("zara_subagent_parent_turn", default="")


def bind_parent_turn(turn_id: str) -> Token:
    """Bind the running turn id so spawned subagents record provenance."""
    return _PARENT_TURN.set(str(turn_id or ""))


def reset_parent_turn(token: Token) -> None:
    _PARENT_TURN.reset(token)


def current_parent_turn_id() -> str:
    return _PARENT_TURN.get()


SubmitTurn = Callable[..., Awaitable[Any]]
AllocateTurnId = Callable[[], Awaitable[str]]
CancelTurn = Callable[[str], Awaitable[None]]
NoticeCallback = Callable[["SubagentResult"], None]


class SubagentLimitError(RuntimeError):
    """Raised when the configured concurrent subagent bound is reached."""


@dataclass(frozen=True)
class SubagentResult:
    """The bounded hand-off the parent conversation receives."""

    run_id: str
    task: str
    status: str
    result: str = ""
    reason: str = ""
    parent_turn_id: str = ""
    conversation_id: Optional[str] = None
    duration_ms: float = 0.0
    allowlist: tuple[str, ...] = ()
    max_chars: int = SUBAGENT_RESULT_MAX_CHARS

    @property
    def notice_text(self) -> str:
        if self.status == "completed":
            head = f"[subagent {self.run_id}] task completed"
        else:
            head = f"[subagent {self.run_id}] task {self.status}"
        text = f"{head}: {self.result or self.reason}"
        text = (
            f"{text}\n(spawned by turn {self.parent_turn_id}, "
            f"{self.duration_ms:.0f} ms)"
        )
        if len(text) > self.max_chars:
            text = text[: self.max_chars - 3] + "..."
        return text


class SubagentToolPolicy:
    """Inherited-but-restricted tool policy for one child run."""

    def __init__(self, allowlist: Iterable[str]) -> None:
        self._allowlist = frozenset(allowlist)

    @classmethod
    def from_parent(
        cls,
        parent_tools: Iterable[str],
        *,
        approval_required: Callable[[str], bool],
    ) -> "SubagentToolPolicy":
        allowed = []
        for name in parent_tools:
            if name in SUBAGENT_TOOL_NAMES:
                continue
            try:
                if approval_required(name):
                    continue
            except Exception:
                continue
            allowed.append(name)
        return cls(tuple(allowed))

    @property
    def allowlist(self) -> tuple[str, ...]:
        return tuple(sorted(self._allowlist))

    def permitted(self, name: str) -> bool:
        if name in SUBAGENT_TOOL_NAMES:
            return False
        return name in self._allowlist


class RestrictedToolRegistry:
    """Read-only registry view exposing only policy-permitted tools.

    Tools outside the allowlist are simply not bound for the child turn: the
    model cannot call them, and if it tries anyway no approval is ever
    requested — the executor answers the call with its structured unknown-tool
    failure, so a hallucinated denied tool can never open the operator
    approval channel (which the child shares with its parent) or recurse.
    """

    def __init__(self, parent: Any, policy: SubagentToolPolicy) -> None:
        self._parent = parent
        self._policy = policy

    def to_langchain_tools(self):
        return [
            tool
            for tool in self._parent.to_langchain_tools()
            if self._policy.permitted(getattr(tool, "name", ""))
        ]

    def get_tool(self, name: str):
        if not self._policy.permitted(name):
            return None
        return self._parent.get_tool(name)

    def requires_approval(self, name: str, conversation_id=None, args=None) -> bool:
        if not self._policy.permitted(name):
            # A policy-denied tool can never run in this turn, so no approval
            # decision can ever apply to it. Answering "not approval-gated"
            # keeps the executor's structured denial instead of detouring the
            # call through the operator approval channel.
            return False
        return bool(
            self._parent.requires_approval(
                name, conversation_id=conversation_id, args=args
            )
        )

    async def prepare_async(self):
        prepare = getattr(self._parent, "prepare_async", None)
        if callable(prepare):
            await prepare()
        return None

    def dynamic_system_context(self):
        dynamic = getattr(self._parent, "dynamic_system_context", None)
        return dynamic() if callable(dynamic) else None


def child_system_context(task: str, allowlist: Iterable[str]) -> str:
    allowed = ", ".join(sorted(set(allowlist))) or "(none)"
    return (
        "You are a bounded subagent. Complete the task below and return a short "
        "synthesized result. You have no access to the parent conversation "
        "history. Only these tools are available to you; everything else is "
        f"denied: {allowed}. Never request approvals.\n\nTask:\n{task}"
    )


def bounded_synthesis(text: str, limit: int = SUBAGENT_RESULT_MAX_CHARS) -> str:
    text = str(text or "")
    if len(text) > limit:
        return text[: limit - 3] + "..."
    return text


class SubagentManager:
    """Spawns bounded child agent turns and hands results to the parent."""

    def __init__(
        self,
        *,
        submit_turn: SubmitTurn,
        allocate_turn_id: AllocateTurnId,
        cancel_turn: CancelTurn,
        parent_tools: Iterable[str],
        approval_required: Callable[[str], bool],
        publisher: Optional[Callable[[events.RuntimeEvent], Any]] = None,
        background_runs: Optional[BackgroundRunManager] = None,
        notices: Optional[NoticeCallback] = None,
        max_concurrent: int = 2,
        result_max_chars: int = SUBAGENT_RESULT_MAX_CHARS,
    ) -> None:
        if max_concurrent < 1:
            raise ValueError("max_concurrent must be at least 1")
        if result_max_chars < 1:
            raise ValueError("result_max_chars must be positive")
        self._submit_turn = submit_turn
        self._allocate_turn_id = allocate_turn_id
        self._cancel_turn = cancel_turn
        self._parent_tools = tuple(parent_tools)
        self._approval_required = approval_required
        self._publisher = publisher
        self._notices = notices
        self._max_concurrent = max_concurrent
        self._result_max_chars = result_max_chars
        self._runs = background_runs or BackgroundRunManager(publisher=publisher)
        self._pending: dict[str, dict[str, Any]] = {}
        self._waiters: dict[str, asyncio.Future] = {}

    # ------------------------------------------------------------------
    # Introspection

    @property
    def background_runs(self) -> BackgroundRunManager:
        return self._runs

    def active_count(self) -> int:
        return len(self._pending)

    # ------------------------------------------------------------------
    # Spawning

    async def spawn(
        self,
        task_text: str,
        *,
        parent_turn_id: str,
        conversation_id: Optional[str] = None,
        allowlist: Optional[Iterable[str]] = None,
    ) -> SubagentResult:
        task = str(task_text or "").strip()
        if not task:
            raise ValueError("subagent task must be a non-empty string")
        if len(task) > SUBAGENT_TASK_MAX_CHARS:
            task = task[:SUBAGENT_TASK_MAX_CHARS]
        if self.active_count() >= self._max_concurrent:
            raise SubagentLimitError(
                f"subagent concurrency limit reached ({self._max_concurrent} running)"
            )
        # The child policy is always derived from the parent's real tool
        # surface, never taken from the model's suggestion: the suggestion is
        # at most an intersection subset of the inherited restricted set.
        policy = SubagentToolPolicy.from_parent(
            self._parent_tools, approval_required=self._approval_required
        )
        if allowlist is None:
            allowed = policy.allowlist
        else:
            suggested = []
            for name in allowlist:
                name = str(name).strip()
                if name and name not in suggested and policy.permitted(name):
                    suggested.append(name)
            allowed = tuple(suggested)
        run_id = uuid.uuid4().hex[:12]
        loop = asyncio.get_running_loop()
        future: asyncio.Future = loop.create_future()
        self._pending[run_id] = {
            "task": task,
            "parent_turn_id": parent_turn_id,
            "conversation_id": conversation_id,
            "allowlist": allowed,
        }
        self._waiters[run_id] = future
        try:
            self._publish(
                events.ToolStarted(
                    turn_id=parent_turn_id,
                    conversation_id=conversation_id,
                    label=SUBAGENT_TOOL_LABEL,
                    tool_run_id=run_id,
                    tool_name=SUBAGENT_TOOL_LABEL,
                )
            )
            self._runs.start(
                run_id=run_id,
                tool_name=SUBAGENT_TOOL_LABEL,
                tool_run_id=run_id,
                turn_id=parent_turn_id,
                conversation_id=conversation_id,
                work=lambda: self._run_child(run_id, task, allowed),
                on_complete=lambda outcome: self._on_child_settled(outcome),
            )
        except Exception:
            self._pending.pop(run_id, None)
            self._waiters.pop(run_id, None)
            raise
        try:
            return await future
        except asyncio.CancelledError:
            # The parent turn was cancelled: stop the child, cancel its
            # coordinator-side turn, deliver a structured cancelled result to
            # the parent conversation, and let the cancellation keep
            # propagating to the parent's own seam.
            await self._runs.cancel_and_join(
                run_id, reason="parent turn cancelled", timeout=5.0
            )
            raise

    async def _run_child(self, run_id: str, task: str, allowed: tuple[str, ...]) -> str:
        turn_id = await self._allocate_turn_id()
        pending = self._pending.get(run_id)
        if pending is not None:
            pending["child_turn_id"] = turn_id
        context = child_system_context(task, allowed)
        trace = LatencyTrace(trace_id=turn_id)
        result = await self._submit_turn(
            (
                f"[subagent task] {task}\n"
                "Reply with the final synthesized result only."
            ),
            turn_id=turn_id,
            conversation_id=None,
            system_context=context,
            latency_trace=trace,
            # Never None: an absent allowlist would hand the child the raw
            # parent registry. The restricted set (possibly empty → deny-all)
            # is the only thing a child turn may run against.
            tool_allowlist=allowed,
        )
        return bounded_synthesis(getattr(result, "response", "") or "", self._result_max_chars)

    def _on_child_settled(self, outcome: BackgroundRun) -> None:
        pending = self._pending.pop(outcome.run_id, None)
        if pending is None:
            return
        duration_ms = 0.0
        if outcome.finished_at is not None:
            duration_ms = max(0.0, (outcome.finished_at - outcome.started_at) * 1000.0)
        if outcome.status == "completed":
            result = SubagentResult(
                run_id=outcome.run_id,
                task=str(pending["task"]),
                status="completed",
                result=outcome.result_text,
                parent_turn_id=str(pending["parent_turn_id"]),
                conversation_id=pending.get("conversation_id"),
                duration_ms=duration_ms,
                allowlist=tuple(pending.get("allowlist", ())),
                max_chars=self._result_max_chars,
            )
        else:
            result = SubagentResult(
                run_id=outcome.run_id,
                task=str(pending["task"]),
                status=outcome.status,
                reason=outcome.reason or outcome.status,
                parent_turn_id=str(pending["parent_turn_id"]),
                conversation_id=pending.get("conversation_id"),
                duration_ms=duration_ms,
                allowlist=tuple(pending.get("allowlist", ())),
                max_chars=self._result_max_chars,
            )
            child_turn_id = str(pending.get("child_turn_id") or "")
            if child_turn_id:
                # A dead child leaves its coordinator-side turn behind; cancel
                # it the same way the long-horizon task runner does.
                self._cancel_child_turn(child_turn_id)
        future = self._waiters.pop(outcome.run_id, None)
        if future is not None and not future.done():
            future.set_result(result)
        if self._notices is not None:
            try:
                self._notices(result)
            except Exception:
                logger.warning(
                    "[Subagents] result delivery failed for %s",
                    outcome.run_id,
                    exc_info=True,
                )

    def _cancel_child_turn(self, turn_id: str) -> None:
        async def cancel():
            try:
                await self._cancel_turn(turn_id)
            except Exception:
                logger.warning(
                    "[Subagents] coordinator cancellation failed for child turn %s",
                    turn_id,
                    exc_info=True,
                )

        try:
            asyncio.get_running_loop().create_task(cancel())
        except RuntimeError:
            logger.debug(
                "[Subagents] no running loop to cancel child turn %s", turn_id
            )

    # ------------------------------------------------------------------
    # Lifecycle

    def _publish(self, event: events.RuntimeEvent) -> None:
        if self._publisher is None:
            return
        try:
            self._publisher(event)
        except Exception:
            logger.debug("[Subagents] event publication failed", exc_info=True)

    async def cancel(self, run_id: str, *, reason: str = "cancelled") -> bool:
        return await self._runs.cancel_and_join(run_id, reason=reason, timeout=5.0)

    async def stop(self, *, reason: str = "runtime shutdown") -> int:
        """Cancel every running child with a surfaced reason; bounded drain."""
        return await self._runs.shutdown(reason=reason, timeout=5.0)
