"""Backgroundable tool runs — the one detach seam (#654, shared with #647).

A running tool call can be backgrounded: the tools node hands the live
invocation to :class:`BackgroundRunManager`, answers the model immediately
with a bounded placeholder, and keeps the turn moving. When the run settles,
its bounded result is delivered into the originating conversation (including
after the turn already ended) and surfaced through the existing tool event
lifecycle. Long-horizon subagents (#647) ride the same manager, so there is
exactly one background seam.

The manager never forks the conversational loop and never adds an approval
channel: backgrounded work is still ordinary tool invocation executed under
the existing approval decisions, and cancellation uses the same cooperative
cancellation machinery as inline runs.
"""

from __future__ import annotations

import asyncio
import logging
import threading
import time
import uuid
from dataclasses import dataclass
from typing import Any, Awaitable, Callable, Iterable, Optional

from ..error_text import bounded_error_text
from ..runtime import events

logger = logging.getLogger(__name__)

RUNNING = "running"
COMPLETED = "completed"
FAILED = "failed"
CANCELLED = "cancelled"

TERMINAL_STATUSES = frozenset({COMPLETED, FAILED, CANCELLED})

BACKGROUND_NOTICE_PREFIX = "[background"

DEFAULT_MAX_RESULT_CHARS = 16_000
DEFAULT_MAX_ACTIVE_RUNS = 16
DEFAULT_MAX_HISTORY = 64


@dataclass(frozen=True)
class BackgroundRun:
    """One detached tool (or subagent) invocation and its terminal outcome."""

    run_id: str
    tool_name: str
    tool_run_id: Optional[str]
    turn_id: Optional[str]
    conversation_id: Optional[str]
    status: str = RUNNING
    result_text: str = ""
    reason: str = ""
    stale_turn: bool = False
    started_at: float = 0.0
    finished_at: Optional[float] = None

    @property
    def terminal(self) -> bool:
        return self.status in TERMINAL_STATUSES


class BackgroundRunLimitError(RuntimeError):
    """Raised when the configured concurrent background-run bound is hit."""


CompleteCallback = Callable[[BackgroundRun], None]
ActiveTurnId = Callable[[], Optional[str]]


def bounded_result_text(text: str, limit: int) -> str:
    if len(text) > limit:
        return text[: limit - 3] + "..."
    return text


class BackgroundRunManager:
    """Owns detached tool invocations from start to surfaced terminal outcome."""

    def __init__(
        self,
        *,
        publisher: Optional[Callable[[events.RuntimeEvent], Any]] = None,
        result_max_chars: int = DEFAULT_MAX_RESULT_CHARS,
        max_active: int = DEFAULT_MAX_ACTIVE_RUNS,
        max_history: int = DEFAULT_MAX_HISTORY,
        clock: Callable[[], float] = time.monotonic,
        run_id_factory: Callable[[], str] = lambda: uuid.uuid4().hex[:12],
    ) -> None:
        if result_max_chars < 1:
            raise ValueError("result_max_chars must be positive")
        if max_active < 1:
            raise ValueError("max_active must be at least 1")
        if max_history < 1:
            raise ValueError("max_history must be at least 1")
        self._publisher = publisher
        self._result_max_chars = result_max_chars
        self._max_active = max_active
        self._max_history = max_history
        self._clock = clock
        self._run_id_factory = run_id_factory
        self._lock = threading.RLock()
        self._runs: dict[str, BackgroundRun] = {}
        self._order: list[str] = []
        self._tasks: dict[str, asyncio.Task] = {}
        self._callbacks: dict[str, Optional[CompleteCallback]] = {}
        self._turn_watchers: dict[str, Optional[ActiveTurnId]] = {}
        self._cancel_reasons: dict[str, str] = {}
        self._stopping = False

    # ------------------------------------------------------------------
    # Starting

    def start(
        self,
        *,
        tool_name: str,
        tool_run_id: Optional[str],
        turn_id: Optional[str],
        conversation_id: Optional[str],
        work: Callable[[], Awaitable[str]],
        on_complete: Optional[CompleteCallback] = None,
        active_turn_id: Optional[ActiveTurnId] = None,
        run_id: Optional[str] = None,
    ) -> BackgroundRun:
        if self._stopping:
            raise BackgroundRunLimitError("background-run manager is shutting down")
        run_id = run_id or self._run_id_factory()
        with self._lock:
            active = sum(1 for run in self._runs.values() if not run.terminal)
            if active >= self._max_active:
                raise BackgroundRunLimitError(
                    f"background run limit reached ({self._max_active} active)"
                )
        record = BackgroundRun(
            run_id=run_id,
            tool_name=tool_name,
            tool_run_id=tool_run_id,
            turn_id=turn_id,
            conversation_id=conversation_id,
            started_at=self._clock(),
        )
        with self._lock:
            self._runs[run_id] = record
            self._order.append(run_id)
            self._callbacks[run_id] = on_complete
            self._turn_watchers[run_id] = active_turn_id
            self._trim_history_locked()
        task = asyncio.create_task(
            self._run_work(record, work), name=f"zara-bg-{run_id}"
        )
        with self._lock:
            self._tasks[run_id] = task
        task.add_done_callback(
            lambda _task, rid=run_id: self._tasks.pop(rid, None)
        )
        return record

    def _trim_history_locked(self) -> None:
        while len(self._order) > self._max_history:
            oldest = self._order.pop(0)
            record = self._runs.get(oldest)
            if record is not None and record.terminal:
                self._runs.pop(oldest, None)
                self._callbacks.pop(oldest, None)
                self._turn_watchers.pop(oldest, None)

    async def _run_work(self, record: BackgroundRun, work: Callable[[], Awaitable[str]]) -> None:
        try:
            result_text = await work()
        except asyncio.CancelledError:
            with self._lock:
                reason = self._cancel_reasons.pop(record.run_id, "cancelled")
            self._settle(record, CANCELLED, reason=reason)
            return
        except Exception as error:
            detail = bounded_error_text(f"{type(error).__name__}: {error}")
            logger.warning(
                "[BackgroundRuns] run %s (%s) failed: %s",
                record.run_id,
                record.tool_name,
                detail,
            )
            self._settle(record, FAILED, reason=detail)
            return
        self._settle(
            record,
            COMPLETED,
            result_text=bounded_result_text(str(result_text), self._result_max_chars),
        )

    def _settle(
        self,
        record: BackgroundRun,
        status: str,
        *,
        result_text: str = "",
        reason: str = "",
    ) -> bool:
        stale = False
        with self._lock:
            watcher = self._turn_watchers.get(record.run_id)
        if watcher is not None:
            try:
                stale = watcher() != record.turn_id
            except Exception:
                logger.debug(
                    "[BackgroundRuns] stale-turn detection failed for %s",
                    record.run_id,
                    exc_info=True,
                )
        settled = BackgroundRun(
            run_id=record.run_id,
            tool_name=record.tool_name,
            tool_run_id=record.tool_run_id,
            turn_id=record.turn_id,
            conversation_id=record.conversation_id,
            status=status,
            result_text=result_text,
            reason=reason,
            stale_turn=stale,
            started_at=record.started_at,
            finished_at=self._clock(),
        )
        with self._lock:
            # One settlement wins: shutdown/reconnect may already have closed
            # this run with its own surfaced reason.
            if self._runs.get(record.run_id) is not record:
                return False
            self._runs[record.run_id] = settled
            callback = self._callbacks.pop(record.run_id, None)
            self._turn_watchers.pop(record.run_id, None)
        self._publish_terminal(settled)
        if callback is not None:
            self._deliver(settled, callback)
        return True

    def _deliver(self, outcome: BackgroundRun, on_complete: CompleteCallback) -> None:
        try:
            on_complete(outcome)
        except Exception:
            # The outcome stays in the registry and on the bus even when the
            # conversation seam cannot accept it right now.
            logger.warning(
                "[BackgroundRuns] result delivery failed for run %s",
                outcome.run_id,
                exc_info=True,
            )

    def _publish_terminal(self, outcome: BackgroundRun) -> None:
        publisher = self._publisher
        if publisher is None:
            return
        common = {
            "turn_id": outcome.turn_id,
            "conversation_id": outcome.conversation_id,
            "label": outcome.tool_name,
            "tool_run_id": outcome.tool_run_id,
            "tool_name": outcome.tool_name,
        }
        try:
            if outcome.status == COMPLETED:
                publisher(
                    events.ToolCompleted(success=True, result=outcome.result_text, **common)
                )
            elif outcome.status == FAILED:
                publisher(
                    events.ToolFailed(reason=outcome.reason, result=outcome.result_text, **common)
                )
            else:
                publisher(events.ToolCancelled(reason=outcome.reason, **common))
        except Exception:
            logger.debug(
                "[BackgroundRuns] terminal event publication failed for %s",
                outcome.run_id,
                exc_info=True,
            )

    # ------------------------------------------------------------------
    # Cancellation and lifecycle

    def _resolve(self, run_id: str) -> Optional[str]:
        """Accept either the manager run id or the model-visible tool run id."""
        with self._lock:
            if run_id in self._runs:
                return run_id
            for candidate, record in self._runs.items():
                if record.tool_run_id == run_id:
                    return candidate
        return None

    def cancel(self, run_id: str, reason: str = "cancelled") -> bool:
        resolved = self._resolve(run_id)
        if resolved is None:
            return False
        with self._lock:
            record = self._runs.get(resolved)
            task = self._tasks.get(resolved)
        if record is None or record.terminal or task is None or task.done():
            return False
        self._cancel_reasons[resolved] = reason
        task.cancel()
        return True

    async def cancel_and_join(
        self,
        run_id: str,
        *,
        reason: str = "cancelled",
        timeout: float = 5.0,
    ) -> bool:
        """Cancel one run and wait until its surfaced settlement completes."""
        if not self.cancel(run_id, reason=reason):
            return False
        resolved = self._resolve(run_id)
        loop = asyncio.get_running_loop()
        deadline = loop.time() + timeout
        while loop.time() < deadline:
            with self._lock:
                record = self._runs.get(resolved) if resolved else None
            if record is not None and record.terminal:
                return True
            await asyncio.sleep(0.01)
        return False

    def snapshot(self) -> tuple[BackgroundRun, ...]:
        with self._lock:
            return tuple(
                self._runs[run_id] for run_id in self._order if run_id in self._runs
            )

    def active(self) -> tuple[BackgroundRun, ...]:
        return tuple(run for run in self.snapshot() if not run.terminal)

    def reconnect(
        self,
        in_flight: Iterable[BackgroundRun],
        *,
        reason: str = "runtime restarted",
        on_complete: Optional[CompleteCallback] = None,
    ) -> tuple[BackgroundRun, ...]:
        """Adopt runs left in flight by a dead process.

        In-memory work does not survive a restart; reconnect records every
        adopted run as a surfaced structured failure instead of dropping it,
        so the conversation learns what was lost and why.
        """
        adopted: list[BackgroundRun] = []
        for record in in_flight:
            if record.terminal:
                with self._lock:
                    self._runs[record.run_id] = record
                    self._order.append(record.run_id)
                    self._trim_history_locked()
                continue
            lost = BackgroundRun(
                run_id=record.run_id,
                tool_name=record.tool_name,
                tool_run_id=record.tool_run_id,
                turn_id=record.turn_id,
                conversation_id=record.conversation_id,
                status=FAILED,
                reason=reason,
                stale_turn=True,
                started_at=record.started_at,
                finished_at=self._clock(),
            )
            with self._lock:
                self._runs[lost.run_id] = lost
                self._order.append(lost.run_id)
                self._trim_history_locked()
            self._publish_terminal(lost)
            if on_complete is not None:
                self._deliver(lost, on_complete)
            adopted.append(lost)
        return tuple(adopted)

    async def shutdown(
        self,
        *,
        reason: str = "runtime shutdown",
        timeout: float = 5.0,
    ) -> int:
        """Cancel every in-flight run with a surfaced reason; bounded drain."""
        self._stopping = True
        try:
            with self._lock:
                pending = [
                    (run_id, record)
                    for run_id, record in self._runs.items()
                    if not record.terminal
                ]
            cancelled = 0
            for run_id, record in pending:
                with self._lock:
                    settled = BackgroundRun(
                        run_id=record.run_id,
                        tool_name=record.tool_name,
                        tool_run_id=record.tool_run_id,
                        turn_id=record.turn_id,
                        conversation_id=record.conversation_id,
                        status=CANCELLED,
                        reason=reason,
                        stale_turn=True,
                        started_at=record.started_at,
                        finished_at=self._clock(),
                    )
                    self._runs[record.run_id] = settled
                    callback = self._callbacks.pop(record.run_id, None)
                    self._turn_watchers.pop(record.run_id, None)
                    task = self._tasks.get(run_id)
                if task is not None and not task.done():
                    task.cancel()
                self._publish_terminal(settled)
                if callback is not None:
                    self._deliver(settled, callback)
                cancelled += 1
            if pending:
                loop = asyncio.get_running_loop()
                deadline = loop.time() + timeout
                for run_id, _record in pending:
                    task = self._tasks.get(run_id)
                    if task is None or task.done():
                        continue
                    remaining = max(0.0, deadline - loop.time())
                    try:
                        await asyncio.wait_for(asyncio.shield(task), timeout=remaining)
                    except asyncio.CancelledError:
                        pass
                    except BaseException:
                        pass
            return cancelled
        finally:
            self._stopping = False
