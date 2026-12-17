from __future__ import annotations

import inspect
import copy
import json
import asyncio
import math
import os
import tempfile
import threading
import time
from contextlib import contextmanager
from contextvars import ContextVar, copy_context
from collections import deque
from pathlib import Path
import re
from dataclasses import dataclass, replace
from typing import Any, Callable, Iterable, Optional, Sequence

from langchain_core.messages import BaseMessage, HumanMessage, SystemMessage


_CONTEXT_BASE_ID = "context:base"
_CONTEXT_SUMMARY_ID = "context:summary"
_COMMIT_DEGRADE_REASON = "commit_degrade"
_GENERATED_PREFIXES = (
    _CONTEXT_BASE_ID,
    "context:transient:",
    "context:skills:",
)
_KIND_RE = re.compile(r"[^a-zA-Z0-9_-]+")
_PROVIDER_CONTEXT = ContextVar("zara_provider_context", default=None)

# Background-run notice delivery (#654): completed backgrounded tool runs and
# subagents are queued on the conversation's context owner and ride the next
# context build as bounded transient entries.
BACKGROUND_NOTICE_MAX_CHARS = 16_000
_MAX_PENDING_NOTICES = 8


@contextmanager
def provider_context_scope(manager, lease):
    token = _PROVIDER_CONTEXT.set((manager, lease))
    try:
        yield
    finally:
        _PROVIDER_CONTEXT.reset(token)


def check_provider_context(messages):
    active = _PROVIDER_CONTEXT.get()
    if active is not None:
        manager, lease = active
        manager._require_active(lease)
        manager.note_provider_activity(lease, messages)
        if manager._count(messages) > manager.effective_max_tokens:
            raise ContextBudgetError("provider context exceeds configured budget")
        if (not messages or not isinstance(messages[0], SystemMessage)
                or messages[0].id != _CONTEXT_BASE_ID
                or sum(message.id == _CONTEXT_BASE_ID for message in messages) != 1):
            raise ContextError("provider context requires one canonical leading base prompt")
        cleaned = manager._clean_history(messages)
        from langchain_core.messages import ToolMessage
        original_results = [message.tool_call_id for message in messages if isinstance(message, ToolMessage)]
        cleaned_results = [message.tool_call_id for message in cleaned if isinstance(message, ToolMessage)]
        if original_results != cleaned_results:
            raise ContextError("invalid tool-call/result ordering")


_LEG_TOOL_FLOOR = 40
_LEG_TOOL_FRESH_FLOOR = 4000
_LEG_TOOL_TRUNCATION_SUFFIX = "\n[truncated]"
_LEG_TOOL_CLIP_TIERS = (4000, 2000, 1000, 500, 250, 125, _LEG_TOOL_FLOOR)


def _clip_leg_tool_results(body, floor, overflow, suffix_length):
    from langchain_core.messages import ToolMessage

    clipped = list(body)
    for index, message in enumerate(clipped):
        if overflow <= 0:
            break
        if not isinstance(message, ToolMessage) or not isinstance(message.content, str):
            continue
        if len(message.content) <= floor:
            continue
        keep = max(floor, len(message.content) - overflow - suffix_length)
        overflow -= len(message.content) - keep
        truncated_kwargs = dict(message.additional_kwargs or {})
        truncated_kwargs["zara_truncated"] = {
            "shown": keep + suffix_length,
            "total": len(message.content),
        }
        clipped[index] = message.model_copy(
            update={
                "content": message.content[:keep] + _LEG_TOOL_TRUNCATION_SUFFIX,
                "additional_kwargs": truncated_kwargs,
            }
        )
    return clipped


def _clip_leg_tool_results_to_floor(body, floor, suffix_length):
    from langchain_core.messages import ToolMessage

    clipped = list(body)
    for index, message in enumerate(clipped):
        if not isinstance(message, ToolMessage) or not isinstance(message.content, str):
            continue
        if len(message.content) <= floor:
            continue
        truncated_kwargs = dict(message.additional_kwargs or {})
        truncated_kwargs["zara_truncated"] = {
            "shown": floor + suffix_length,
            "total": len(message.content),
        }
        clipped[index] = message.model_copy(
            update={
                "content": message.content[:floor] + _LEG_TOOL_TRUNCATION_SUFFIX,
                "additional_kwargs": truncated_kwargs,
            }
        )
    return clipped


def trim_provider_context(messages):
    """Build a leg-local message view under the provider budget.

    Tool legs append provider-visible messages after the turn was built to
    fit, so a follow-up leg can exceed the budget through no user fault.
    Instead of killing the turn, the agent trims its own view with the
    least destructive reduction that fits:

    1. drop oldest completed human-led turn groups wholesale (the trailing
       in-flight group survives whole so tool_call/result pairing stays
       valid);
    2. clip the surviving trailing group's tool outputs through descending
       keep-floor tiers (``_LEG_TOOL_CLIP_TIERS``, from the fresh floor
       down to the terminal floor). Every tier rebuilds from the pristine
       group so no result is ever double-clipped, first trying the minimal
       overflow-driven clip, then the whole group clipped to the tier
       floor; each clipped body is tried against the full lead and then
       the lead reduced to essentials (base prompt and summary survive).
       Every clipped result carries ``zara_truncated`` metadata (final
       content length shown, original length total) next to its visible
       ``[truncated]`` suffix;
    3. drop per-turn transient and skill context (base prompt and summary
       survive).

    Returns ``None`` when no reduction can fit — only when even the
    terminal floor cannot fit with the essential lead; the caller must
    then fail loudly. The returned view is never persisted: trimming
    shapes one LLM request, not the conversation history.
    """
    active = _PROVIDER_CONTEXT.get()
    if active is None or not messages:
        return None
    manager, _lease = active
    budget = int(manager.effective_max_tokens)
    if manager._count(messages) <= budget:
        return None

    split = len(messages)
    for index, message in enumerate(messages):
        if not isinstance(message, SystemMessage):
            split = index
            break
    lead = list(messages[:split])
    groups = _turn_groups(messages[split:])
    if not groups or not lead or getattr(lead[0], "id", None) != _CONTEXT_BASE_ID:
        return None

    def count(items):
        return manager._count(list(items))

    while len(groups) > 1 and count(lead + [m for group in groups for m in group]) > budget:
        groups = groups[1:]
    pristine_body = [message for group in groups for message in group]

    if count(lead + pristine_body) <= budget:
        return lead + pristine_body

    essential_ids = (_CONTEXT_BASE_ID, _CONTEXT_SUMMARY_ID)
    reduced_lead = [message for message in lead if getattr(message, "id", None) in essential_ids]
    suffix_length = len(_LEG_TOOL_TRUNCATION_SUFFIX)
    overflow = count(lead + pristine_body) - budget

    def try_fit(body):
        if count(lead + body) <= budget:
            return lead + body
        if len(reduced_lead) != len(lead) and count(reduced_lead + body) <= budget:
            return reduced_lead + body
        return None

    for floor in _LEG_TOOL_CLIP_TIERS:
        fitted = try_fit(_clip_leg_tool_results(pristine_body, floor, overflow, suffix_length))
        if fitted is not None:
            return fitted
        fitted = try_fit(_clip_leg_tool_results_to_floor(pristine_body, floor, suffix_length))
        if fitted is not None:
            return fitted
    return None


class ContextError(RuntimeError):
    pass


class ContextBudgetError(ContextError):
    pass


class StaleContextTurn(ContextError):
    pass


@dataclass(frozen=True)
class ContextConfig:
    strategy: str = "truncate"
    max_tokens: int = 32000
    preserve_recent_turns: int = 8
    summary_max_tokens: int = 2000
    skill_max_tokens: int = 6000

    def __post_init__(self) -> None:
        if self.strategy not in {"truncate", "compress"}:
            raise ValueError("context strategy must be 'truncate' or 'compress'")
        if isinstance(self.max_tokens, bool) or not isinstance(self.max_tokens, int):
            raise ValueError("context max_tokens must be an integer")
        if self.max_tokens < 1:
            raise ValueError("context max_tokens must be positive")
        if (
            isinstance(self.preserve_recent_turns, bool)
            or not isinstance(self.preserve_recent_turns, int)
            or self.preserve_recent_turns < 0
        ):
            raise ValueError("context preserve_recent_turns must be a non-negative integer")
        if (
            isinstance(self.summary_max_tokens, bool)
            or not isinstance(self.summary_max_tokens, int)
            or not 1 <= self.summary_max_tokens <= self.max_tokens
        ):
            raise ValueError("context summary_max_tokens must fit max_tokens")
        if (
            isinstance(self.skill_max_tokens, bool)
            or not isinstance(self.skill_max_tokens, int)
            or not 1 <= self.skill_max_tokens <= self.max_tokens
        ):
            raise ValueError("context skill_max_tokens must fit max_tokens")


@dataclass(frozen=True)
class ContextLease:
    turn_id: str
    generation: int


@dataclass(frozen=True)
class TransientContext:
    kind: str
    text: str


@dataclass(frozen=True)
class ContextAudit:
    token_count: int = 0
    removed_groups: tuple[tuple[str, ...], ...] = ()
    compressed_groups: tuple[tuple[str, ...], ...] = ()
    transient_kinds: tuple[str, ...] = ()
    skill_context_included: bool = False
    reason: str = "build"
    summary_revision: int = 0
    clipped_tool_results: tuple[str, ...] = ()


@dataclass(frozen=True)
class ContextBuild:
    messages: tuple[BaseMessage, ...]
    token_count: int
    audit: ContextAudit


@dataclass(frozen=True)
class CompactResult:
    changed: bool
    reason: str
    before_tokens: int
    after_tokens: int
    removed_groups: tuple[tuple[str, ...], ...] = ()
    summary_revision: int = 0


@dataclass(frozen=True)
class ContextUsage:
    used_tokens: int
    budget_tokens: int

    def __post_init__(self) -> None:
        for name in ("used_tokens", "budget_tokens"):
            value = getattr(self, name)
            if isinstance(value, bool) or not isinstance(value, int) or value < 0:
                raise ValueError(f"context usage {name} must be a non-negative integer")


_MAX_USAGE_CONVERSATION_ID_CHARS = 128


@dataclass(frozen=True)
class ContextUsageSnapshot:
    used_tokens: int
    budget_tokens: int
    auto_compact: bool
    auto_compact_threshold: float
    compaction_supported: bool
    active_conversation_id: str = ""

    def __post_init__(self) -> None:
        ContextUsage(self.used_tokens, self.budget_tokens)
        if type(self.auto_compact) is not bool or type(self.compaction_supported) is not bool:
            raise ValueError("context usage flags must be booleans")
        threshold = self.auto_compact_threshold
        if (
            isinstance(threshold, bool)
            or not isinstance(threshold, (int, float))
            or not math.isfinite(float(threshold))
            or not 0 <= float(threshold) <= 1
        ):
            raise ValueError("context usage threshold must be a fraction in [0, 1]")
        if not isinstance(self.active_conversation_id, str):
            raise ValueError("context usage conversation id must be a string")
        if len(self.active_conversation_id.encode("utf-8")) > _MAX_USAGE_CONVERSATION_ID_CHARS:
            raise ValueError("context usage conversation id exceeds the byte limit")


_COMPACTION_STORE_VERSION = 1
_COMPACTION_STORE_MAX_BYTES = 4096


def _validate_compaction_enabled(value) -> bool:
    if type(value) is not bool:
        raise ValueError("auto_compact must be true or false")
    return value


def _validate_compaction_threshold(value) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError("auto_compact_threshold must be a fraction in (0, 1]")
    threshold = float(value)
    if not math.isfinite(threshold) or not 0 < threshold <= 1:
        raise ValueError("auto_compact_threshold must be a fraction in (0, 1]")
    return threshold


class ContextCompactionPolicy:
    """Runtime-owned auto-compaction switch with bounded persistence.

    The operator-facing toggle (desktop right-click, Android long-press)
    mutates this policy through typed runtime commands. The switch survives
    restarts in a small versioned JSON store beside the other daemon-owned
    policy stores; a broken store falls back to the configured defaults and
    never blocks turns.
    """

    def __init__(
        self,
        *,
        enabled: bool = True,
        threshold: float = 0.5,
        store_path=None,
    ):
        self._enabled = _validate_compaction_enabled(enabled)
        self._threshold = _validate_compaction_threshold(threshold)
        self._store_path = Path(store_path) if store_path is not None else None
        self._lock = threading.Lock()
        self._load_store()

    @property
    def enabled(self) -> bool:
        return self._enabled

    @property
    def threshold(self) -> float:
        return self._threshold

    def set_enabled(self, value) -> bool:
        parsed = _validate_compaction_enabled(value)
        with self._lock:
            self._enabled = parsed
            self._save_store()
        return parsed

    def _load_store(self) -> None:
        if self._store_path is None:
            return
        try:
            raw = self._store_path.read_text(encoding="utf-8")
            if len(raw) > _COMPACTION_STORE_MAX_BYTES:
                raise ValueError("context compaction store exceeds size limit")
            document = json.loads(raw)
            if not isinstance(document, dict):
                raise ValueError("context compaction store is not an object")
            if int(document.get("version", 0)) != _COMPACTION_STORE_VERSION:
                raise ValueError("context compaction store version is unsupported")
            self._enabled = _validate_compaction_enabled(document.get("auto_compact", True))
        except (OSError, ValueError, TypeError, json.JSONDecodeError):
            self._enabled = _validate_compaction_enabled(True)

    def _save_store(self) -> None:
        if self._store_path is None:
            return
        payload = json.dumps(
            {
                "version": _COMPACTION_STORE_VERSION,
                "auto_compact": self._enabled,
            },
            sort_keys=True,
        )
        try:
            self._store_path.parent.mkdir(parents=True, exist_ok=True)
            descriptor, temporary = tempfile.mkstemp(
                prefix=".context-compaction-", dir=self._store_path.parent
            )
            try:
                with os.fdopen(descriptor, "w", encoding="utf-8") as handle:
                    handle.write(payload)
                    handle.flush()
                    os.fsync(handle.fileno())
                os.replace(temporary, self._store_path)
            except OSError:
                try:
                    os.unlink(temporary)
                except OSError:
                    pass
                raise
        except OSError:
            return


class SummaryWork:
    def __init__(self):
        self._lock = threading.Lock()
        self._task = None
        self._sync_pending = False
        self._sync_submitted = False
        self._abandoned = False

    def _busy(self):
        return self._sync_pending or (self._task is not None and not self._task.done())

    @property
    def state(self):
        with self._lock:
            return ("draining" if self._abandoned else "running") if self._busy() else "idle"

    def _call_sync(self, callback, messages, budget, deadline):
        try:
            with self._lock:
                abandoned = self._abandoned
            if abandoned or time.monotonic() >= deadline:
                raise TimeoutError("summary expired before invocation")
            return callback(messages, budget)
        finally:
            with self._lock:
                self._sync_pending = False
                if self._task is not None and self._task.done():
                    self._task = None

    def _completed(self, task):
        if not task.cancelled():
            task.exception()
        with self._lock:
            if self._task is task and task.cancelled():
                self._abandoned = True
                if not self._sync_submitted:
                    self._sync_pending = False
            if self._task is task and not self._sync_pending:
                self._task = None

    def _abandon(self, task, asynchronous):
        with self._lock:
            if self._task is not task:
                return
            already_abandoned = self._abandoned
            self._abandoned = True
        if asynchronous and not already_abandoned and not task.done():
            task.cancel()

    async def run(self, callback, messages, budget, timeout):
        asynchronous = inspect.iscoroutinefunction(callback)
        loop = asyncio.get_running_loop()
        deadline = time.monotonic() + timeout

        async def invoke():
            if asynchronous:
                return await callback(messages, budget)
            context = copy_context()
            try:
                with self._lock:
                    self._sync_submitted = True
                future = loop.run_in_executor(
                    None, context.run, self._call_sync, callback, messages, budget, deadline
                )
            except BaseException:
                with self._lock:
                    self._sync_pending = False
                raise
            # Host cancellation must not cancel an executor job before its
            # finally block can release the retained work slot.
            future.add_done_callback(lambda done: None if done.cancelled() else done.exception())
            result = await asyncio.shield(future)
            return await result if inspect.isawaitable(result) else result

        with self._lock:
            if self._busy():
                raise ContextError("summary backend is busy draining prior work")
            self._sync_pending = not asynchronous
            self._sync_submitted = False
            self._abandoned = False
            task = loop.create_task(invoke(), name="zara-context-summary")
            self._task = task
        task.add_done_callback(self._completed)
        try:
            done, _ = await asyncio.wait({task}, timeout=max(0, deadline - time.monotonic()))
            if task not in done or time.monotonic() >= deadline:
                self._abandon(task, asynchronous)
                raise TimeoutError("summary deadline exceeded")
            return task.result()
        except asyncio.CancelledError:
            self._abandon(task, asynchronous)
            raise


class ContextManager:
    def __init__(
        self,
        *,
        system_prompt: str | Callable[[], str],
        config: ContextConfig | None = None,
        token_counter: Callable[[Sequence[BaseMessage]], int] | None = None,
        summarizer: Callable[[Sequence[BaseMessage], int], Any] | None = None,
        summary_timeout: float = 60.0,
        summary_work: SummaryWork | None = None,
        model_limit: Callable[[], int | None] | None = None,
    ):
        if (isinstance(summary_timeout, bool) or not isinstance(summary_timeout, (int, float))
                or not math.isfinite(summary_timeout) or not 0 < summary_timeout <= 300):
            raise ValueError("summary timeout must be positive and bounded")
        self._system_prompt = system_prompt
        self.config = config or ContextConfig()
        self._token_counter = token_counter or _default_token_counter
        self._summarizer = summarizer
        self._summary_timeout = summary_timeout
        self._summary_work = summary_work if summary_work is not None else SummaryWork()
        self._model_limit = model_limit
        self._history: list[BaseMessage] = []
        self._generation = 0
        self._active_lease: ContextLease | None = None
        self._provider_record: tuple[ContextLease, list[BaseMessage]] | None = None
        self._audit = ContextAudit()
        self._revision = 0
        self._summary_revision = 0
        self._lease_validator = None
        self._built_lease = None
        self._background_notices: deque[str] = deque()
        self._notice_lock = threading.Lock()

    @property
    def history(self) -> tuple[BaseMessage, ...]:
        return tuple(copy.deepcopy(self._history))

    @property
    def effective_max_tokens(self) -> int:
        limit = self._model_limit() if self._model_limit is not None else None
        if _usable_limit(limit):
            return limit
        return self.config.max_tokens

    def context_usage(self) -> ContextUsage:
        """Count durable history tokens against the effective budget.

        This is the same number ``compact()`` reduces, so the meter and a
        compaction outcome always agree.
        """
        return ContextUsage(self._count(self._history), self.effective_max_tokens)

    @property
    def skill_max_tokens(self) -> int:
        return min(self.config.skill_max_tokens, self.effective_max_tokens)

    @property
    def summary_max_tokens(self) -> int:
        return min(self.config.summary_max_tokens, self.effective_max_tokens)

    @property
    def audit(self) -> ContextAudit:
        return self._audit

    @property
    def busy(self) -> bool:
        return self._active_lease is not None

    @property
    def active_turn_id(self) -> Optional[str]:
        """The turn id holding the active lease, or None when idle."""
        return self._active_lease.turn_id if self._active_lease is not None else None

    def enqueue_background_notice(self, text: str) -> bool:
        """Queue one bounded background-run result for the next context build.

        Completed backgrounded tool runs and subagents reach the agent through
        this queue even when their originating turn already ended. The queue is
        bounded with drop-oldest; the run registry on the background-run
        manager stays the complete record.
        """
        if not isinstance(text, str) or not text.strip():
            return False
        notice = text
        if len(notice) > BACKGROUND_NOTICE_MAX_CHARS:
            notice = notice[: BACKGROUND_NOTICE_MAX_CHARS - 3] + "..."
        with self._notice_lock:
            self._background_notices.append(notice)
            while len(self._background_notices) > _MAX_PENDING_NOTICES:
                self._background_notices.popleft()
        return True

    def pending_background_notices(self) -> tuple[str, ...]:
        with self._notice_lock:
            return tuple(self._background_notices)

    def _discard_background_notices(self, count: int) -> None:
        if count <= 0:
            return
        with self._notice_lock:
            for _ in range(min(count, len(self._background_notices))):
                self._background_notices.popleft()

    @property
    def summary_work_state(self) -> str:
        return self._summary_work.state

    def bind_summary_work(self, work: SummaryWork) -> None:
        if not isinstance(work, SummaryWork):
            raise TypeError("summary work must be a SummaryWork")
        if self._summary_work is not work and self._summary_work.state != "idle":
            raise ContextError("cannot replace busy summary work")
        self._summary_work = work

    def begin_turn(self, turn_id: str) -> ContextLease:
        if not isinstance(turn_id, str) or not turn_id:
            raise ValueError("turn_id must be a non-empty string")
        self._generation += 1
        lease = ContextLease(turn_id=turn_id, generation=self._generation)
        self._active_lease = lease
        self._provider_record = None
        self._built_lease = None
        return lease

    async def build_messages(
        self,
        lease: ContextLease,
        user_input: str,
        *,
        transients: Iterable[TransientContext] = (),
        skill_context: str | None = None,
        regenerate: bool = False,
    ) -> ContextBuild:
        self._require_active(lease)
        revision = self._revision
        staged = self._stage()
        if regenerate:
            staged._history = _drop_last_human_turn(staged._history)
        notices = self.pending_background_notices()
        if notices:
            transients = tuple(transients) + tuple(
                TransientContext("background", notice) for notice in notices
            )
        build = await staged._build_messages(
            lease, user_input, transients=transients, skill_context=skill_context,
        )
        self._require_revision(lease, revision)
        self._discard_background_notices(len(notices))
        self._audit = build.audit
        self._built_lease = lease
        return build

    def _stage(self):
        staged = copy.copy(self)
        staged._history = copy.deepcopy(self._history)
        staged._lease_validator = self._require_active
        return staged

    def _require_revision(self, lease, revision):
        self._require_active(lease)
        if self._revision != revision:
            raise StaleContextTurn("context changed during operation")

    async def compact(self, lease: ContextLease, *, reason: str = "manual") -> CompactResult:
        self._require_active(lease)
        if not isinstance(reason, str) or not reason.strip() or len(reason) > 64:
            raise ValueError("compaction reason must be bounded non-empty text")
        revision = self._revision
        staged = self._stage()
        before = self._count(self._history)
        summary, persistent = _split_summary(staged._history)
        groups = _turn_groups(persistent)
        count = max(0, len(groups) - self.config.preserve_recent_turns)
        removed = tuple(_group_identity(group) for group in groups[:count])
        if count:
            source = ([summary] if summary is not None else []) + [
                message for group in groups[:count] for message in group
            ]
            replacement = await staged._summarize_prefix(lease, source)
            tail = [message for group in groups[count:] for message in group]
            staged._history = [replacement, *tail]
            if staged._count(staged._history) > self.effective_max_tokens:
                raise ContextBudgetError("compacted history exceeds context budget")
        self._require_revision(lease, revision)
        after = staged._count(staged._history)
        if count:
            self._history = staged._history
            self._summary_revision += 1
            self._revision += 1
            self._audit = ContextAudit(token_count=after, compressed_groups=removed,
                                       reason=reason, summary_revision=self._summary_revision)
        self._active_lease = None
        return CompactResult(bool(count), reason, before, after, removed, self._summary_revision)

    def replace_history(self, messages: Sequence[BaseMessage]) -> None:
        self._history = self._clean_history(messages)
        self._active_lease = None
        self._provider_record = None
        self._generation += 1
        self._revision += 1

    @staticmethod
    def _clean_history(messages):
        from .graph import validate_and_clean_messages
        from langchain_core.messages import AIMessage, ToolMessage

        history = [
            message for message in copy.deepcopy(list(messages))
            if not _is_generated_transient(message)
            and (not isinstance(message, SystemMessage) or message.id == _CONTEXT_SUMMARY_ID)
        ]
        cleaned = validate_and_clean_messages(history)
        for index, message in enumerate(cleaned):
            if isinstance(message, AIMessage) and message.tool_calls:
                expected = [call["id"] for call in message.tool_calls]
                if len(expected) != len(set(expected)) or any(not value for value in expected):
                    raise ContextError("invalid tool-call identifiers")
                actual = []
                for result in cleaned[index + 1:]:
                    if not isinstance(result, ToolMessage):
                        break
                    actual.append(result.tool_call_id)
                if expected != actual:
                    raise ContextError("incomplete tool-call/result group")
        _split_summary(cleaned)
        return cleaned

    async def _build_messages(
        self,
        lease: ContextLease,
        user_input: str,
        *,
        transients: Iterable[TransientContext] = (),
        skill_context: str | None = None,
    ) -> ContextBuild:
        self._require_active(lease)
        transient_items = tuple(
            item for item in transients if isinstance(item.text, str) and item.text.strip()
        )
        if skill_context is not None and not skill_context.strip():
            skill_context = None
        if skill_context is not None and self._count([SystemMessage(content=skill_context)]) > self.skill_max_tokens:
            raise ContextBudgetError("selected skill context exceeds skill budget")

        removed: list[tuple[str, ...]] = []
        compressed: list[tuple[str, ...]] = []
        if self.config.strategy == "truncate":
            self._truncate_to_budget(
                lease,
                user_input,
                transient_items,
                skill_context,
                removed,
            )
        else:
            await self._compress_to_budget(
                lease,
                user_input,
                transient_items,
                skill_context,
                compressed,
            )

        self._require_active(lease)
        budget = self.effective_max_tokens
        messages, _ = self._clip_tool_overflow(
            self._assemble(lease, user_input, transient_items, skill_context), budget,
        )
        token_count = self._count(messages)
        if token_count > budget:
            raise ContextBudgetError(f"context uses {token_count} tokens above max {budget}")
        audit = ContextAudit(
            token_count=token_count,
            removed_groups=tuple(removed),
            compressed_groups=tuple(compressed),
            transient_kinds=tuple(item.kind for item in transient_items),
            skill_context_included=skill_context is not None,
            reason=self.config.strategy,
            summary_revision=self._summary_revision + bool(compressed),
        )
        self._audit = audit
        return ContextBuild(tuple(messages), token_count, audit)

    def commit_result(
        self,
        lease: ContextLease,
        result_messages: Sequence[BaseMessage],
    ) -> None:
        self._require_active(lease)
        history = self._clean_history(result_messages)
        bounded, clipped_results, removed_groups = self._bound_committed_history(history)
        if clipped_results or removed_groups:
            self._audit = replace(
                self._audit,
                token_count=self._count(bounded),
                clipped_tool_results=clipped_results,
                removed_groups=self._audit.removed_groups + tuple(removed_groups),
                reason=_COMMIT_DEGRADE_REASON,
            )
        old_summary, _ = _split_summary(self._history)
        new_summary, _ = _split_summary(bounded)
        compressed = self._built_lease == lease and bool(self._audit.compressed_groups)
        if new_summary is not None and (new_summary != old_summary or compressed):
            self._summary_revision += 1
        self._audit = replace(self._audit, summary_revision=self._summary_revision)
        self._history = bounded
        self._built_lease = None
        self._provider_record = None
        self._revision += 1
        self._active_lease = None

    def _bound_committed_history(
        self,
        history: list[BaseMessage],
    ) -> tuple[list[BaseMessage], tuple[str, ...], tuple[tuple[str, ...], ...]]:
        """Degrade an overlarge completed turn instead of discarding it.

        The commit bound is twice the effective input budget, but long
        tool-heavy turns keep every step's full-size output and can exceed
        even that. The least destructive reduction that fits wins: clip the
        oldest tool outputs first, then drop the oldest complete turn
        groups. The canonical summary and the turn's final assistant
        response always survive; only when even that minimal protected
        content cannot fit does the turn stay unrepresentable and the
        commit raise.
        """
        budget = 2 * self.effective_max_tokens
        if self._count(history) <= budget:
            return history, (), ()
        bounded, clipped_results = self._clip_tool_overflow(history, budget)
        removed: list[tuple[str, ...]] = []
        if self._count(bounded) > budget:
            summary, persistent = _split_summary(bounded)
            lead = [summary] if summary is not None else []
            groups = _turn_groups(persistent)
            body = [message for group in groups for message in group]
            while len(groups) > 1 and self._count(lead + body) > budget:
                removed.append(_group_identity(groups[0]))
                groups = groups[1:]
                body = [message for group in groups for message in group]
            if self._count(lead + body) > budget:
                if body:
                    removed.append(_group_identity(body))
                bounded = lead + self._protected_turn_tail(body)
                if self._count(bounded) > budget:
                    raise ContextBudgetError("completed turn exceeds active history limit")
            else:
                bounded = lead + body
        return bounded, clipped_results, tuple(removed)

    @staticmethod
    def _protected_turn_tail(body: list[BaseMessage]) -> list[BaseMessage]:
        from langchain_core.messages import AIMessage, ToolMessage

        for index in range(len(body) - 1, -1, -1):
            if isinstance(body[index], AIMessage):
                break
        else:
            return []
        tail = [body[index]]
        if getattr(tail[0], "tool_calls", None):
            for message in body[index + 1:]:
                if not isinstance(message, ToolMessage):
                    break
                tail.append(message)
        return tail

    def note_provider_activity(self, lease: ContextLease, messages: Sequence[BaseMessage]) -> None:
        if self._active_lease != lease:
            return
        self._provider_record = (lease, copy.deepcopy(list(messages)))

    def commit_failed_turn(self, lease: ContextLease) -> bool:
        record = self._provider_record
        if record is None or record[0] != lease:
            return False
        from langchain_core.messages import AIMessage

        snapshot = record[1]
        if not any(
            isinstance(message, AIMessage) and getattr(message, "tool_calls", None)
            for message in snapshot
        ):
            return False
        try:
            self.commit_result(lease, snapshot)
        except ContextError:
            return False
        return True

    def cancel_turn(self, turn_id: str) -> None:
        active = self._active_lease
        if active is not None and active.turn_id == turn_id:
            self._active_lease = None
            self._provider_record = None

    def clear(self) -> None:
        self._history.clear()
        self._active_lease = None
        self._provider_record = None
        self._generation += 1
        self._audit = ContextAudit()
        self._revision += 1
        self._discard_background_notices(len(self._background_notices))

    def _require_active(self, lease: ContextLease) -> None:
        if self._lease_validator is not None:
            self._lease_validator(lease)
        if self._active_lease != lease:
            raise StaleContextTurn(
                f"turn {lease.turn_id!r} generation {lease.generation} is stale"
            )

    def _assemble(
        self,
        lease: ContextLease,
        user_input: str,
        transients: Sequence[TransientContext],
        skill_context: str | None,
    ) -> list[BaseMessage]:
        summary, persistent = _split_summary(self._history)
        messages: list[BaseMessage] = [
            SystemMessage(content=self._render_system_prompt(), id=_CONTEXT_BASE_ID)
        ]
        if summary is not None:
            messages.append(summary)
        for index, item in enumerate(transients):
            kind = _normalize_kind(item.kind)
            messages.append(
                SystemMessage(
                    content=item.text,
                    id=f"context:transient:{kind}:{lease.generation}:{index}",
                )
            )
        if skill_context is not None:
            messages.append(
                SystemMessage(
                    content=skill_context,
                    id=f"context:skills:{lease.generation}",
                )
            )
        messages.extend(persistent)
        messages.append(
            HumanMessage(
                content=user_input,
                id=f"context:user:{lease.generation}",
            )
        )
        return messages

    def _render_system_prompt(self) -> str:
        value = self._system_prompt() if callable(self._system_prompt) else self._system_prompt
        if not isinstance(value, str) or not value:
            raise ContextError("canonical system prompt must be a non-empty string")
        return value

    def _truncate_to_budget(
        self,
        lease: ContextLease,
        user_input: str,
        transients: Sequence[TransientContext],
        skill_context: str | None,
        removed: list[tuple[str, ...]],
    ) -> None:
        budget = self.effective_max_tokens
        while self._count(self._assemble(lease, user_input, transients, skill_context)) > budget:
            summary, persistent = _split_summary(self._history)
            groups = _turn_groups(persistent)
            removable_count = max(0, len(groups) - self.config.preserve_recent_turns)
            if removable_count == 0:
                break
            group = groups[0]
            removed.append(_group_identity(group))
            remaining = [message for current in groups[1:] for message in current]
            self._history = ([summary] if summary is not None else []) + remaining

    def _clip_tool_overflow(
        self, messages: list[BaseMessage], budget: int,
    ) -> tuple[list[BaseMessage], tuple[str, ...]]:
        from langchain_core.messages import ToolMessage

        overflow = self._count(messages) - budget
        if overflow <= 0:
            return messages, ()
        clipped = list(messages)
        clipped_results: list[str] = []
        suffix_length = len(_LEG_TOOL_TRUNCATION_SUFFIX)
        demand = overflow
        while overflow > 0:
            reduced = False
            for index, message in enumerate(clipped):
                if overflow <= 0:
                    break
                if not isinstance(message, ToolMessage) or not isinstance(message.content, str):
                    continue
                if len(message.content) <= _LEG_TOOL_FLOOR + suffix_length:
                    continue
                keep = max(_LEG_TOOL_FLOOR, len(message.content) - demand - suffix_length)
                replacement = message.model_copy(
                    update={"content": message.content[:keep] + _LEG_TOOL_TRUNCATION_SUFFIX}
                )
                reduction = self._count([message]) - self._count([replacement])
                if reduction > 0:
                    overflow -= reduction
                    clipped[index] = replacement
                    clipped_results.append(message.tool_call_id)
                    reduced = True
            if not reduced:
                demand *= _BYTES_PER_TOKEN
                if demand > _CLIP_DEMAND_CEILING:
                    break
        return clipped, tuple(clipped_results)

    async def _compress_to_budget(
        self,
        lease: ContextLease,
        user_input: str,
        transients: Sequence[TransientContext],
        skill_context: str | None,
        compressed: list[tuple[str, ...]],
    ) -> None:
        if self._summarizer is None:
            if self._count(self._assemble(lease, user_input, transients, skill_context)) > self.effective_max_tokens:
                raise ContextBudgetError("compress strategy requires a summarizer when context exceeds budget")
            return

        while self._count(self._assemble(lease, user_input, transients, skill_context)) > self.effective_max_tokens:
            summary, persistent = _split_summary(self._history)
            groups = _turn_groups(persistent)
            removable_count = max(0, len(groups) - self.config.preserve_recent_turns)
            if removable_count == 0:
                raise ContextBudgetError("protected context cannot fit configured token budget")

            group = groups[0]
            source: list[BaseMessage] = []
            if summary is not None:
                source.append(summary)
            source.extend(group)
            summary_message = await self._summarize_prefix(lease, source)

            remaining = [message for current in groups[1:] for message in current]
            self._history = [summary_message, *remaining]
            compressed.append(_group_identity(source))

    async def _summarize_prefix(self, lease, source):
        if self._summarizer is None:
            raise ContextBudgetError("compression requires a summarizer")
        candidate = await self._summary_work.run(
            self._summarizer, tuple(source), self.summary_max_tokens, self._summary_timeout,
        )
        self._require_active(lease)
        if not isinstance(candidate, str) or not candidate.strip():
            raise ContextBudgetError("summarizer returned an empty context summary")
        message = SystemMessage(content=candidate.strip(), id=_CONTEXT_SUMMARY_ID)
        if self._count([message]) > self.summary_max_tokens:
            raise ContextBudgetError("summarizer exceeded context summary token budget")
        return message

    def _count(self, messages: Sequence[BaseMessage]) -> int:
        value = self._token_counter(messages)
        if isinstance(value, bool) or not isinstance(value, int) or value < 0:
            raise ContextError("token counter must return a non-negative integer")
        return value


def _usable_limit(value) -> bool:
    return not isinstance(value, bool) and isinstance(value, int) and value >= 1


def _split_summary(
    history: Sequence[BaseMessage],
) -> tuple[SystemMessage | None, list[BaseMessage]]:
    summary: SystemMessage | None = None
    persistent: list[BaseMessage] = []
    for message in history:
        if getattr(message, "id", None) == _CONTEXT_SUMMARY_ID:
            if summary is not None:
                raise ContextError("active history contains multiple context summaries")
            if not isinstance(message, SystemMessage):
                raise ContextError("context summary must be a system message")
            summary = message
        else:
            persistent.append(message)
    return summary, persistent


def _drop_last_human_turn(history: Sequence[BaseMessage]) -> list[BaseMessage]:
    """Drop the trailing turn: everything from the last HumanMessage onward.

    Regenerate replays reconstruct the conversation as it was before that user
    message, so the freshly appended replay input stays the only copy. The
    summary (a leading system message) is untouched.
    """
    last_human = None
    for index, message in enumerate(history):
        if isinstance(message, HumanMessage):
            last_human = index
    if last_human is None:
        return list(history)
    return list(history[:last_human])


def _turn_groups(messages: Sequence[BaseMessage]) -> list[list[BaseMessage]]:
    groups: list[list[BaseMessage]] = []
    current: list[BaseMessage] = []
    for message in messages:
        if isinstance(message, HumanMessage) and current:
            groups.append(current)
            current = []
        current.append(message)
    if current:
        groups.append(current)
    return groups


def _group_identity(messages: Sequence[BaseMessage]) -> tuple[str, ...]:
    return tuple(
        str(getattr(message, "id", None) or f"{type(message).__name__}:{index}")
        for index, message in enumerate(messages)
    )


def _is_generated_transient(message: BaseMessage) -> bool:
    message_id = str(getattr(message, "id", "") or "")
    return any(message_id == prefix or message_id.startswith(prefix) for prefix in _GENERATED_PREFIXES)


def _normalize_kind(kind: str) -> str:
    normalized = _KIND_RE.sub("-", str(kind)).strip("-").lower()
    return normalized or "runtime"


_BYTES_PER_TOKEN = 4
_MESSAGE_OVERHEAD_TOKENS = 64
_CLIP_DEMAND_CEILING = 1 << 20


def _default_token_counter(messages: Sequence[BaseMessage]) -> int:
    total = 0
    for message in messages:
        payload = message.model_dump(exclude={"response_metadata", "usage_metadata"})
        rendered = json.dumps(payload, ensure_ascii=False, default=str)
        total += _MESSAGE_OVERHEAD_TOKENS + math.ceil(len(rendered.encode("utf-8")) / _BYTES_PER_TOKEN)
    return total
