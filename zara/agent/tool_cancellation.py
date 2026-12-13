"""Invocation-local cooperative cancellation for service-plugin tools."""

from __future__ import annotations

import asyncio
import logging
import threading
import time
from contextlib import contextmanager
from contextvars import ContextVar
from typing import Any, Optional

from langchain_core.runnables import RunnableConfig
from langchain_core.tools import BaseTool, StructuredTool
from pydantic import PrivateAttr

logger = logging.getLogger(__name__)

_CANCELLATION_METADATA_KEY = "zara_supports_cancellation"

_POST_CANCEL_JOIN_TIMEOUT_S = 2.0
_POST_CANCEL_JOIN_POLL_S = 0.05
_ACTIVE_CANCELLATION: ContextVar[Optional["ToolCancellation"]] = ContextVar(
    "zara_tool_cancellation",
    default=None,
)
_BOUND_CANCELLATION_SIGNAL: ContextVar[Optional["_CancellationSignal"]] = ContextVar(
    "zara_bound_tool_cancellation_signal",
    default=None,
)


class ToolCancellation:
    """Read-only cancellation state for one exact tool invocation."""

    __slots__ = ("__event", "__signal")

    def __init__(
        self,
        event: threading.Event,
        signal: Optional["_CancellationSignal"] = None,
    ) -> None:
        self.__event = event
        self.__signal = signal

    @property
    def cancelled(self) -> bool:
        cancelled = self.__event.is_set()
        if cancelled and self.__signal is not None:
            self.__signal.mark_observed()
        return cancelled

    def wait(self, timeout: Optional[float] = None) -> bool:
        observed = self.__event.wait(timeout=timeout)
        if observed and self.__signal is not None:
            self.__signal.mark_observed()
        return observed


class _CancellationSignal:
    __slots__ = ("_event", "view", "_observed")

    def __init__(self) -> None:
        self._event = threading.Event()
        self._observed = False
        self.view = ToolCancellation(self._event, self)

    def cancel(self) -> None:
        self._event.set()

    def mark_observed(self) -> None:
        self._observed = True

    @property
    def observed(self) -> bool:
        return self._observed


def _new_tool_cancellation_signal() -> _CancellationSignal:
    return _CancellationSignal()


@contextmanager
def _bind_tool_cancellation_signal(signal: _CancellationSignal):
    """Bind one Core-owned signal for the next cancellation wrapper invocation."""

    token = _BOUND_CANCELLATION_SIGNAL.set(signal)
    try:
        yield
    finally:
        _BOUND_CANCELLATION_SIGNAL.reset(token)


@contextmanager
def _claim_tool_cancellation_signal():
    """Consume a bound Core signal once, otherwise create an invocation-local one."""

    signal = _BOUND_CANCELLATION_SIGNAL.get()
    if signal is None:
        yield _CancellationSignal()
        return

    token = _BOUND_CANCELLATION_SIGNAL.set(None)
    try:
        yield signal
    finally:
        _BOUND_CANCELLATION_SIGNAL.reset(token)


def current_tool_cancellation() -> ToolCancellation:
    """Return the cancellation view for the current cancellable invocation."""

    cancellation = _ACTIVE_CANCELLATION.get()
    if cancellation is None:
        raise RuntimeError("no active cancellable tool invocation")
    return cancellation


def tool_supports_cancellation(tool: Any) -> bool:
    metadata = getattr(tool, "metadata", None) or {}
    marker = metadata.get(_CANCELLATION_METADATA_KEY, False)
    if not isinstance(marker, bool):
        raise ValueError("zara_supports_cancellation tool metadata must be true or false")
    return marker


def _has_native_async(tool: BaseTool) -> bool:
    if getattr(tool, "coroutine", None) is not None:
        return True
    if isinstance(tool, StructuredTool):
        return False
    return type(tool)._arun is not BaseTool._arun


def _invoke_sync(
    tool: BaseTool,
    tool_input: Any,
    config: Optional[RunnableConfig],
    cancellation: ToolCancellation,
    kwargs: dict[str, Any],
) -> Any:
    token = _ACTIVE_CANCELLATION.set(cancellation)
    try:
        return tool.invoke(tool_input, config=config, **kwargs)
    finally:
        _ACTIVE_CANCELLATION.reset(token)


async def _invoke_async(
    tool: BaseTool,
    tool_input: Any,
    config: Optional[RunnableConfig],
    cancellation: ToolCancellation,
    kwargs: dict[str, Any],
) -> Any:
    token = _ACTIVE_CANCELLATION.set(cancellation)
    try:
        return await tool.ainvoke(tool_input, config=config, **kwargs)
    finally:
        _ACTIVE_CANCELLATION.reset(token)


def _invoke_sync_tracked(
    tool: BaseTool,
    tool_input: Any,
    config: Optional[RunnableConfig],
    cancellation: ToolCancellation,
    kwargs: dict[str, Any],
    finished: threading.Event,
) -> Any:
    try:
        return _invoke_sync(tool, tool_input, config, cancellation, kwargs)
    finally:
        finished.set()


class CancellationTransportTool(BaseTool):
    """Core wrapper that owns cooperative cancellation at public invocation."""

    _inner: BaseTool = PrivateAttr()
    _model_schema: Any = PrivateAttr()

    def __init__(self, inner: BaseTool) -> None:
        if not tool_supports_cancellation(inner):
            raise ValueError("tool does not opt into cooperative cancellation")
        super().__init__(
            name=inner.name,
            description=inner.description,
            args_schema=inner.args_schema,
            return_direct=inner.return_direct,
            response_format=inner.response_format,
            metadata=inner.metadata,
            tags=inner.tags,
        )
        self._inner = inner
        self._model_schema = inner.tool_call_schema

    @property
    def tool_call_schema(self) -> Any:
        return self._model_schema

    def original_tool(self) -> BaseTool:
        return self._inner

    def invoke(
        self,
        input: Any,
        config: Optional[RunnableConfig] = None,
        **kwargs: Any,
    ) -> Any:
        with _claim_tool_cancellation_signal() as signal:
            return _invoke_sync(self._inner, input, config, signal.view, dict(kwargs))

    async def ainvoke(
        self,
        input: Any,
        config: Optional[RunnableConfig] = None,
        **kwargs: Any,
    ) -> Any:
        call_kwargs = dict(kwargs)
        with _claim_tool_cancellation_signal() as signal:
            finished: Optional[threading.Event] = None
            if _has_native_async(self._inner):
                execution = asyncio.create_task(
                    _invoke_async(self._inner, input, config, signal.view, call_kwargs)
                )
            else:
                finished = threading.Event()
                execution = asyncio.create_task(
                    asyncio.to_thread(
                        _invoke_sync_tracked,
                        self._inner,
                        input,
                        config,
                        signal.view,
                        call_kwargs,
                        finished,
                    )
                )

            try:
                return await asyncio.shield(execution)
            except asyncio.CancelledError:
                completed_before_cancel = execution.done() and not execution.cancelled()
                signal.cancel()
                execution.cancel()
                if not completed_before_cancel:
                    await self._observe_post_cancel_completion(
                        execution,
                        finished,
                        signal,
                    )
                raise

    async def _observe_post_cancel_completion(
        self,
        execution: "asyncio.Task[Any]",
        finished: Optional[threading.Event],
        signal: _CancellationSignal,
    ) -> None:
        started = time.monotonic()
        join_timeout = _POST_CANCEL_JOIN_TIMEOUT_S
        completed = False
        if finished is None:
            try:
                await asyncio.wait_for(
                    asyncio.shield(execution),
                    timeout=join_timeout,
                )
            except asyncio.TimeoutError:
                completed = False
            except asyncio.CancelledError:
                return
            else:
                completed = True
        else:
            try:
                await execution
            except asyncio.CancelledError:
                pass
            while True:
                if finished.is_set():
                    completed = True
                    break
                remaining = join_timeout - (time.monotonic() - started)
                if remaining <= 0:
                    completed = finished.is_set()
                    break
                await asyncio.sleep(min(_POST_CANCEL_JOIN_POLL_S, remaining))
        if not completed:
            logger.warning(
                "[ToolCancellation] abandoned after watchdog: tool=%s, timeout_ms=%d"
                " (side effects unverified)",
                self.name,
                int(join_timeout * 1000),
            )
            return
        if finished is not None and signal.observed:
            return
        waited_ms = int((time.monotonic() - started) * 1000)
        logger.warning(
            "[ToolCancellation] detached completion observed after cancellation:"
            " tool=%s, waited_ms=%d (work landed after cancel)",
            self.name,
            waited_ms,
        )

    def _run(self, *args: Any, **kwargs: Any) -> Any:
        raise RuntimeError("cancellation wrapper must execute through invoke()")


def bind_tool_cancellation_transport(tool: Any) -> Any:
    if not tool_supports_cancellation(tool):
        return tool
    if not isinstance(tool, BaseTool):
        raise ValueError("cancellable tools must be LangChain BaseTool instances")
    if isinstance(tool, CancellationTransportTool):
        return tool
    return CancellationTransportTool(tool)


def original_tool(tool: Any) -> Any:
    if isinstance(tool, CancellationTransportTool):
        return tool.original_tool()
    return tool


__all__ = [
    "ToolCancellation",
    "bind_tool_cancellation_transport",
    "current_tool_cancellation",
    "original_tool",
    "tool_supports_cancellation",
]
