"""Transient provider error retry for model calls (issue #590).

Provider rate limits (429), server errors (5xx), and connection failures
are self-healing; a single sub-second SDK retry routinely lands inside the
same rate window and used to kill the whole turn. This module classifies
transient provider errors across provider SDKs (openai, anthropic, and the
httpx transport layer under ollama and OpenAI-compatible clients), honors
Retry-After when the provider sends it, and provides a bounded exponential
backoff retry with an injected sleep so tests are deterministic.
"""

from __future__ import annotations

import asyncio
import importlib
import math
from typing import Any, Awaitable, Callable, Optional

import httpx

RETRY_BASE_DELAY_SECONDS = 0.5
RETRY_MAX_DELAY_SECONDS = 8.0
MAX_RETRY_AFTER_SECONDS = 30.0
PROVIDER_RETRY_BUDGET_PER_TURN = 3
# #656: a provider stream that produces no chunks for this long is considered
# stalled. The stall is transient (one safe retry), and the watchdog window
# measures silence only — a turn receiving any chunk keeps resetting it, so a
# turn that is making progress is never killed.
PROVIDER_STALL_TIMEOUT_SECONDS = 90.0

RetrySleep = Callable[[float], Awaitable[None]]
RetryObserver = Callable[[int, float, str], None]


class ProviderStallError(Exception):
    """The provider stream produced no output within the stall watchdog window."""

    def __init__(self, message: str, *, stall_seconds: Optional[float] = None) -> None:
        super().__init__(message)
        self.stall_seconds = stall_seconds


def is_transient_provider_error(error: BaseException) -> bool:
    """Report whether the provider failure is worth retrying.

    Classification is structural so every provider stack works: an integer
    HTTP status of 429 or 5xx — read from the exception or its response,
    since SDKs differ on where it lives — is transient; connection-level
    failures (provider connection errors or httpx transport errors, which
    carry no HTTP status) are transient; a detected provider-stream stall is
    transient (#656: one safe retry, then fail loudly). Authentication,
    bad-request, and unknown exceptions are hard failures.
    """
    if isinstance(error, ProviderStallError):
        return True
    status = getattr(error, "status_code", None)
    if not isinstance(status, int):
        status = getattr(getattr(error, "response", None), "status_code", None)
    if isinstance(status, int):
        return status == 429 or 500 <= status <= 599
    return _is_provider_connection_error(error)


def _is_provider_connection_error(error: BaseException) -> bool:
    if isinstance(error, httpx.TransportError):
        return True
    for module_name in ("openai", "anthropic"):
        try:
            module = importlib.import_module(module_name)
        except ImportError:
            continue
        connection_error = getattr(module, "APIConnectionError", None)
        if connection_error is not None and isinstance(error, connection_error):
            return True
    return False


def retry_after_seconds(error: BaseException) -> Optional[float]:
    """Extract a clamped Retry-After delay in seconds, or None when absent.

    Non-numeric or missing headers return None so callers fall back to the
    exponential schedule; the cap keeps a hostile or generous provider from
    suspending a turn indefinitely.
    """
    response = getattr(error, "response", None)
    headers = getattr(response, "headers", None)
    raw = None
    if headers is not None:
        try:
            raw = headers.get("retry-after")
        except Exception:
            raw = None
    if not raw:
        return None
    try:
        delay = float(raw)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(delay):
        return None
    if delay < 0:
        return 0.0
    return min(delay, MAX_RETRY_AFTER_SECONDS)


def backoff_delay(retry_index: int) -> float:
    """Exponential backoff for a zero-based retry index, capped."""
    delay = RETRY_BASE_DELAY_SECONDS * (2 ** max(0, retry_index))
    return min(delay, RETRY_MAX_DELAY_SECONDS)


async def sleep(seconds: float) -> None:
    """Indirection over asyncio.sleep so tests can patch the clock."""
    await asyncio.sleep(seconds)


async def retry_provider_call(
    attempt: Callable[[], Awaitable[Any]],
    *,
    max_retries: int,
    sleep: RetrySleep = sleep,
    should_retry: Optional[Callable[[], bool]] = None,
    on_retry: Optional[RetryObserver] = None,
) -> Any:
    """Run one provider attempt, retrying transient failures within budget.

    ``attempt`` is an async zero-arg callable representing a single provider
    call. Retries happen only while the per-call budget (``max_retries``)
    lasts, the error is transient, and ``should_retry`` (when given) still
    allows it; anything else propagates immediately. ``on_retry`` receives
    the 1-based retry index, the chosen delay in milliseconds, and the error
    class name — structured values only, safe for latency metrics.
    """
    retry_index = 0
    while True:
        try:
            return await attempt()
        except asyncio.CancelledError:
            raise
        except Exception as error:
            exhausted = retry_index >= max_retries
            if (
                exhausted
                or not is_transient_provider_error(error)
                or (should_retry is not None and not should_retry())
            ):
                raise
            delay = retry_after_seconds(error)
            if delay is None:
                delay = backoff_delay(retry_index)
            if on_retry is not None:
                on_retry(retry_index + 1, delay * 1000.0, type(error).__name__)
            retry_index += 1
            await sleep(delay)
