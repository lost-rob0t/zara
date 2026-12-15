"""Transient provider retry contract (Forgejo #590).

A transient provider 429 used to kill the whole turn: the OpenAI client's
single sub-second retry landed inside the same rate window and the
exception propagated to RuntimeHost._run_turn, which emitted AgentFailed.
These tests pin the retry contract: bounded exponential backoff honoring
Retry-After, a per-turn retry budget, no retries for hard failures,
structured trace surfacing of retry attempts, and the streaming guard that
never replays already-published output.
"""

from __future__ import annotations

import httpx
import openai
import sys
import pytest
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage

from zara import provider_retry
from zara.agent import graph as agent_graph
from zara.agent import stream_events
from zara.latency import LatencyTrace
from zara.provider_retry import (
    MAX_RETRY_AFTER_SECONDS,
    PROVIDER_RETRY_BUDGET_PER_TURN,
    RETRY_BASE_DELAY_SECONDS,
    RETRY_MAX_DELAY_SECONDS,
    backoff_delay,
    is_transient_provider_error,
    retry_after_seconds,
    retry_provider_call,
)


def _request() -> httpx.Request:
    return httpx.Request("POST", "https://provider.unit/v1/chat/completions")


def _status_error(error_cls, status: int, retry_after: str | None = None):
    headers = {"retry-after": retry_after} if retry_after is not None else {}
    response = httpx.Response(status, headers=headers, request=_request())
    return error_cls(f"Error code: {status}", response=response, body=None)


class SleepRecorder:
    def __init__(self) -> None:
        self.delays: list[float] = []

    async def __call__(self, delay: float) -> None:
        self.delays.append(delay)


class RecordingAttempt:
    """Async callable replaying a script of outcomes (exception or value)."""

    def __init__(self, outcomes) -> None:
        self.outcomes = list(outcomes)
        self.calls = 0

    async def __call__(self):
        self.calls += 1
        outcome = self.outcomes.pop(0) if len(self.outcomes) > 1 else self.outcomes[0]
        if isinstance(outcome, BaseException):
            raise outcome
        return outcome


# ---------------------------------------------------------------------------
# Classification


def test_rate_limit_error_is_transient():
    assert is_transient_provider_error(_status_error(openai.RateLimitError, 429))


def test_server_errors_are_transient():
    for status in (500, 502, 503, 529):
        assert is_transient_provider_error(
            _status_error(openai.InternalServerError, status)
        ), status


def test_connection_errors_are_transient():
    assert is_transient_provider_error(openai.APIConnectionError(request=_request()))
    assert is_transient_provider_error(openai.APITimeoutError(request=_request()))


def test_hard_failures_are_not_transient():
    assert not is_transient_provider_error(
        _status_error(openai.AuthenticationError, 401)
    )
    assert not is_transient_provider_error(_status_error(openai.BadRequestError, 400))
    assert not is_transient_provider_error(RuntimeError("provider boom"))


def test_httpx_status_error_is_classified_by_response_status():
    error = httpx.HTTPStatusError(
        "Server error '500 Internal Server Error'",
        request=_request(),
        response=httpx.Response(500, request=_request()),
    )
    assert not hasattr(error, "status_code")
    assert is_transient_provider_error(error)


def test_httpx_client_error_is_not_transient():
    error = httpx.HTTPStatusError(
        "Client error '401 Unauthorized'",
        request=_request(),
        response=httpx.Response(401, request=_request()),
    )
    assert not is_transient_provider_error(error)


def test_httpx_transport_errors_are_transient():
    assert is_transient_provider_error(httpx.ConnectError("connection refused"))
    assert is_transient_provider_error(httpx.ReadTimeout("read timed out"))


def test_anthropic_connection_error_is_transient():
    import anthropic

    assert is_transient_provider_error(anthropic.APIConnectionError(request=_request()))


def test_classification_survives_missing_provider_sdks(monkeypatch):
    monkeypatch.setitem(sys.modules, "openai", None)
    monkeypatch.setitem(sys.modules, "anthropic", None)
    assert is_transient_provider_error(httpx.ConnectError("connection refused"))
    assert not is_transient_provider_error(RuntimeError("provider boom"))


# ---------------------------------------------------------------------------
# Retry-After parsing


def test_retry_after_seconds_parses_and_clamps():
    assert (
        retry_after_seconds(_status_error(openai.RateLimitError, 429, retry_after="2"))
        == 2.0
    )
    assert (
        retry_after_seconds(
            _status_error(openai.RateLimitError, 429, retry_after="120")
        )
        == MAX_RETRY_AFTER_SECONDS
    )
    assert (
        retry_after_seconds(_status_error(openai.RateLimitError, 429, retry_after="0"))
        == 0.0
    )
    assert (
        retry_after_seconds(
            _status_error(openai.RateLimitError, 429, retry_after="soon")
        )
        is None
    )
    assert retry_after_seconds(_status_error(openai.RateLimitError, 429)) is None
    assert retry_after_seconds(RuntimeError("boom")) is None


# ---------------------------------------------------------------------------
# Retry loop


@pytest.mark.asyncio
async def test_rate_limit_error_retried_with_exponential_backoff():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.RateLimitError, 429), "ok"]
    )
    retries: list[tuple[int, float, str]] = []
    result = await retry_provider_call(
        attempt,
        max_retries=3,
        sleep=sleep_recorder,
        on_retry=lambda index, delay_ms, kind: retries.append((index, delay_ms, kind)),
    )
    assert result == "ok"
    assert attempt.calls == 2
    assert sleep_recorder.delays == [RETRY_BASE_DELAY_SECONDS]
    assert retries == [(1, RETRY_BASE_DELAY_SECONDS * 1000.0, "RateLimitError")]


@pytest.mark.asyncio
async def test_retry_after_header_overrides_exponential_schedule():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.RateLimitError, 429, retry_after="3"), "ok"]
    )
    result = await retry_provider_call(attempt, max_retries=3, sleep=sleep_recorder)
    assert result == "ok"
    assert sleep_recorder.delays == [3.0]


@pytest.mark.asyncio
async def test_retry_after_header_is_capped():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.RateLimitError, 429, retry_after="120"), "ok"]
    )
    await retry_provider_call(attempt, max_retries=3, sleep=sleep_recorder)
    assert sleep_recorder.delays == [MAX_RETRY_AFTER_SECONDS]


@pytest.mark.asyncio
async def test_invalid_retry_after_falls_back_to_exponential_schedule():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.RateLimitError, 429, retry_after="soon"), "ok"]
    )
    await retry_provider_call(attempt, max_retries=3, sleep=sleep_recorder)
    assert sleep_recorder.delays == [RETRY_BASE_DELAY_SECONDS]


@pytest.mark.asyncio
async def test_budget_exhausted_raises_transient_error():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt([_status_error(openai.RateLimitError, 429)])
    with pytest.raises(openai.RateLimitError):
        await retry_provider_call(attempt, max_retries=2, sleep=sleep_recorder)
    assert attempt.calls == 3
    assert sleep_recorder.delays == [0.5, 1.0]


@pytest.mark.asyncio
async def test_backoff_schedule_is_exponential_and_capped():
    assert backoff_delay(0) == 0.5
    assert backoff_delay(1) == 1.0
    assert backoff_delay(2) == 2.0
    assert backoff_delay(3) == 4.0
    assert backoff_delay(4) == RETRY_MAX_DELAY_SECONDS
    assert backoff_delay(99) == RETRY_MAX_DELAY_SECONDS


@pytest.mark.asyncio
async def test_should_retry_predicate_blocks_retry():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.RateLimitError, 429), "ok"]
    )
    with pytest.raises(openai.RateLimitError):
        await retry_provider_call(
            attempt,
            max_retries=3,
            sleep=sleep_recorder,
            should_retry=lambda: False,
        )
    assert attempt.calls == 1
    assert sleep_recorder.delays == []


@pytest.mark.asyncio
async def test_non_transient_error_fails_immediately():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [_status_error(openai.AuthenticationError, 401), "ok"]
    )
    with pytest.raises(openai.AuthenticationError):
        await retry_provider_call(attempt, max_retries=3, sleep=sleep_recorder)
    assert attempt.calls == 1
    assert sleep_recorder.delays == []


@pytest.mark.asyncio
async def test_httpx_status_error_is_retried():
    sleep_recorder = SleepRecorder()
    attempt = RecordingAttempt(
        [
            httpx.HTTPStatusError(
                "Server error '503 Service Unavailable'",
                request=_request(),
                response=httpx.Response(503, request=_request()),
            ),
            "ok",
        ]
    )
    result = await retry_provider_call(attempt, max_retries=3, sleep=sleep_recorder)
    assert result == "ok"
    assert attempt.calls == 2
    assert sleep_recorder.delays == [RETRY_BASE_DELAY_SECONDS]


# ---------------------------------------------------------------------------
# agent_node integration (buffered path)


class FlakyBufferedLLM:
    """Buffered fake LLM whose ainvoke replays a script of outcomes."""

    def __init__(self, outcomes) -> None:
        self.outcomes = list(outcomes)
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def ainvoke(self, messages):
        self.calls += 1
        outcome = self.outcomes.pop(0) if len(self.outcomes) > 1 else self.outcomes[0]
        if isinstance(outcome, BaseException):
            raise outcome
        return outcome


class FakeRegistry:
    def to_langchain_tools(self):
        return []


class RecordingPublisher:
    def __init__(self) -> None:
        self.events: list = []

    def __call__(self, event) -> None:
        self.events.append(event)


def _turn_state(**extra):
    state = {
        "messages": [HumanMessage("hi")],
        "turn_id": "turn-retry-1",
        "conversation_id": "conversation-1",
        "step_count": 0,
        "provider_retries": 0,
    }
    state.update(extra)
    return state


@pytest.mark.asyncio
async def test_agent_node_retries_rate_limit_and_completes(monkeypatch):
    sleep_recorder = SleepRecorder()
    monkeypatch.setattr(provider_retry, "sleep", sleep_recorder)
    llm = FlakyBufferedLLM(
        [_status_error(openai.RateLimitError, 429), AIMessage("hello there")]
    )
    trace = LatencyTrace()
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, trace)

    result = await node(_turn_state(), None)

    assert llm.calls == 2
    assert result["messages"][-1].content == "hello there"
    assert result["provider_retries"] == 1
    assert sleep_recorder.delays == [RETRY_BASE_DELAY_SECONDS]
    assert [event.event for event in trace.events] == [
        "llm_request",
        "llm_retry",
        "llm_first_token",
        "llm_final_token",
    ]
    retry_event = trace.events[1]
    assert retry_event.metadata == {
        "provider": "FlakyBufferedLLM",
        "request_index": 0,
        "retry_index": 1,
        "delay_ms": RETRY_BASE_DELAY_SECONDS * 1000.0,
        "error_kind": "RateLimitError",
    }


@pytest.mark.asyncio
async def test_agent_node_per_turn_retry_budget_is_carried_in_state(monkeypatch):
    sleep_recorder = SleepRecorder()
    monkeypatch.setattr(provider_retry, "sleep", sleep_recorder)
    assert PROVIDER_RETRY_BUDGET_PER_TURN == 3
    llm = FlakyBufferedLLM(
        [
            _status_error(openai.RateLimitError, 429),
            _status_error(openai.RateLimitError, 429),
            AIMessage("leg one"),
            _status_error(openai.RateLimitError, 429),
            _status_error(openai.RateLimitError, 429),
        ]
    )
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, None)
    state = _turn_state()

    first = await node(state, None)
    assert first["provider_retries"] == 2
    assert llm.calls == 3

    state["provider_retries"] = first["provider_retries"]
    with pytest.raises(openai.RateLimitError):
        await node(state, None)
    assert llm.calls == 5
    assert sleep_recorder.delays == [0.5, 1.0, 0.5]


@pytest.mark.asyncio
async def test_agent_node_does_not_retry_hard_failures(monkeypatch):
    sleep_recorder = SleepRecorder()
    monkeypatch.setattr(provider_retry, "sleep", sleep_recorder)
    llm = FlakyBufferedLLM(
        [_status_error(openai.AuthenticationError, 401), AIMessage("never")]
    )
    node = agent_graph.create_agent_node(llm, FakeRegistry(), None, None)

    with pytest.raises(openai.AuthenticationError):
        await node(_turn_state(), None)

    assert llm.calls == 1
    assert sleep_recorder.delays == []


# ---------------------------------------------------------------------------
# agent_node integration (streaming path)


class FlakyStreamingLLM:
    """Streaming fake LLM whose astream replays a script of outcomes.

    Exception outcomes raise on first pull; list outcomes stream chunks;
    ``(chunks, error)`` outcomes publish chunks and then fail mid-stream.
    """

    def __init__(self, streams) -> None:
        self.streams = list(streams)
        self.calls = 0

    def bind_tools(self, tools):
        return self

    async def astream(self, messages):
        self.calls += 1
        outcome = self.streams.pop(0) if len(self.streams) > 1 else self.streams[0]
        if isinstance(outcome, tuple):
            pieces, error = outcome
            for piece in pieces:
                yield piece
            raise error
        if isinstance(outcome, BaseException):
            raise outcome
        for piece in outcome:
            yield piece


@pytest.mark.asyncio
async def test_streaming_rate_limit_before_output_is_retried(monkeypatch):
    monkeypatch.setattr(provider_retry, "sleep", SleepRecorder())
    publisher = RecordingPublisher()
    llm = FlakyStreamingLLM(
        [
            _status_error(openai.RateLimitError, 429),
            [AIMessageChunk(content="hello")],
        ]
    )
    node = agent_graph.create_agent_node(llm, FakeRegistry(), publisher, None)

    result = await node(_turn_state(), None)

    assert llm.calls == 2
    assert result["messages"][-1].content == "hello"
    deltas = [e for e in publisher.events if isinstance(e, stream_events.TextDelta)]
    assert [delta.text for delta in deltas] == ["hello"]


@pytest.mark.asyncio
async def test_streaming_attempt_that_already_published_is_not_retried(monkeypatch):
    sleep_recorder = SleepRecorder()
    monkeypatch.setattr(provider_retry, "sleep", sleep_recorder)
    publisher = RecordingPublisher()
    llm = FlakyStreamingLLM(
        [
            ([AIMessageChunk(content="par")], _status_error(openai.InternalServerError, 503)),
            [AIMessageChunk(content="world")],
        ]
    )
    node = agent_graph.create_agent_node(llm, FakeRegistry(), publisher, None)

    with pytest.raises(openai.InternalServerError):
        await node(_turn_state(), None)

    assert llm.calls == 1
    assert sleep_recorder.delays == []
    deltas = [e for e in publisher.events if isinstance(e, stream_events.TextDelta)]
    assert [delta.text for delta in deltas] == ["par"]
