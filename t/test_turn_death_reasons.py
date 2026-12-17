"""Surfaced mid-turn death reasons (#656).

Every path that can end a long turn silently must surface a specific reason
through the existing failure-reason vocabulary: stream stall, provider
disconnect, unhandled failures around the tool loop, step/budget exhaustion,
and internal cancellations. Transient stalls get one safe automatic retry
(extend the #590 precedent, one variable per retry, #554 discipline) and then
fail loudly. A turn that keeps making progress is never killed by the stall
watchdog.
"""

from __future__ import annotations

import asyncio
import threading
import time
from pathlib import Path

import httpx
import pytest
from langchain_core.messages import AIMessage, AIMessageChunk, HumanMessage, SystemMessage, ToolMessage
from langchain_core.tools import tool

from zara import provider_retry
from zara.agent import AgentManager
from zara.agent.graph import create_agent_node, run_conversation_loop
from zara.principals import PrincipalContext
from zara.provider_retry import ProviderStallError
from zara.runtime import events
from zara.runtime.backend import LangGraphRuntimeBackend, RuntimeBackend, RuntimeTurnResult
from zara.runtime.commands import CancelTurn, SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState, reason_text_for
from zara.runtime.bridge import EventEnvelope
from zara.protocol_runtime import RuntimeCodecError, runtime_event_to_message


# ---------------------------------------------------------------------------
# Shared doubles


def chunk(content="", tool_call_chunks=None):
    if tool_call_chunks is None:
        return AIMessageChunk(content=content)
    return AIMessageChunk(content=content, tool_call_chunks=tool_call_chunks)


def tool_call(name, call_id, index):
    return {"name": name, "args": "{}", "id": call_id, "index": index}


@tool("echo_tool")
def echo_tool() -> str:
    """Always succeeds without approval."""
    return "echo ok"


class EchoToolRegistry:
    def to_langchain_tools(self):
        return [echo_tool]

    def requires_approval(self, _name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return echo_tool if name == "echo_tool" else None


class AlwaysToolLLM:
    """Every response wants the same non-approval tool again."""

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        index = len([m for m in messages if isinstance(m, AIMessage)]) + 1
        return AIMessage(
            content="",
            tool_calls=[
                {"name": "echo_tool", "args": {}, "id": f"call-{index}", "type": "tool_call"}
            ],
        )


def budget_state(max_steps=2, turn_id="turn-death"):
    return {
        "messages": [
            SystemMessage(content="base", id="context:base"),
            HumanMessage(content="what is 21*2?"),
        ],
        "step_count": 0,
        "max_steps": max_steps,
        "turn_id": turn_id,
        "conversation_id": "conv-death",
    }


def drain_bus(subscription):
    bus_events = []
    while True:
        try:
            bus_events.append(subscription.get_nowait().event)
        except Exception:
            break
    return bus_events


# ---------------------------------------------------------------------------
# Death path: step/budget exhaustion surfaces a specific reason


@pytest.mark.asyncio
async def test_step_budget_exhaustion_surfaces_specific_degraded_reason():
    from zara.runtime import bridge as runtime_bridge

    subscription = runtime_bridge.subscribe()
    result = await run_conversation_loop(
        AlwaysToolLLM(), EchoToolRegistry(), budget_state()
    )

    assert result["response"]  # the graceful stuck-loop reply still exists
    degraded = [
        event for event in drain_bus(subscription)
        if isinstance(event, events.TurnDegraded)
    ]
    assert len(degraded) == 1
    assert "step budget" in degraded[0].reason
    assert degraded[0].turn_id == "turn-death"


@pytest.mark.asyncio
async def test_normal_completion_publishes_no_degraded_reason():
    from zara.runtime import bridge as runtime_bridge

    class ToolThenAnswerLLM(AlwaysToolLLM):
        async def ainvoke(self, messages):
            if any(isinstance(message, ToolMessage) for message in messages):
                return AIMessage(content="Here is what I found.")
            return await super().ainvoke(messages)

    subscription = runtime_bridge.subscribe()
    await run_conversation_loop(ToolThenAnswerLLM(), EchoToolRegistry(), budget_state())
    assert not any(
        isinstance(event, events.TurnDegraded) for event in drain_bus(subscription)
    )


# ---------------------------------------------------------------------------
# Death path: stream stall — one safe retry, then fail loudly


class StallThenRecoverLLM:
    """First stream hangs forever; the retry streams normally."""

    def __init__(self, stall_attempts=1):
        self.stall_attempts = stall_attempts
        self.attempts = 0

    def bind_tools(self, _tools):
        return self

    async def astream(self, messages):
        self.attempts += 1
        if self.attempts <= self.stall_attempts:
            await asyncio.sleep(30)
            yield chunk("")  # pragma: no cover - never reached
            return
        yield chunk("Recovered after retry. ")


class AlwaysStallLLM:
    def __init__(self):
        self.attempts = 0

    def bind_tools(self, _tools):
        return self

    async def astream(self, messages):
        self.attempts += 1
        await asyncio.sleep(30)
        yield chunk("")  # pragma: no cover - never reached


@pytest.mark.asyncio
async def test_stream_stall_recovers_after_one_safe_retry():
    from zara.agent.stream_events import Completed

    llm = StallThenRecoverLLM(stall_attempts=1)
    stream = []
    node = create_agent_node(
        llm,
        EchoToolRegistry(),
        stream_publisher=stream.append,
        stall_timeout=0.05,
    )

    async def fast_sleep(_seconds):
        await asyncio.sleep(0)

    original_sleep = provider_retry.sleep
    provider_retry.sleep = fast_sleep
    try:
        state = dict(budget_state(turn_id="turn-stall-retry"))
        result = await node(state, {})
    finally:
        provider_retry.sleep = original_sleep

    assert llm.attempts == 2, "exactly one safe automatic retry"
    assert "Recovered after retry." in result["messages"][0].content
    assert not any(
        type(event).__name__ == "Failed" for event in stream
    ), "recovery publishes no failure"


@pytest.mark.asyncio
async def test_stream_stall_fails_loudly_after_retry_exhaustion():
    from zara.agent.stream_events import Failed

    llm = AlwaysStallLLM()
    stream = []
    node = create_agent_node(
        llm,
        EchoToolRegistry(),
        stream_publisher=stream.append,
        stall_timeout=0.05,
    )

    async def fast_sleep(_seconds):
        await asyncio.sleep(0)

    original_sleep = provider_retry.sleep
    provider_retry.sleep = fast_sleep
    try:
        with pytest.raises(ProviderStallError) as excinfo:
            await node(dict(budget_state(turn_id="turn-stall-dead")), {})
    finally:
        provider_retry.sleep = original_sleep

    assert "stalled" in str(excinfo.value)
    assert llm.attempts >= 2, "the stall got its safe automatic retry"
    failures = [event for event in stream if isinstance(event, Failed)]
    assert len(failures) == 1
    assert failures[0].error_type == "ProviderStallError"


@pytest.mark.asyncio
async def test_turn_making_progress_is_not_killed_by_the_stall_watchdog():
    class SlowButAliveLLM:
        def __init__(self):
            self.attempts = 0

        def bind_tools(self, _tools):
            return self

        async def astream(self, messages):
            self.attempts += 1
            for index in range(4):
                await asyncio.sleep(0.03)
                yield chunk(f"word {index} ")

    llm = SlowButAliveLLM()
    stream = []
    node = create_agent_node(
        llm,
        EchoToolRegistry(),
        stream_publisher=stream.append,
        stall_timeout=0.2,
    )

    result = await node(dict(budget_state(turn_id="turn-alive")), {})
    assert llm.attempts == 1
    assert "word 3" in result["messages"][0].content


@pytest.mark.asyncio
async def test_stall_errors_are_classified_transient_for_the_retry_seam():
    error = ProviderStallError("provider stream stalled: no chunks for 90s")
    assert provider_retry.is_transient_provider_error(error) is True


@pytest.mark.asyncio
async def test_provider_disconnect_fails_loudly_after_bounded_retries():
    from zara.agent.stream_events import Failed

    class DisconnectLLM:
        def __init__(self):
            self.attempts = 0

        def bind_tools(self, _tools):
            return self

        async def astream(self, messages):
            self.attempts += 1
            raise httpx.ConnectError("connection reset by provider")
            yield chunk("")  # pragma: no cover - unreachable, keeps astream a generator

    llm = DisconnectLLM()
    stream = []
    node = create_agent_node(
        llm,
        EchoToolRegistry(),
        stream_publisher=stream.append,
        stall_timeout=0.05,
    )

    async def fast_sleep(_seconds):
        await asyncio.sleep(0)

    original_sleep = provider_retry.sleep
    provider_retry.sleep = fast_sleep
    try:
        with pytest.raises(httpx.ConnectError):
            await node(dict(budget_state(turn_id="turn-disconnect")), {})
    finally:
        provider_retry.sleep = original_sleep

    assert llm.attempts == provider_retry.PROVIDER_RETRY_BUDGET_PER_TURN + 1
    failures = [event for event in stream if isinstance(event, Failed)]
    assert len(failures) == 1
    assert failures[0].error_type == "ConnectError"


# ---------------------------------------------------------------------------
# Host-level guarantees: no silent turn death, reasoned cancellations


class MaxStepsConfig:
    config_dir = Path("/nonexistent-zara-death-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 2},
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {"required_tools": [], "timeout_seconds": 5.0, "max_pending": 4},
        }
        return sections.get(name, {})

    def get_module_search_paths(self):
        return []

    def get_tool_config(self):
        return {"file_tools": False}

    def get_experts_config(self):
        return {"enabled": False, "extra_roots": []}

    def get_agent_system_prompt(self):
        return "Test assistant."

    def get_tasks_config(self):
        return {"enabled": False}

    def get_subagents_config(self):
        return {"enabled": False}


class StubMemory:
    def retrieve(self, _query, k=5):
        return []

    def start_session(self):
        return "session"

    def add_message(self, session, role, text):
        pass

    def summarise_session(self, _session):
        pass


class EventRecorder:
    def __init__(self, fail_on=None):
        self.events: list[events.RuntimeEvent] = []
        self.output_ready = threading.Event()
        self._fail_on = fail_on

    def __call__(self, event: events.RuntimeEvent):
        if self._fail_on is not None and isinstance(event, self._fail_on):
            raise RuntimeError("subscriber exploded")
        self.events.append(event)
        if isinstance(event, events.OutputReady):
            self.output_ready.set()
        return None


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def build_host(backend, recorder):
    host = RuntimeHost(backend, publisher=recorder)
    return host


def wait_for_event(recorder, event_type, timeout=5.0):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        matches = [
            event for event in recorder.events if isinstance(event, event_type)
        ]
        if matches:
            return matches
        time.sleep(0.02)
    return []


class _BareManager:
    """Just enough manager for a stub backend's start() bookkeeping."""


class ImmediateBackend(RuntimeBackend):
    """A backend whose turns complete normally and immediately."""

    async def submit_turn(self, text, **kwargs):
        return RuntimeTurnResult(response="done")


@pytest.mark.asyncio
async def test_host_surfaces_specific_reason_when_turn_dies_unexpectedly():
    # The subscriber explodes on AgentStarted — a failure outside the turn's
    # inner submission try. The turn must still end with a specific surfaced
    # reason instead of dying silently.
    recorder = EventRecorder(fail_on=events.AgentStarted)
    host = build_host(ImmediateBackend, recorder)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello", conversation_id="conv-x")).result(timeout=5)
        failures = wait_for_event(recorder, events.AgentFailed)
        assert failures, "an unexpected turn death must publish AgentFailed"
        assert failures[0].turn_id == receipt.turn_id
        assert "subscriber exploded" in failures[0].reason
        completed = [
            event for event in recorder.events
            if isinstance(event, events.AgentCompleted)
        ]
        assert not completed, "a dead turn never reports success"
        ready = [
            event for event in recorder.events if isinstance(event, events.OutputReady)
        ]
        assert not ready
    finally:
        stop_host(host)


@pytest.mark.asyncio
async def test_host_reason_never_falls_back_to_generic_only():
    assert reason_text_for(RuntimeError("backend combustion")) == "backend combustion"
    assert reason_text_for(ValueError()) == "ValueError"
    assert reason_text_for(RuntimeError("   ")) == "RuntimeError"


@pytest.mark.asyncio
async def test_internal_cancellation_publishes_reasoned_turn_cancelled():
    release = threading.Event()
    started = threading.Event()

    class BlockingBackend(LangGraphRuntimeBackend):
        async def submit_turn(self, text, **kwargs):
            started.set()
            while not release.is_set():
                await asyncio.sleep(0.05)
            raise RuntimeError("should never finish")

    recorder = EventRecorder()
    host = build_host(lambda: BlockingBackend(lambda: _BareManager()), recorder)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello", conversation_id="conv-y")).result(timeout=5)
        assert started.wait(timeout=2)

        # Simulate an internal cancellation: nobody issued CancelTurn, yet the
        # turn task dies from cancellation (the #484 detached-work lesson).
        task = host._turn_tasks[receipt.turn_id]
        task.cancel()
        cancelled = wait_for_event(recorder, events.TurnCancelled)
        assert cancelled, "internal cancellation must be surfaced, not silent"
        reasons = " ".join(event.reason for event in cancelled)
        assert "internal cancellation" in reasons
        assert len(cancelled) == 1, "no duplicate cancellation events"
        deadline = time.monotonic() + 1.0
        while time.monotonic() < deadline:
            time.sleep(0.02)
        failures = [
            event for event in recorder.events if isinstance(event, events.AgentFailed)
        ]
        assert not failures
    finally:
        release.set()
        stop_host(host)


@pytest.mark.asyncio
async def test_commanded_cancel_keeps_single_turn_cancelled_event():
    release = threading.Event()
    started = threading.Event()

    class BlockingBackend(LangGraphRuntimeBackend):
        async def submit_turn(self, text, **kwargs):
            started.set()
            while not release.is_set():
                await asyncio.sleep(0.05)
            raise RuntimeError("should never finish")

    recorder = EventRecorder()
    host = build_host(lambda: BlockingBackend(lambda: _BareManager()), recorder)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello", conversation_id="conv-z")).result(timeout=5)
        assert started.wait(timeout=2)
        host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
        cancelled = wait_for_event(recorder, events.TurnCancelled)
        assert len(cancelled) == 1
        assert cancelled[0].reason == "cancel command"
        time.sleep(0.15)
        assert len(
            [event for event in recorder.events if isinstance(event, events.TurnCancelled)]
        ) == 1, "commanded cancellation must not also publish internal cancellation"
    finally:
        release.set()
        stop_host(host)


@pytest.mark.asyncio
async def test_transient_provider_death_degrades_with_specific_reason_event():
    class RateLimitedBackend(LangGraphRuntimeBackend):
        async def submit_turn(self, text, **kwargs):
            error = RuntimeError("429 rate limit")
            error.status_code = 429
            raise error

    recorder = EventRecorder()
    host = build_host(lambda: RateLimitedBackend(lambda: _BareManager()), recorder)
    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="hello", conversation_id="conv-429")).result(timeout=5)
        degraded = wait_for_event(recorder, events.TurnDegraded)
        assert degraded, "graceful degradation must carry a machine-readable reason"
        assert degraded[0].turn_id == receipt.turn_id
        assert degraded[0].reason.strip()
        responses = [
            event for event in recorder.events if isinstance(event, events.ResponseText)
        ]
        assert responses and "rate limit" in responses[0].text
        completed = [
            event for event in recorder.events if isinstance(event, events.AgentCompleted)
        ]
        assert completed and completed[0].success is True
    finally:
        stop_host(host)


@pytest.mark.asyncio
async def test_budget_exhausted_host_turn_stays_completes_and_surfaces_reason(monkeypatch):
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: AlwaysToolLLM(),
    )
    manager = AgentManager(
        config=MaxStepsConfig(),
        memory_manager=StubMemory(),
        principal=PrincipalContext("test:death", kind="test"),
    )
    manager.tool_registry.register_tool(echo_tool)
    recorder = EventRecorder()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
    )
    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="what is 21*2?", conversation_id="conversation-death")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=15), "no OutputReady"
        degraded = [
            event for event in recorder.events if isinstance(event, events.TurnDegraded)
        ]
        assert degraded and "step budget" in degraded[0].reason
        failures = [
            event for event in recorder.events if isinstance(event, events.AgentFailed)
        ]
        assert not failures
    finally:
        stop_host(host)


# ---------------------------------------------------------------------------
# Wire: degraded reason is additive, v3-gated (assistant.thought precedent)


def envelope_of(event):
    return EventEnvelope(sequence=3, occurred_at=0.0, event=event)


def test_turn_degraded_encodes_for_v3_peers():
    message = runtime_event_to_message(
        envelope_of(events.TurnDegraded(turn_id="t", reason="step budget exhausted", label="agent")),
        message_id="m1",
        timestamp_ns=0,
        negotiated_version=3,
    )
    assert message.type == "turn.degraded"
    assert message.body == {"reason": "step budget exhausted"}


def test_turn_degraded_is_v3_gated_like_assistant_thought():
    with pytest.raises(RuntimeCodecError):
        runtime_event_to_message(
            envelope_of(events.TurnDegraded(turn_id="t", reason="budget", label="agent")),
            message_id="m1",
            timestamp_ns=0,
            negotiated_version=2,
        )


def test_turn_degraded_type_is_registered_server_vocabulary():
    from zara.protocol import SERVER_MESSAGE_TYPES

    assert "turn.degraded" in SERVER_MESSAGE_TYPES


def test_turn_degraded_round_trips_the_protocol_codec():
    from zara.protocol import ProtocolMessage, decode_message, encode_message

    message = runtime_event_to_message(
        envelope_of(events.TurnDegraded(turn_id="turn-r", reason="rate limit hit", label="agent")),
        message_id="m9",
        timestamp_ns=1,
        negotiated_version=3,
    )
    frames = encode_message(message)
    decoded = decode_message(frames)
    assert decoded.message.type == "turn.degraded"
    assert decoded.message.body == {"reason": "rate limit hit"}
    assert decoded.message.turn_id == "turn-r"


# ---------------------------------------------------------------------------
# Death path: model failure with an empty message still surfaces a reason


class SilentFailure(Exception):
    """An exception whose str() is empty."""


class SilentBoomLLM:
    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        raise SilentFailure()


@pytest.mark.asyncio
async def test_model_failure_with_empty_message_surfaces_the_exception_type():
    from zara.runtime import bridge as runtime_bridge

    assert str(SilentFailure()) == "", "the double must fail silently"

    subscription = runtime_bridge.subscribe()
    node = create_agent_node(SilentBoomLLM(), EchoToolRegistry())
    state = dict(budget_state(turn_id="turn-silent-death"))

    with pytest.raises(SilentFailure):
        await node(state, {})

    failed = [
        event for event in drain_bus(subscription)
        if isinstance(event, events.AssistantFailed)
    ]
    assert len(failed) == 1
    assert failed[0].reason == "SilentFailure", (
        "an empty str(error) must not fall back to the generic failure text"
    )
