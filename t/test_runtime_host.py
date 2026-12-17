from __future__ import annotations

import asyncio
import logging
import pathlib
import threading
import time

import pytest
import httpx

from zara.runtime import bridge as runtime_bridge
from zara.runtime import events
from zara.runtime.backend import RuntimeBackend, RuntimeTurnResult, UnsupportedRuntimeCommand
from zara.runtime.commands import (
    CancelTurn,
    PrologQueryReceipt,
    RestartRuntime,
    RunPrologQuery,
    StartVoice,
    SubmitTurn,
)
from zara.runtime.host import (
    PROVIDER_RATE_LIMIT_MESSAGE,
    RuntimeHost,
    RuntimeHostState,
    RuntimeNotReady,
    _trace_reason_kind,
)


class ImmediateBackend(RuntimeBackend):
    def __init__(self, response: str = "done") -> None:
        self.response = response
        self.start_thread_id = None
        self.turn_thread_id = None
        self.stop_thread_id = None
        self.cancelled: list[str] = []
        self.committed: list[tuple[str | None, str, RuntimeTurnResult]] = []
        self.prolog_queries: list[tuple[str, int]] = []

    async def start(self) -> None:
        self.start_thread_id = threading.get_ident()

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
    latency_trace=None,
    regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        self.turn_thread_id = threading.get_ident()
        return RuntimeTurnResult(response=f"{self.response}:{text}")

    def commit_turn_result(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id=None,
    ) -> None:
        self.committed.append((conversation_id, turn_id, result))

    async def cancel_turn(self, turn_id: str) -> None:
        self.cancelled.append(turn_id)

    async def query_prolog(self, goal: str, max_solutions: int):
        self.prolog_queries.append((goal, max_solutions))
        return ({"X": "alpha"}, {"X": "beta"})

    async def stop(self) -> None:
        self.stop_thread_id = threading.get_ident()


class SwallowCancellationBackend(RuntimeBackend):
    """Deliberately returns a stale answer after asyncio cancellation."""

    def __init__(self) -> None:
        self.entered = threading.Event()
        self.cancel_hook = threading.Event()

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
    latency_trace=None,
    regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        self.entered.set()
        try:
            await asyncio.Event().wait()
        except asyncio.CancelledError:
            return RuntimeTurnResult(response="STALE RESULT")

    async def cancel_turn(self, turn_id: str) -> None:
        self.cancel_hook.set()


class FailingStartBackend(RuntimeBackend):
    async def start(self) -> None:
        raise RuntimeError("startup boom")


class FailingSubmitBackend(ImmediateBackend):
    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
        latency_trace=None,
        regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        raise RuntimeError("provider context exceeds configured budget")


class RecordingPublisher:
    def __init__(self) -> None:
        self.bus = runtime_bridge.RuntimeEventBus()
        self.events: list[events.RuntimeEvent] = []
        self.output_ready = threading.Event()

    def __call__(self, event: events.RuntimeEvent):
        self.events.append(event)
        if isinstance(event, events.OutputReady):
            self.output_ready.set()
        return self.bus.publish(event)


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        try:
            host.shutdown("test cleanup").result(timeout=5)
        except Exception:
            pass
    host.join(timeout=5)


def test_runtime_host_executes_backend_off_caller_thread():
    main_thread_id = threading.get_ident()
    backend = ImmediateBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)

        assert receipt.turn_id is not None
        assert publisher.output_ready.wait(timeout=5)
        assert host.thread_id is not None
        assert host.thread_id != main_thread_id
        assert backend.start_thread_id == host.thread_id
        assert backend.turn_thread_id == host.thread_id

        correlated = [
            event
            for event in publisher.events
            if event.turn_id == receipt.turn_id
        ]
        assert [type(event) for event in correlated] == [
            events.TurnStarted,
            events.AgentStarted,
            events.ResponseText,
            events.AgentCompleted,
            events.OutputReady,
        ]
        assert all(event.conversation_id == "conversation-1" for event in correlated)
        assert isinstance(correlated[2], events.ResponseText)
        assert correlated[2].text == "done:hello"
        assert len(backend.committed) == 1
        committed_conversation, committed_turn, committed_result = backend.committed[0]
        assert committed_conversation == "conversation-1"
        assert committed_turn == receipt.turn_id
        assert committed_result.response == "done:hello"
    finally:
        stop_host(host)


def test_runtime_host_runs_bounded_prolog_query_on_runtime_thread():
    main_thread_id = threading.get_ident()
    backend = ImmediateBackend()
    host = RuntimeHost(lambda: backend)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            RunPrologQuery(goal="member(X, [alpha,beta])", max_solutions=2)
        ).result(timeout=5)

        assert isinstance(receipt, PrologQueryReceipt)
        assert receipt.solutions == ({"X": "alpha"}, {"X": "beta"})
        assert backend.prolog_queries == [("member(X, [alpha,beta])", 2)]
        assert host.thread_id != main_thread_id
    finally:
        stop_host(host)

    assert backend.stop_thread_id is not None
    assert backend.stop_thread_id != main_thread_id


def test_cancel_turn_is_idempotent_for_canonical_turn():
    backend = SwallowCancellationBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="slow")).result(timeout=5)
        assert receipt.turn_id is not None
        assert backend.entered.wait(timeout=5)

        first = host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
        second = host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)

        assert first.detail == "turn cancelled"
        assert second.detail == "turn already cancelled"
        assert backend.cancel_hook.wait(timeout=5)
        cancelled = [
            event
            for event in publisher.events
            if isinstance(event, events.TurnCancelled)
            and event.turn_id == receipt.turn_id
        ]
        assert len(cancelled) == 1
    finally:
        stop_host(host)


class ProviderErrorBackend(ImmediateBackend):
    """submit_turn raises a scripted provider exception for every turn."""

    def __init__(self, error: Exception) -> None:
        super().__init__()
        self.error = error

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
        latency_trace=None,
        regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        raise self.error


def _provider_status_error(status: int, retry_after: str | None = None) -> Exception:
    import openai

    request = httpx.Request("POST", "https://provider.unit/v1/chat/completions")
    headers = {"retry-after": retry_after} if retry_after is not None else {}
    response = httpx.Response(status, headers=headers, request=request)
    error_cls = {
        401: openai.AuthenticationError,
        429: openai.RateLimitError,
    }[status]
    return error_cls(f"Error code: {status}", response=response, body=None)


class HugeSecretErrorBackend(ImmediateBackend):
    """submit_turn raises a huge multi-line error carrying a fake secret."""

    ERROR_TEXT = (
        "provider rejected the request\n"
        "api_key=sk-zaratest-0001-secretvalue plus a bare "
        "sk-zaratest-0002-tokensecret\n"
        + ("x" * 500)
    )

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
        latency_trace=None,
        regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        raise RuntimeError(self.ERROR_TEXT)


class CommitFailureBackend(ImmediateBackend):
    """submit_turn succeeds; commit_turn_result explodes with a secret."""

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id=None,
        context_ids=(),
        latency_trace=None,
        regenerate_of_turn=None,
    ) -> RuntimeTurnResult:
        return RuntimeTurnResult(response="ok")

    def commit_turn_result(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id=None,
    ) -> None:
        raise RuntimeError(
            "commit rejected token=sk-zaratest-0003-leaky\n" + ("z" * 600)
        )


def _bounded_redacted_reason(reason: str) -> None:
    assert len(reason) <= 400
    assert "\n" not in reason
    assert "sk-zaratest" not in reason
    assert "<redacted>" in reason


def test_non_transient_failure_reason_is_bounded_and_redacted():
    backend = HugeSecretErrorBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline and not any(
            isinstance(event, events.AgentFailed) for event in publisher.events
        ):
            time.sleep(0.01)

        failures = [
            event
            for event in publisher.events
            if isinstance(event, events.AgentFailed)
            and event.turn_id == receipt.turn_id
        ]
        assert len(failures) == 1
        _bounded_redacted_reason(failures[0].reason)
        assert backend.committed == []
    finally:
        stop_host(host)


def test_commit_failure_reason_is_bounded_and_redacted():
    backend = CommitFailureBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline and not any(
            isinstance(event, events.AgentFailed) for event in publisher.events
        ):
            time.sleep(0.01)

        failures = [
            event
            for event in publisher.events
            if isinstance(event, events.AgentFailed)
            and event.turn_id == receipt.turn_id
        ]
        assert len(failures) == 1
        assert failures[0].reason.startswith("turn result commit failed:")
        _bounded_redacted_reason(failures[0].reason)
    finally:
        stop_host(host)


def test_transient_rate_limit_exhausted_degrades_gracefully():
    backend = ProviderErrorBackend(_provider_status_error(429, retry_after="60"))
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        assert publisher.output_ready.wait(timeout=5)

        correlated = [
            event for event in publisher.events if event.turn_id == receipt.turn_id
        ]
        # #656/#590: exhausted transient retries degrade the turn — a specific
        # reason is surfaced at the death point, then the graceful provider
        # message is still presented and the turn completes for the client.
        assert [type(event) for event in correlated] == [
            events.TurnStarted,
            events.AgentStarted,
            events.TurnDegraded,
            events.ResponseText,
            events.AgentCompleted,
            events.OutputReady,
        ]
        degraded = correlated[2]
        assert degraded.reason == _trace_reason_kind(PROVIDER_RATE_LIMIT_MESSAGE), (
            "the degraded turn surfaces the specific rate-limit reason"
        )
        assert isinstance(correlated[3], events.ResponseText)
        message = correlated[3].text.lower()
        assert "rate limit" in message
        assert "try again" in message
        assert not any(isinstance(event, events.AgentFailed) for event in correlated)
        assert correlated[4].success is True
        # The degraded turn is presented but not committed as history.
        assert backend.committed == []
    finally:
        stop_host(host)


def test_non_transient_provider_error_still_fails_the_turn():
    backend = ProviderErrorBackend(_provider_status_error(401))
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="hello", conversation_id="conversation-1")
        ).result(timeout=5)
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline and not any(
            isinstance(event, events.AgentFailed) for event in publisher.events
        ):
            time.sleep(0.01)

        correlated = [
            event for event in publisher.events if event.turn_id == receipt.turn_id
        ]
        failures = [
            event for event in correlated if isinstance(event, events.AgentFailed)
        ]
        assert len(failures) == 1
        assert failures[0].reason == "Error code: 401"
        assert not any(isinstance(event, events.ResponseText) for event in correlated)
        assert not any(
            isinstance(event, events.AgentCompleted) for event in correlated
        )
        assert backend.committed == []
    finally:
        stop_host(host)


def test_failed_submit_turn_publishes_reason_and_logs_traceback(caplog):
    backend = FailingSubmitBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        with caplog.at_level(logging.ERROR, logger="zara.runtime.host"):
            receipt = host.submit(
                SubmitTurn(text="hello", conversation_id="conversation-1")
            ).result(timeout=5)
            deadline = time.monotonic() + 5
            while time.monotonic() < deadline and not any(
                isinstance(event, events.AgentFailed) for event in publisher.events
            ):
                time.sleep(0.01)

        failures = [
            event for event in publisher.events if isinstance(event, events.AgentFailed)
        ]
        assert len(failures) == 1
        assert failures[0].turn_id == receipt.turn_id
        assert failures[0].reason == "provider context exceeds configured budget"
        assert failures[0].conversation_id == "conversation-1"
        # The server-side log carries the real cause with its traceback:
        # wire clients only ever see the generic failure because backend
        # secrets stay server-side.
        error_records = [
            record for record in caplog.records if record.levelno >= logging.ERROR
        ]
        assert any(
            "provider context exceeds configured budget" in record.getMessage()
            and record.exc_info
            for record in error_records
        )
        assert backend.committed == []
    finally:
        stop_host(host)


def test_cancelled_turn_suppresses_backend_that_returns_stale_result():
    backend = SwallowCancellationBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="slow")).result(timeout=5)
        assert receipt.turn_id is not None
        assert backend.entered.wait(timeout=5)
        host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)

        deadline = time.monotonic() + 2.0
        while time.monotonic() < deadline:
            stale = [
                event
                for event in publisher.events
                if event.turn_id == receipt.turn_id
                and isinstance(event, (events.ResponseText, events.OutputReady))
            ]
            if stale:
                break
            time.sleep(0.01)

        stale = [
            event
            for event in publisher.events
            if event.turn_id == receipt.turn_id
            and isinstance(event, (events.ResponseText, events.OutputReady))
        ]
        assert stale == []
        assert getattr(backend, "committed", []) == []
    finally:
        stop_host(host)


def test_startup_failure_stays_alive_for_explicit_restart():
    created: list[RuntimeBackend] = []

    def factory() -> RuntimeBackend:
        backend: RuntimeBackend
        if not created:
            backend = FailingStartBackend()
        else:
            backend = ImmediateBackend("recovered")
        created.append(backend)
        return backend

    publisher = RecordingPublisher()
    host = RuntimeHost(factory, publisher=publisher)

    try:
        with pytest.raises(RuntimeError, match="startup boom"):
            host.start().result(timeout=5)

        assert host.state is RuntimeHostState.DEGRADED
        assert host.is_alive is True
        assert any(
            isinstance(event, events.RuntimeError)
            and event.fatal is False
            and "startup boom" in event.reason
            for event in publisher.events
        )

        restarted = host.submit(RestartRuntime()).result(timeout=5)
        assert restarted.detail == "runtime restarted"
        assert host.state is RuntimeHostState.RUNNING

        publisher.output_ready.clear()
        receipt = host.submit(SubmitTurn(text="again")).result(timeout=5)
        assert receipt.turn_id is not None
        assert publisher.output_ready.wait(timeout=5)
    finally:
        stop_host(host)


def test_unsupported_optional_command_does_not_kill_host():
    backend = ImmediateBackend()
    host = RuntimeHost(lambda: backend, publisher=RecordingPublisher())

    try:
        host.start().result(timeout=5)
        with pytest.raises(UnsupportedRuntimeCommand):
            host.submit(StartVoice()).result(timeout=5)
        assert host.state is RuntimeHostState.RUNNING
        assert host.is_alive is True
    finally:
        stop_host(host)


def test_submit_before_start_fails_without_blocking():
    host = RuntimeHost(lambda: ImmediateBackend(), publisher=RecordingPublisher())
    future = host.submit(SubmitTurn(text="too early"))

    with pytest.raises(RuntimeNotReady):
        future.result(timeout=1)

    assert host.state is RuntimeHostState.NEW


def test_shutdown_stops_backend_coordinator_and_worker():
    backend = ImmediateBackend()
    publisher = RecordingPublisher()
    host = RuntimeHost(lambda: backend, publisher=publisher)

    host.start().result(timeout=5)
    receipt = host.shutdown("done").result(timeout=5)
    host.join(timeout=5)

    assert receipt.detail == "runtime stopped"
    assert host.state is RuntimeHostState.STOPPED
    assert host.is_alive is False
    assert backend.stop_thread_id is not None
    assert any(
        isinstance(event, events.RuntimeStopped) and event.reason == "done"
        for event in publisher.events
    )


def test_runtime_package_remains_qt_free():
    runtime_root = pathlib.Path(__file__).parents[1] / "zara" / "runtime"
    source = "\n".join(
        path.read_text(encoding="utf-8")
        for path in runtime_root.glob("*.py")
    )

    assert "PySide6" not in source
    assert "PyQt" not in source


def test_runtime_host_serves_chat_list_from_live_conversation_persistence(tmp_path):
    from zara.chat_records import ChatRecordStore
    from zara.database import DatabaseManager
    from zara.desktop.conversation.service import ConversationService
    from zara.desktop.conversation.store import ConversationStore
    from zara.runtime.commands import ChatListReceipt, ListPeerChats, ReadPeerChat

    database = tmp_path / "conversations.db"
    seam = ChatRecordStore(tmp_path / "seam")
    store = ConversationStore(DatabaseManager(database))
    store.bind_chat_records(seam)
    service = ConversationService(store)
    state = service.create_conversation("Host visible chat")
    service.add_user_message(state.conversation.id, "visible text", request_id="r1")

    host = RuntimeHost(
        lambda: ImmediateBackend(), chat_records=seam, conversations=store
    )
    try:
        host.start().result(timeout=5)
        listing = host.submit(ListPeerChats(request_id="chat-list")).result(timeout=5)
        assert isinstance(listing, ChatListReceipt)
        assert [chat.title for chat in listing.chats] == ["Host visible chat"]

        reading = host.submit(
            ReadPeerChat(request_id="chat-read", conversation_id=state.conversation.id)
        ).result(timeout=5)
        assert [message.text for message in reading.record.messages] == ["visible text"]
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
            host.shutdown("test cleanup").result(timeout=5)
        host.join(timeout=5)


def test_runtime_host_chat_list_degrades_when_conversation_persistence_fails(tmp_path):
    from zara.chat_records import ChatMessage, ChatRecord, ChatRecordStore

    seam = ChatRecordStore(tmp_path / "seam")
    seam.save(
        ChatRecord(
            conversation_id="conv-1",
            title="Seam only chat",
            principal_id="user:alice",
            device_id="phone",
            started_at="2026-12-12T09:00:00+00:00",
            updated_at="2026-12-12T10:00:00+00:00",
            messages=(
                ChatMessage(role="user", text="seam text", timestamp="2026-12-12T09:00:00+00:00"),
            ),
        )
    )

    class ExplodingConversations:
        def list_conversations(self, query="", *, limit=100):
            raise RuntimeError("conversation store unavailable")

    host = RuntimeHost(
        lambda: ImmediateBackend(),
        chat_records=seam,
        conversations=ExplodingConversations(),
    )
    try:
        host.start().result(timeout=5)
        from zara.runtime.commands import ListPeerChats

        listing = host.submit(ListPeerChats(request_id="degraded-list")).result(timeout=5)
        assert [chat.title for chat in listing.chats] == ["Seam only chat"]
        assert listing.truncated is False
    finally:
        if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
            host.shutdown("test cleanup").result(timeout=5)
        host.join(timeout=5)


def test_task_store_initialization_keeps_runtime_loop_dispatchable(monkeypatch):
    """The runtime loop must stay dispatchable while the task store initializes.

    The packaged-server CI hang (rc=-9 after a 300s kill): TaskStore's
    synchronous sqlite schema init ran inline in the host loop, so a
    ShutdownRuntime dispatched during it queued behind the block and the loop
    thread hung past the server's shutdown deadline. The store construction
    runs off-loop (asyncio.to_thread), keeping the loop dispatchable at all
    times so shutdown is processed immediately.
    """
    from types import SimpleNamespace

    tasks_config = {
        "enabled": True,
        "step_log_chars": 200,
        "max_concurrent": 1,
        "max_task_steps": 5,
        "wall_clock_minutes": 1,
    }
    config = SimpleNamespace(
        get_tasks_config=lambda: dict(tasks_config),
        get_api_service_config=lambda: {"enabled": False},
    )

    entered = threading.Event()
    release = threading.Event()

    class BlockingStore:
        def __init__(self, *args, **kwargs):
            entered.set()
            release.wait(30)

    monkeypatch.setattr("zara.tasks.store.TaskStore", BlockingStore)

    published: list[str] = []

    def recording_publisher(event) -> None:
        published.append(f"{getattr(event, 'kind', event)}: {getattr(event, 'reason', '')}")

    backend = ImmediateBackend()
    host = RuntimeHost(lambda: backend, publisher=recording_publisher, config=config)
    try:
        host.start()
        assert entered.wait(60), (
            "task store initialization never started; host events: "
            + " | ".join(published[-6:])
        )

        probe_done = threading.Event()

        async def probe() -> None:
            probe_done.set()

        probe_future = asyncio.run_coroutine_threadsafe(probe(), host._loop)
        probe_future.result(timeout=5)
        assert probe_done.is_set(), "the runtime loop was blocked by task store initialization"
    finally:
        release.set()
        host.shutdown("test cleanup").result(timeout=15)
        host.join(timeout=10)
    assert not host.is_alive
