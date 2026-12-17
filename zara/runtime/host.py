"""Dedicated-thread lifecycle and command boundary for the Zara runtime."""

from __future__ import annotations

import asyncio
import concurrent.futures
import enum
import logging
import threading
import time
from pathlib import Path
from typing import Callable, Iterable, Optional

from zara import debug_trace
from zara.actors import (
    CancelTurn as ActorCancelTurn,
    Drain,
    Event as ActorEvent,
    StartTurn,
    TurnCancelledReply,
    TurnCoordinator,
    TurnStartedReply,
)
from zara.latency import JSONLMetricsSink, LatencyTrace, metrics_path
from zara.context import validate_context_reference
from zara.plugins.api import RuntimeStatus
from zara.plugins.manager import PluginDiagnostic, PluginManager, PluginState
from zara.provider_retry import is_transient_provider_error
from zara.error_text import bounded_error_text, reason_text_for

from zara.llm import ProviderCatalogEntry, ProviderSelectionError

from . import bridge, events
from .backend import AgentRuntimeBackend, RuntimeBackend, RuntimeTurnResult, UnsupportedRuntimeCommand
from .clarification import ClarificationCoordinator, SessionCloseReason
from .commands import (
    AcquireTextContext,
    AllowToolAlways,
    ApprovalInputsReceipt,
    ApprovalPolicyReceipt,
    ApproveTool,
    CancelTurn,
    ChatListReceipt,
    ChatRecordReceipt,
    ClearToolAlways,
    CommandReceipt,
    CompactContext,
    ContextAcquiredReceipt,
    ContextRevokedReceipt,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchApprovalInputs,
    FetchChatApprovalPolicy,
    FetchContextUsage,
    FetchFileAccess,
    FileAccessReceipt,
    ImportForget,
    ImportResultReceipt,
    ImportRun,
    ImportUploadAcceptedReceipt,
    ImportUploadBegin,
    ImportUploadCancelledReceipt,
    ImportUploadCancel,
    ImportUploadChunkAcceptedReceipt,
    ImportUploadChunk,
    ImportUploadCommit,
    ImportUploadCommittedReceipt,
    ListPeerChats,
    MuteSpeech,
    PluginCatalogReceipt,
    PinConversation,
    PinConversationReceipt,
    ConversationPinReceipt,
    ConversationSkillsReceipt,
    PrologQueryReceipt,
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    ReadPeerChat,
    RejectTool,
    RequestConversationPin,
    RequestPluginCatalog,
    RequestProviderCatalog,
    RequestSkillCatalog,
    SetConversationSkills,
    SkillCatalogEntry,
    SkillCatalogReceipt,
    RevokeTextContext,
    RestartRuntime,
    RuntimeCommand,
    RunPrologQuery,
    SelectProvider,
    SetChatApprovalPolicy,
    SetContextAutoCompact,
    SetFileAccess,
    ShutdownRuntime,
    StartVoice,
    StopVoice,
    SubmitTurn,
)
from .symbols import ProgrammableSymbolRegistry, SymbolLookupError
from .turn_context import TurnCapabilityLease, bind_turn_capability_lease

logger = logging.getLogger(__name__)

PROVIDER_RATE_LIMIT_MESSAGE = (
    "Provider rate limit hit — give it a moment and try again shortly."
)
PROVIDER_UNAVAILABLE_MESSAGE = (
    "The provider is temporarily unavailable — please try again shortly."
)


def _trace_reason_kind(reason: str) -> str:
    return reason.strip().lower().replace(" ", "_")


class RuntimeHostError(RuntimeError):
    pass


class RuntimeNotReady(RuntimeHostError):
    pass


class RuntimeHostState(str, enum.Enum):
    NEW = "new"
    STARTING = "starting"
    RUNNING = "running"
    DEGRADED = "degraded"
    STOPPING = "stopping"
    STOPPED = "stopped"
    FAILED = "failed"


BackendFactory = Callable[[], RuntimeBackend]
EventPublisher = Callable[[events.RuntimeEvent], bridge.EventEnvelope]
EventSubscriber = Callable[..., bridge.RuntimeEventSubscription]


def _completed_future(value=None) -> concurrent.futures.Future:
    future: concurrent.futures.Future = concurrent.futures.Future()
    future.set_result(value)
    return future


def _failed_future(error: BaseException) -> concurrent.futures.Future:
    future: concurrent.futures.Future = concurrent.futures.Future()
    future.set_exception(error)
    return future


class RuntimeHost:
    """Own Zara application services on a dedicated asyncio worker thread.

    ``RuntimeHost`` itself is Qt-neutral. Public methods are thread-safe and
    return ``concurrent.futures.Future`` objects so a desktop adapter can react
    asynchronously without blocking the GUI thread.
    """

    def __init__(
        self,
        backend_factory: Optional[BackendFactory] = None,
        *,
        publisher: EventPublisher = bridge.publish,
        subscriber: EventSubscriber = bridge.subscribe,
        shutdown_timeout: float = 5.0,
        plugin_paths: Optional[Iterable[Path | str]] = None,
        config=None,
        task_store=None,
        chat_records=None,
        conversations=None,
    ) -> None:
        self._backend_factory = backend_factory or (lambda: AgentRuntimeBackend())
        self._publisher = self._tracing_publisher(publisher)
        self._subscriber = subscriber
        self._turn_trace_meta: dict[str, tuple[str, float]] = {}
        self._tool_trace_starts: dict[str, float] = {}
        self._trace_lock = threading.Lock()
        self._shutdown_timeout = max(0.1, float(shutdown_timeout))
        self._manage_plugins = backend_factory is None or plugin_paths is not None
        self._plugin_paths = None if plugin_paths is None else tuple(plugin_paths)
        self._config = config
        self._task_store = task_store
        self._chat_records = chat_records
        self._conversations = conversations

        self._state_lock = threading.RLock()
        self._state = RuntimeHostState.NEW
        self._thread: Optional[threading.Thread] = None
        self._thread_id: Optional[int] = None
        self._loop: Optional[asyncio.AbstractEventLoop] = None
        self._async_stop: Optional[asyncio.Event] = None
        self._startup_future: concurrent.futures.Future = concurrent.futures.Future()
        self._startup_shutdown_requests: list[
            tuple[ShutdownRuntime, concurrent.futures.Future]
        ] = []

        self._backend: Optional[RuntimeBackend] = None
        self._context_summary_work = None
        self._memory_provider_ready = False
        self._selected_memory_plugin: Optional[str] = None
        self._bound_memory_registration: Optional[int] = None
        self._coordinator = None
        self._turn_tasks: dict[str, asyncio.Task] = {}
        self._turn_capability_leases: dict[str, TurnCapabilityLease] = {}
        self._commanded_cancels: set[str] = set()
        self._background_runs = None
        self._subagents = None
        self._clarifications = ClarificationCoordinator()
        self._plugin_manager: Optional[PluginManager] = None
        self._last_plugin_diagnostics: tuple[PluginDiagnostic, ...] = ()
        self._symbol_registry = ProgrammableSymbolRegistry()
        self._api_service = None
        self._task_runner = None

    @property
    def state(self) -> RuntimeHostState:
        with self._state_lock:
            return self._state

    @property
    def clarifications(self) -> ClarificationCoordinator:
        return self._clarifications

    @property
    def thread_id(self) -> Optional[int]:
        return self._thread_id

    @property
    def is_alive(self) -> bool:
        thread = self._thread
        return bool(thread and thread.is_alive())

    def plugin_diagnostics(self) -> tuple[PluginDiagnostic, ...]:
        manager = self._plugin_manager
        if manager is not None:
            return manager.diagnostics()
        return self._last_plugin_diagnostics

    def customization_diagnostics(self):
        return self._require_backend().customization_diagnostics()

    def resolve_symbol(self, symbol: str):
        """Resolve the active programmable definition for one canonical symbol."""
        return self._symbol_registry.resolve(symbol)

    def symbol_diagnostics(self, symbol: str):
        """Return the complete override chain without exposing registered values."""
        return self._symbol_registry.describe(symbol)

    def programmable_symbols(self, *, kind: Optional[str] = None) -> tuple[str, ...]:
        """List canonical programmable symbols, optionally filtered by kind."""
        return self._symbol_registry.symbols(kind=kind)

    @property
    def plan_service(self):
        """The api_service plan execution service, or None when disabled."""
        return self._api_service

    @property
    def task_runner(self):
        """The long-horizon task runner, or None when disabled."""
        return self._task_runner

    @property
    def background_runs(self):
        """The shared background-run seam (#654), or None before start."""
        return self._background_runs

    @property
    def subagent_manager(self):
        """The bounded subagent manager (#647), or None when disabled."""
        return self._subagents

    def run_coroutine(self, coroutine) -> concurrent.futures.Future:
        """Schedule one coroutine on the runtime loop from any thread."""
        future: concurrent.futures.Future = concurrent.futures.Future()
        with self._state_lock:
            state = self._state
            loop = self._loop
        if state is not RuntimeHostState.RUNNING or loop is None or loop.is_closed():
            future.set_exception(RuntimeNotReady(f"runtime is not ready: {state.value}"))
            return future
        try:
            return asyncio.run_coroutine_threadsafe(coroutine, loop)
        except RuntimeError as error:
            future.set_exception(RuntimeNotReady(str(error)))
            return future

    def start(self) -> concurrent.futures.Future:
        """Start the runtime worker without blocking the caller."""
        with self._state_lock:
            if self._state is RuntimeHostState.RUNNING:
                return _completed_future(None)
            if self._state in {RuntimeHostState.STARTING, RuntimeHostState.DEGRADED} and self.is_alive:
                return self._startup_future
            if self._state is RuntimeHostState.STOPPING:
                return _failed_future(RuntimeNotReady("runtime is stopping"))

            self._state = RuntimeHostState.STARTING
            self._startup_future = concurrent.futures.Future()
            self._startup_shutdown_requests.clear()
            self._thread = threading.Thread(
                target=self._thread_main,
                name="zara-runtime-host",
                daemon=True,
            )
            self._thread.start()
            return self._startup_future

    def submit(self, command: RuntimeCommand) -> concurrent.futures.Future:
        """Schedule one application command on the runtime loop."""
        if not isinstance(command, RuntimeCommand):
            return _failed_future(TypeError("RuntimeHost accepts RuntimeCommand instances only"))

        with self._state_lock:
            state = self._state
            loop = self._loop
            if state is RuntimeHostState.STARTING and isinstance(command, ShutdownRuntime):
                future: concurrent.futures.Future = concurrent.futures.Future()
                self._startup_shutdown_requests.append((command, future))
                return future

        recovery_command = isinstance(command, (RestartRuntime, ShutdownRuntime))
        if state is RuntimeHostState.RUNNING:
            if isinstance(command, SubmitTurn):
                try:
                    self._require_memory_provider_ready()
                except RuntimeNotReady as error:
                    return _failed_future(error)
        elif state is RuntimeHostState.DEGRADED and recovery_command:
            pass
        else:
            return _failed_future(RuntimeNotReady(f"runtime is not ready: {state.value}"))

        if loop is None or loop.is_closed():
            return _failed_future(RuntimeNotReady("runtime event loop is unavailable"))
        try:
            return asyncio.run_coroutine_threadsafe(self._dispatch(command), loop)
        except RuntimeError as error:
            return _failed_future(RuntimeNotReady(str(error)))

    def shutdown(self, reason: str = "host shutdown") -> concurrent.futures.Future:
        command = ShutdownRuntime(reason=reason)
        with self._state_lock:
            state = self._state
        if state in {RuntimeHostState.NEW, RuntimeHostState.STOPPED}:
            return _completed_future(
                CommandReceipt(request_id=command.request_id, detail="already stopped")
            )
        return self.submit(command)

    def join(self, timeout: Optional[float] = None) -> None:
        thread = self._thread
        if thread is not None:
            thread.join(timeout=timeout)

    def _thread_main(self) -> None:
        self._thread_id = threading.get_ident()
        loop = asyncio.new_event_loop()
        asyncio.set_event_loop(loop)
        with self._state_lock:
            self._loop = loop

        try:
            loop.run_until_complete(self._run())
        except Exception as error:  # pragma: no cover - last-resort guard
            logger.exception("RuntimeHost worker crashed")
            self._publisher(events.RuntimeError(reason=str(error), fatal=True, label="runtime-host"))
            with self._state_lock:
                self._state = RuntimeHostState.FAILED
            if not self._startup_future.done():
                self._startup_future.set_exception(error)
            self._fail_startup_shutdown_requests(error)
        finally:
            if self._plugin_manager is not None and not loop.is_closed():
                try:
                    loop.run_until_complete(self._stop_plugins())
                except Exception:
                    logger.warning("Service plugin cleanup after runtime exit failed", exc_info=True)
            if self._task_runner is not None and not loop.is_closed():
                try:
                    loop.run_until_complete(self._stop_task_runner())
                except Exception:
                    logger.warning("Task runner cleanup after runtime exit failed", exc_info=True)
            if not loop.is_closed():
                try:
                    loop.run_until_complete(
                        self._stop_subagent_manager(reason="runtime exit")
                    )
                except Exception:
                    logger.warning("Subagent manager cleanup after runtime exit failed", exc_info=True)
                try:
                    loop.run_until_complete(
                        self._stop_background_runs(reason="runtime exit")
                    )
                except Exception:
                    logger.warning("Background-run cleanup after runtime exit failed", exc_info=True)
            pending = [task for task in asyncio.all_tasks(loop) if not task.done()]
            for task in pending:
                task.cancel()
            if pending:
                done, survivors = loop.run_until_complete(
                    asyncio.wait(pending, timeout=self._shutdown_timeout)
                )
                for task in done:
                    if not task.cancelled():
                        task.exception()
                if survivors:
                    logger.warning("%d runtime background task(s) remain quarantined after shutdown deadline", len(survivors))
            self._invalidate_all_turn_capability_leases()
            loop.close()
            with self._state_lock:
                self._loop = None
                if self._state is RuntimeHostState.STOPPING:
                    self._state = RuntimeHostState.STOPPED
                elif self._state not in {RuntimeHostState.FAILED, RuntimeHostState.STOPPED}:
                    self._state = RuntimeHostState.STOPPED
            self._thread_id = None

    async def _run(self) -> None:
        self._memory_provider_ready = False
        self._async_stop = asyncio.Event()
        try:
            self._coordinator = TurnCoordinator.start()
        except Exception as error:
            with self._state_lock:
                self._state = RuntimeHostState.FAILED
            self._publisher(
                events.RuntimeError(
                    reason=f"turn coordinator startup failed: {error}",
                    fatal=True,
                    label="runtime-host",
                )
            )
            if not self._startup_future.done():
                self._startup_future.set_exception(error)
            self._fail_startup_shutdown_requests(error)
            return

        startup_error: Optional[Exception] = None
        try:
            await self._start_backend()
        except Exception as error:
            startup_error = error
            with self._state_lock:
                self._state = RuntimeHostState.DEGRADED
                shutdown_requests = self._take_startup_shutdown_requests_locked()
            self._publisher(
                events.RuntimeError(
                    reason=f"runtime startup failed: {error}",
                    fatal=False,
                    label="runtime-host",
                )
            )
            if not self._startup_future.done():
                self._startup_future.set_exception(error)
        else:
            with self._state_lock:
                shutdown_requests = self._take_startup_shutdown_requests_locked()
                if not shutdown_requests:
                    self._state = RuntimeHostState.RUNNING
            if not shutdown_requests:
                try:
                    await self._start_api_service()
                    await self._start_plugins()
                    await self._bind_configured_memory_provider()
                    await self._start_task_runner()
                    await self._start_background_runs()
                    await self._start_subagent_manager()
                    finalize_tools = getattr(self._require_backend(), "finalize_tools", None)
                    if callable(finalize_tools):
                        await finalize_tools()
                except Exception as error:
                    startup_error = error
                    with self._state_lock:
                        self._state = RuntimeHostState.DEGRADED
                    self._publisher(events.RuntimeError(
                        reason="runtime service startup failed",
                        fatal=False,
                        label="runtime-host",
                    ))
                    if not self._startup_future.done():
                        self._startup_future.set_exception(error)

        if shutdown_requests:
            if startup_error is None and not self._startup_future.done():
                self._startup_future.set_exception(
                    RuntimeNotReady("runtime shutdown requested during startup")
                )
            await self._complete_startup_shutdown_requests(shutdown_requests)
            await self._async_stop.wait()
            return

        if startup_error is None:
            self._publisher(events.RuntimeStarted(label="runtime-host"))
            if not self._startup_future.done():
                self._startup_future.set_result(None)
        await self._async_stop.wait()

    async def _start_backend(self) -> None:
        candidate = self._backend_factory()
        candidate.bind_event_publisher(self._publisher)
        try:
            await candidate.start()
            bind_summary = getattr(candidate, "bind_context_summary_work", None)
            if callable(bind_summary):
                self._context_summary_work = bind_summary(self._context_summary_work)
        except BaseException:
            try:
                await candidate.stop()
            except Exception:
                logger.debug("Runtime backend cleanup after failed start failed", exc_info=True)
            raise
        self._backend = candidate

    @property
    def backend(self) -> Optional[RuntimeBackend]:
        """The active runtime backend, when started."""

        return self._backend

    async def _start_api_service(self) -> None:
        try:
            config = self._config
            if config is None:
                from zara.config import get_config
                config = get_config()
            service_config = config.get_api_service_config()
            if not service_config["enabled"]:
                return
            from zara.runtime.api_service import build_api_service
            self._api_service = await asyncio.to_thread(
                build_api_service,
                service_config,
                admin_restart_hook=self._submit_admin_restart,
            )
            logger.info("[ApiService] plan service started: %s", self._api_service.registry.provider_ids())
        except Exception as error:
            self._api_service = None
            logger.warning("API service startup failed", exc_info=True)
            self._publisher(
                events.RuntimeError(
                    reason=f"api service startup failed: {error}",
                    fatal=False,
                    label="api-service",
                )
            )

    def _submit_admin_restart(self, reason: str) -> None:
        future = self.submit(RestartRuntime(reason=f"api_service: {reason}"))
        logger.info("[ApiService] admin restart requested (%s)", reason)
        future.add_done_callback(
            lambda done: done.exception()
            and logger.warning("Admin restart failed: %s", done.exception())
        )

    def _stop_api_service(self) -> None:
        if self._api_service is not None:
            logger.info("[ApiService] plan service stopped")
        self._api_service = None

    async def _start_task_runner(self) -> None:
        try:
            config = self._config
            if config is None:
                from zara.config import get_config
                config = get_config()
            get_tasks_config = getattr(config, "get_tasks_config", None)
            tasks_config = get_tasks_config() if callable(get_tasks_config) else {"enabled": False}
            if not tasks_config.get("enabled", False):
                return

            from zara.agent.tools.builtin_tools import build_task_tools
            from zara.tasks.runner import TaskRunner
            from zara.tasks.store import TaskStore

            store = self._task_store
            if store is None:
                def build_store():
                    from zara.database import get_database
                    from zara.tasks.store import TaskStore

                    return TaskStore(
                        get_database(),
                        step_log_chars=tasks_config["step_log_chars"],
                    )

                store = await asyncio.to_thread(build_store)
            runner = TaskRunner(
                store=store,
                submit_turn=self._task_submit_turn,
                allocate_turn_id=self._allocate_task_turn_id,
                cancel_turn=self._cancel_task_turn,
                publisher=self._publisher,
                principal_id=self._require_backend().principal_id,
                max_concurrent=tasks_config["max_concurrent"],
                default_max_task_steps=tasks_config["max_task_steps"],
                wall_clock_seconds=tasks_config["wall_clock_minutes"] * 60.0,
                step_log_chars=tasks_config["step_log_chars"],
            )
            await runner.start()
            backend = self._require_backend()
            backend.register_tools(build_task_tools(runner))
            backend.bind_event_publisher(runner.observing_publisher(self._publisher))
            self._task_runner = runner
            logger.info("[TaskRunner] started (max_concurrent=%d)", tasks_config["max_concurrent"])
        except Exception as error:
            self._task_runner = None
            logger.warning("Task runner startup failed", exc_info=True)
            self._publisher(
                events.RuntimeError(
                    reason=f"task runner startup failed: {error}",
                    fatal=False,
                    label="task-runner",
                )
            )

    async def _stop_task_runner(self) -> None:
        runner = self._task_runner
        self._task_runner = None
        if runner is None:
            return
        try:
            from zara.agent.tools.builtin_tools import TASK_TOOL_NAMES
            backend = self._backend
            if backend is not None:
                backend.unregister_tools(list(TASK_TOOL_NAMES))
                backend.bind_event_publisher(self._publisher)
        except Exception:
            logger.debug("Task tool unregistration failed", exc_info=True)
        try:
            await runner.stop()
        except Exception:
            logger.warning("Task runner stop failed", exc_info=True)

    async def _task_submit_turn(
        self,
        text,
        *,
        turn_id,
        conversation_id,
        system_context,
        latency_trace,
        tool_allowlist=None,
    ):
        lease = self._turn_capability_leases.get(turn_id)
        if lease is None:
            raise RuntimeHostError(f"task turn capability lease is unavailable: {turn_id!r}")
        try:
            with bind_turn_capability_lease(lease):
                self._require_memory_provider_ready()
                return await self._require_backend().submit_turn(
                    text,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    system_context=system_context,
                    conversation_history=[],
                    latency_trace=latency_trace,
                    tool_allowlist=tool_allowlist,
                )
        finally:
            self._release_turn_capability_lease(turn_id, lease)

    async def _start_background_runs(self) -> None:
        from zara.agent.background_runs import BackgroundRunManager

        manager = BackgroundRunManager(publisher=self._publisher)
        bind = getattr(self._require_backend(), "bind_background_runs", None)
        if callable(bind):
            bind(manager)
        self._background_runs = manager
        logger.info("[BackgroundRuns] seam started")

    async def _stop_background_runs(self, *, reason: str) -> None:
        manager = self._background_runs
        self._background_runs = None
        backend = self._backend
        if backend is not None:
            unbind = getattr(backend, "bind_background_runs", None)
            if callable(unbind):
                unbind(None)
        if manager is None:
            return
        try:
            await manager.shutdown(reason=reason, timeout=self._shutdown_timeout)
        except Exception:
            logger.warning("Background-run shutdown failed", exc_info=True)

    async def _start_subagent_manager(self) -> None:
        config = self._config
        if config is None:
            from zara.config import get_config

            config = get_config()
        get_subagents_config = getattr(config, "get_subagents_config", None)
        subagents_config = (
            get_subagents_config() if callable(get_subagents_config) else {"enabled": False}
        )
        if not subagents_config.get("enabled", False):
            return

        from zara.agent.subagents import SubagentManager
        from zara.agent.tools.builtin_tools import build_subagent_tools

        backend = self._require_backend()
        registry = getattr(backend, "tool_registry", None)
        manager = SubagentManager(
            submit_turn=self._task_submit_turn,
            allocate_turn_id=self._allocate_task_turn_id,
            cancel_turn=self._cancel_task_turn,
            # Deny-by-default children: without a parent tool surface the
            # derived child policy is empty (deny-all), never the raw registry.
            parent_tools=(
                tuple(registry.list_tools()) if registry is not None else ()
            ),
            approval_required=(
                registry.requires_approval
                if registry is not None
                else (lambda _name: True)
            ),
            publisher=self._publisher,
            background_runs=self._background_runs,
            notices=self._deliver_subagent_notice,
            max_concurrent=int(subagents_config.get("max_concurrent", 2)),
            result_max_chars=int(subagents_config.get("result_max_chars", 4000)),
        )
        backend.register_tools(build_subagent_tools(manager))
        self._subagents = manager
        logger.info(
            "[Subagents] manager started (max_concurrent=%d)",
            subagents_config.get("max_concurrent", 2),
        )

    def _deliver_subagent_notice(self, result) -> None:
        """Hand one finished subagent result to the active conversation."""
        backend = self._backend
        if backend is None:
            return
        enqueue = getattr(backend, "enqueue_background_notice", None)
        if not callable(enqueue):
            return
        try:
            enqueue(result.notice_text)
        except Exception:
            logger.debug("Subagent notice delivery failed", exc_info=True)

    async def _stop_subagent_manager(self, *, reason: str) -> None:
        manager = self._subagents
        self._subagents = None
        backend = self._backend
        if backend is not None and manager is not None:
            try:
                from zara.agent.tools.builtin_tools import SUBAGENT_TOOL_NAMES

                backend.unregister_tools(list(SUBAGENT_TOOL_NAMES))
            except Exception:
                logger.debug("Subagent tool unregistration failed", exc_info=True)
        if manager is None:
            return
        try:
            await manager.stop(reason=reason)
        except Exception:
            logger.warning("Subagent manager stop failed", exc_info=True)

    async def _allocate_task_turn_id(self) -> str:
        reply = await self._coordinator_ask(StartTurn())
        if not isinstance(reply, TurnStartedReply):
            raise RuntimeHostError(f"unexpected turn coordinator reply: {reply!r}")
        self._new_turn_capability_lease(reply.turn_id)
        return reply.turn_id

    async def _cancel_task_turn(self, turn_id: str) -> None:
        try:
            await self._coordinator_ask(ActorCancelTurn(turn_id=turn_id))
        except Exception:
            logger.debug(
                "Coordinator cancellation failed for task turn %s",
                turn_id,
                exc_info=True,
            )
        self._invalidate_turn_capability_lease(turn_id)
        self._cancel_plugin_capability_turn(turn_id)
        backend = self._backend
        if backend is not None:
            try:
                await backend.cancel_turn(turn_id)
            except Exception:
                logger.debug(
                    "Backend cancellation hook failed for task turn %s",
                    turn_id,
                    exc_info=True,
                )

    def _new_turn_capability_lease(self, turn_id: str) -> TurnCapabilityLease:
        if turn_id in self._turn_capability_leases:
            raise RuntimeHostError(f"duplicate active turn capability lease: {turn_id!r}")
        lease = TurnCapabilityLease(turn_id)
        self._turn_capability_leases[turn_id] = lease
        return lease

    def _invalidate_turn_capability_lease(self, turn_id: str) -> None:
        lease = self._turn_capability_leases.get(turn_id)
        if lease is not None:
            lease.invalidate()

    def _release_turn_capability_lease(
        self,
        turn_id: str,
        lease: TurnCapabilityLease,
    ) -> None:
        lease.invalidate()
        if self._turn_capability_leases.get(turn_id) is lease:
            self._turn_capability_leases.pop(turn_id, None)

    def _invalidate_all_turn_capability_leases(self) -> None:
        leases = tuple(self._turn_capability_leases.values())
        self._turn_capability_leases.clear()
        for lease in leases:
            lease.invalidate()

    def _cancel_plugin_capability_turn(self, turn_id: str) -> None:
        manager = self._plugin_manager
        if manager is None:
            return
        try:
            manager.cancel_capability_turn(turn_id)
        except Exception:
            logger.warning(
                "Plugin capability cancellation hook failed for turn %s",
                turn_id,
                exc_info=True,
            )

    async def _start_plugins(self) -> None:
        if not self._manage_plugins:
            return
        try:
            config = self._config
            if config is None:
                from zara.config import get_config
                config = get_config()
            paths = (
                self._plugin_paths
                if self._plugin_paths is not None
                else tuple(config.get_module_search_paths())
            )
            plugin_config = config.get_plugin_runtime_config()
            backend = self._require_backend()
            composition_kwargs = {}
            principal_id = None
            try:
                principal_id = backend.principal_id
            except UnsupportedRuntimeCommand:
                pass
            else:
                composition_kwargs = {
                    "capability_approval_provider": backend.requires_composed_tool_approval,
                    "capability_invoker": lambda name, request: backend.invoke_composed_tool(
                        principal_id,
                        name,
                        request,
                    ),
                }
            manager = PluginManager(
                paths,
                configuration_provider=config.get_plugin_config,
                principal_id=principal_id,
                status_provider=self._plugin_runtime_status,
                dispatcher=self.submit,
                subscriber=self._subscriber,
                tool_registrar=backend.register_tools,
                tool_unregistrar=backend.unregister_tools,
                publisher=self._publisher,
                lifecycle_timeout=plugin_config["lifecycle_timeout"],
                event_queue_size=plugin_config["event_queue_size"],
                max_workers=plugin_config["max_managed_workers"],
                advice_registrar=backend.register_agent_loop_advice,
                advice_unregistrar=backend.unregister_agent_loop_advice,
                symbol_registrar=self._symbol_registry.register,
                symbol_unregistrar=self._symbol_registry.unregister,
                **composition_kwargs,
            )
            self._plugin_manager = manager
            self._last_plugin_diagnostics = ()
            await manager.start()
        except Exception as error:
            logger.warning("Service plugin manager startup failed", exc_info=True)
            self._publisher(
                events.RuntimeError(
                    reason=f"service plugin manager startup failed: {error}",
                    fatal=False,
                    label="plugin-manager",
                )
            )

    async def _stop_plugins(self) -> None:
        manager = self._plugin_manager
        self._plugin_manager = None
        if manager is not None:
            await manager.stop()
            self._last_plugin_diagnostics = manager.diagnostics()

    async def _bind_configured_memory_provider(self) -> None:
        from zara.memory import memory_provider_plugin

        config = self._config
        if config is None:
            from zara.config import get_config
            config = get_config()
        get_section = getattr(config, "get_section", None)
        settings = get_section("memory") if callable(get_section) else {}
        name = memory_provider_plugin(settings)
        self._selected_memory_plugin = name
        self._bound_memory_registration = None
        if name is None:
            self._memory_provider_ready = True
            return
        manager = self._plugin_manager
        if manager is None or not any(
            item.name == name and item.state is PluginState.RUNNING
            for item in manager.diagnostics()
        ):
            raise RuntimeError(f"configured memory provider is unavailable: {name}")
        try:
            registration = self._symbol_registry.resolve("memory.provider")
        except SymbolLookupError as error:
            raise RuntimeError(f"configured memory provider did not publish memory.provider: {name}") from error
        if registration.owner != f"plugin:{name}" or registration.kind != "memory-provider":
            raise RuntimeError("configured memory provider symbol has the wrong owner or kind")
        timeout = config.get_plugin_runtime_config()["lifecycle_timeout"]
        try:
            await asyncio.wait_for(
                self._require_backend().bind_memory_provider(registration.value),
                timeout=timeout,
            )
        except Exception as error:
            raise RuntimeError("configured memory provider binding failed") from error
        self._bound_memory_registration = registration.registration_id
        self._memory_provider_ready = True
        self._require_memory_provider_ready()

    def _require_memory_provider_ready(self) -> None:
        if not self._memory_provider_ready:
            raise RuntimeNotReady("memory provider is not ready")
        name = self._selected_memory_plugin
        if name is None:
            return
        manager = self._plugin_manager
        running = manager is not None and any(
            item.name == name and item.state is PluginState.RUNNING
            for item in manager.diagnostics()
        )
        try:
            registration = self._symbol_registry.resolve("memory.provider")
        except SymbolLookupError:
            registration = None
        registration_matches = (
            registration is not None
            and registration.registration_id == self._bound_memory_registration
        )
        if not running or not registration_matches:
            raise RuntimeNotReady("configured memory provider is unavailable")

    def _plugin_runtime_status(self) -> RuntimeStatus:
        return RuntimeStatus(
            state=self.state.value,
            alive=self.is_alive,
            thread_id=self.thread_id,
        )

    def plugin_catalog(self, health=None) -> "object":
        """Project the canonical plugin catalog for UI surfaces (read-only)."""

        from zara.plugins.catalog import (
            HEALTH_BY_STATE,
            PluginCatalogHealth,
            build_plugin_catalog,
        )

        diagnostics = self.plugin_diagnostics()
        if health is not None:
            wanted = PluginCatalogHealth(health)
            diagnostics = tuple(
                item
                for item in diagnostics
                if HEALTH_BY_STATE.get(item.state) is wanted
            )
        return build_plugin_catalog(
            diagnostics,
            configuration_provider=self._plugin_configuration_provider(),
        )

    def _plugin_catalog_receipt(self, command) -> CommandReceipt:
        catalog = self.plugin_catalog(command.health)
        return PluginCatalogReceipt(
            request_id=command.request_id,
            detail=f"{len(catalog.entries)} plugins",
            entries=catalog.entries,
            truncated=catalog.truncated,
        )

    def _plugin_configuration_provider(self):
        config = self._config
        if config is None:
            from zara.config import get_config

            config = get_config()
        return config.get_plugin_config

    def _require_chat_records(self):
        if self._chat_records is None:
            raise UnsupportedRuntimeCommand(
                "chat records are unavailable in this runtime"
            )
        return self._chat_records

    def _reconcile_chat_records(self) -> None:
        if self._chat_records is None or self._conversations is None:
            return
        self._chat_records.reconcile(self._conversations)

    def _chat_list_receipt(self, command) -> CommandReceipt:
        from zara.chat_records import MAX_CHAT_LIST

        store = self._require_chat_records()
        self._reconcile_chat_records()
        summaries = store.list_chats(device_id=command.device_id, limit=MAX_CHAT_LIST)
        total = store.count_chats(device_id=command.device_id)
        return ChatListReceipt(
            request_id=command.request_id,
            detail=f"{len(summaries)} chats",
            chats=tuple(summaries),
            truncated=total > len(summaries),
        )

    def _chat_record_receipt(self, command) -> CommandReceipt:
        store = self._require_chat_records()
        self._reconcile_chat_records()
        record = store.read_any(command.conversation_id)
        if record is None:
            raise RuntimeHostError(
                f"chat record not found: {command.conversation_id}"
            )
        return ChatRecordReceipt(
            request_id=command.request_id,
            detail=record.title,
            record=record,
        )

    async def _complete_startup_shutdown_requests(
        self,
        requests: list[tuple[ShutdownRuntime, concurrent.futures.Future]],
    ) -> None:
        command = requests[0][0]
        try:
            receipt = await self._shutdown(command)
        except Exception as error:
            for _, future in requests:
                if not future.done():
                    future.set_exception(error)
            raise
        for request, future in requests:
            if not future.done():
                future.set_result(
                    CommandReceipt(request_id=request.request_id, detail=receipt.detail)
                )

    def _take_startup_shutdown_requests_locked(
        self,
    ) -> list[tuple[ShutdownRuntime, concurrent.futures.Future]]:
        requests = self._startup_shutdown_requests
        self._startup_shutdown_requests = []
        return requests

    def _take_startup_shutdown_requests(
        self,
    ) -> list[tuple[ShutdownRuntime, concurrent.futures.Future]]:
        with self._state_lock:
            return self._take_startup_shutdown_requests_locked()

    def _fail_startup_shutdown_requests(self, error: BaseException) -> None:
        for _, future in self._take_startup_shutdown_requests():
            if not future.done():
                future.set_exception(error)

    def _update_text_context(
        self, command: AcquireTextContext | RevokeTextContext,
    ) -> CommandReceipt:
        if self.state is not RuntimeHostState.RUNNING:
            raise RuntimeNotReady("runtime is not ready for context acquisition")
        backend = self._require_backend()
        if isinstance(command, AcquireTextContext):
            reference = backend.acquire_text_context(
                command.text, conversation_id=command.conversation_id,
                display_name=command.display_name, sensitivity=command.sensitivity,
            )
            if not isinstance(reference, str) or not reference.startswith("ctx-") or len(reference) > 128:
                raise RuntimeHostError("runtime backend returned an invalid context reference")
            validate_context_reference(reference, command.conversation_id)
            return ContextAcquiredReceipt(
                request_id=command.request_id, detail="context acquired",
                context_id=reference, conversation_id=command.conversation_id,
            )
        revoked = backend.revoke_text_context(command.context_id, conversation_id=command.conversation_id)
        if type(revoked) is not bool:
            raise RuntimeHostError("runtime backend returned an invalid context revocation")
        return ContextRevokedReceipt(
            request_id=command.request_id, detail="context revocation checked",
            context_id=command.context_id, revoked=revoked,
        )

    def _select_provider(self, command: SelectProvider) -> ProviderSelectionReceipt:
        try:
            provider, model = self._require_backend().select_provider(
                command.provider, command.model
            )
        except ProviderSelectionError as error:
            return ProviderSelectionReceipt(
                request_id=command.request_id,
                provider=command.provider,
                model=command.model or "",
                applied=False,
                error=str(error)[:256],
            )
        except UnsupportedRuntimeCommand:
            return ProviderSelectionReceipt(
                request_id=command.request_id,
                provider=command.provider,
                model=command.model or "",
                applied=False,
                error="provider selection is not available in this runtime backend",
            )
        if not isinstance(provider, str) or provider != command.provider:
            raise RuntimeHostError("runtime backend returned an invalid provider selection")
        if model is not None and not isinstance(model, str):
            raise RuntimeHostError("runtime backend returned an invalid provider selection")
        return ProviderSelectionReceipt(
            request_id=command.request_id,
            detail="provider selected",
            provider=provider,
            model=model or "",
            applied=True,
        )

    def _pin_conversation(self, command: PinConversation) -> PinConversationReceipt:
        backend = self._require_backend()
        try:
            provider, model = backend.pin_conversation_provider(
                command.conversation_id, command.provider, command.model
            )
        except ProviderSelectionError as error:
            return PinConversationReceipt(
                request_id=command.request_id,
                conversation_id=command.conversation_id,
                provider=command.provider,
                model=command.model or "",
                applied=False,
                error=str(error)[:256],
            )
        except UnsupportedRuntimeCommand as error:
            return PinConversationReceipt(
                request_id=command.request_id,
                conversation_id=command.conversation_id,
                provider=command.provider,
                model=command.model or "",
                applied=False,
                error=str(error)[:256],
            )
        if not isinstance(provider, str) or provider != command.provider:
            raise RuntimeHostError("runtime backend returned an invalid conversation pin")
        if model is not None and not isinstance(model, str):
            raise RuntimeHostError("runtime backend returned an invalid conversation pin")
        try:
            snapshot = backend.conversation_pin(command.conversation_id)
            if not isinstance(snapshot, dict):
                raise RuntimeHostError("runtime backend returned an invalid conversation pin")
            endpoint = str(snapshot.get("endpoint") or "")
            key_source = str(snapshot.get("key_source") or "")
        except UnsupportedRuntimeCommand:
            endpoint = ""
            key_source = ""
        return PinConversationReceipt(
            request_id=command.request_id,
            detail="conversation pinned",
            conversation_id=command.conversation_id,
            provider=provider,
            model=model or "",
            endpoint=endpoint,
            key_source=key_source,
            applied=True,
        )

    def _conversation_pin(self, command: RequestConversationPin) -> ConversationPinReceipt:
        backend = self._require_backend()
        try:
            snapshot = backend.conversation_pin(command.conversation_id)
        except UnsupportedRuntimeCommand as error:
            return ConversationPinReceipt(
                request_id=command.request_id,
                conversation_id=command.conversation_id,
                detail=str(error)[:256],
            )
        if not isinstance(snapshot, dict):
            raise RuntimeHostError("runtime backend returned an invalid conversation pin")
        return ConversationPinReceipt(
            request_id=command.request_id,
            detail="conversation pin",
            conversation_id=command.conversation_id,
            provider=str(snapshot.get("provider") or ""),
            model=str(snapshot.get("model") or ""),
            endpoint=str(snapshot.get("endpoint") or ""),
            key_source=str(snapshot.get("key_source") or ""),
        )

    def _set_conversation_skills(self, command: SetConversationSkills) -> ConversationSkillsReceipt:
        backend = self._require_backend()
        try:
            skills = backend.set_conversation_skills(command.conversation_id, command.skills)
        except (ValueError, RuntimeError) as error:
            return ConversationSkillsReceipt(
                request_id=command.request_id,
                conversation_id=command.conversation_id,
                skills=command.skills or (),
                applied=False,
                error=str(error)[:256],
            )
        except UnsupportedRuntimeCommand as error:
            return ConversationSkillsReceipt(
                request_id=command.request_id,
                conversation_id=command.conversation_id,
                skills=command.skills or (),
                applied=False,
                error=str(error)[:256],
            )
        return ConversationSkillsReceipt(
            request_id=command.request_id,
            detail="conversation skills applied",
            conversation_id=command.conversation_id,
            skills=skills or (),
            applied=True,
        )

    def _skill_catalog(self, command: RequestSkillCatalog) -> SkillCatalogReceipt:
        backend = self._require_backend()
        try:
            entries = backend.skill_catalog()
        except UnsupportedRuntimeCommand:
            return SkillCatalogReceipt(
                request_id=command.request_id,
                detail="skill catalog is not available in this runtime backend",
            )
        for entry in entries:
            if not isinstance(entry, SkillCatalogEntry):
                raise RuntimeHostError("runtime backend returned an invalid skill catalog")
        return SkillCatalogReceipt(
            request_id=command.request_id,
            detail="skill catalog",
            skills=tuple(entries),
        )

    def _provider_catalog(self, command: RequestProviderCatalog) -> ProviderCatalogReceipt:
        try:
            entries, active_provider, active_model = self._require_backend().provider_catalog()
        except UnsupportedRuntimeCommand:
            return ProviderCatalogReceipt(
                request_id=command.request_id,
                detail="provider catalog is not available in this runtime backend",
            )
        for entry in entries:
            if not isinstance(entry, ProviderCatalogEntry):
                raise RuntimeHostError("runtime backend returned an invalid provider catalog")
        return ProviderCatalogReceipt(
            request_id=command.request_id,
            detail="provider catalog",
            providers=tuple(entries),
            active_provider=active_provider,
            active_model=active_model,
        )

    async def _dispatch(self, command: RuntimeCommand) -> CommandReceipt:
        try:
            if isinstance(command, (AcquireTextContext, RevokeTextContext)):
                return self._update_text_context(command)
            if isinstance(command, SubmitTurn):
                return await self._submit_turn(command)
            if isinstance(command, CancelTurn):
                return await self._cancel_turn(command)
            if isinstance(command, StartVoice):
                await self._require_backend().start_voice()
                return CommandReceipt(request_id=command.request_id, detail="voice started")
            if isinstance(command, StopVoice):
                await self._require_backend().stop_voice()
                return CommandReceipt(request_id=command.request_id, detail="voice stopped")
            if isinstance(command, MuteSpeech):
                await self._require_backend().mute_speech(command.enabled)
                return CommandReceipt(request_id=command.request_id, detail="speech mute updated")
            if isinstance(command, ApproveTool):
                await self._require_backend().approve_tool(command.tool_run_id)
                return CommandReceipt(request_id=command.request_id, detail="tool approved")
            if isinstance(command, RejectTool):
                await self._require_backend().reject_tool(command.tool_run_id, command.reason)
                return CommandReceipt(request_id=command.request_id, detail="tool rejected")
            if isinstance(command, AllowToolAlways):
                await self._require_backend().allow_tool_always(
                    command.conversation_id,
                    command.tool_name,
                    tool_run_id=command.tool_run_id,
                )
                return CommandReceipt(request_id=command.request_id, detail="tool allowed always")
            if isinstance(command, SetChatApprovalPolicy):
                policy, allowed_tools = self._require_backend().set_chat_approval_policy(
                    command.conversation_id, command.policy
                )
                if policy not in ("ask", "allow_all"):
                    raise RuntimeHostError("runtime backend returned an invalid approval policy")
                return ApprovalPolicyReceipt(
                    request_id=command.request_id,
                    detail="approval policy set",
                    conversation_id=command.conversation_id,
                    policy=policy,
                    allowed_tools=allowed_tools,
                )
            if isinstance(command, FetchChatApprovalPolicy):
                policy, allowed_tools = self._require_backend().chat_approval_policy(
                    command.conversation_id
                )
                if policy not in ("ask", "allow_all"):
                    raise RuntimeHostError("runtime backend returned an invalid approval policy")
                return ApprovalPolicyReceipt(
                    request_id=command.request_id,
                    detail="approval policy",
                    conversation_id=command.conversation_id,
                    policy=policy,
                    allowed_tools=allowed_tools,
                )
            if isinstance(command, ClearToolAlways):
                revoked, policy, allowed_tools = self._require_backend().clear_tool_always(
                    command.conversation_id, command.tool_name
                )
                if policy not in ("ask", "allow_all"):
                    raise RuntimeHostError("runtime backend returned an invalid approval policy")
                return ApprovalPolicyReceipt(
                    request_id=command.request_id,
                    detail=(
                        "tool allow-always revoked"
                        if revoked
                        else "no matching allow-always grant"
                    ),
                    conversation_id=command.conversation_id,
                    policy=policy,
                    allowed_tools=allowed_tools,
                    revoked=revoked,
                )
            if isinstance(command, FetchApprovalInputs):
                tool_name, inputs = self._require_backend().approval_inputs(command.tool_run_id)
                return ApprovalInputsReceipt(
                    request_id=command.request_id,
                    detail="approval inputs",
                    tool_name=tool_name,
                    inputs=inputs,
                )
            if isinstance(command, FetchFileAccess):
                mode, revision = self._require_backend().file_access_state(
                    command.conversation_id
                )
                return FileAccessReceipt(
                    request_id=command.request_id,
                    detail="file access",
                    conversation_id=command.conversation_id,
                    mode=mode,
                    revision=revision,
                )
            if isinstance(command, SetFileAccess):
                mode, revision = self._require_backend().set_file_access(
                    command.conversation_id,
                    command.mode,
                    expected_revision=command.expected_revision,
                )
                return FileAccessReceipt(
                    request_id=command.request_id,
                    detail="file access set",
                    conversation_id=command.conversation_id,
                    mode=mode,
                    revision=revision,
                )
            if isinstance(command, FetchContextUsage):
                return ContextUsageReceipt(
                    request_id=command.request_id,
                    detail="context usage",
                    snapshot=self._require_backend().context_usage(),
                )
            if isinstance(command, CompactContext):
                changed, before_tokens, after_tokens = await self._require_backend().compact_context(
                    command.conversation_id
                )
                return ContextCompactedReceipt(
                    request_id=command.request_id,
                    detail="context compacted",
                    snapshot=self._require_backend().context_usage(),
                    changed=bool(changed),
                    before_tokens=int(before_tokens),
                    after_tokens=int(after_tokens),
                )
            if isinstance(command, SetContextAutoCompact):
                snapshot = self._require_backend().set_context_auto_compact(command.enabled)
                return ContextAutoCompactReceipt(
                    request_id=command.request_id,
                    detail="auto-compaction updated",
                    snapshot=snapshot,
                )
            if isinstance(command, SelectProvider):
                return self._select_provider(command)
            if isinstance(command, PinConversation):
                return self._pin_conversation(command)
            if isinstance(command, RequestConversationPin):
                return self._conversation_pin(command)
            if isinstance(command, SetConversationSkills):
                return self._set_conversation_skills(command)
            if isinstance(command, RequestSkillCatalog):
                return self._skill_catalog(command)
            if isinstance(command, RequestProviderCatalog):
                return self._provider_catalog(command)
            if isinstance(command, RunPrologQuery):
                solutions = await self._require_backend().query_prolog(
                    command.goal,
                    command.max_solutions,
                )
                return PrologQueryReceipt(
                    request_id=command.request_id,
                    detail=f"{len(solutions)} solutions",
                    solutions=solutions,
                )
            if isinstance(command, RequestPluginCatalog):
                return self._plugin_catalog_receipt(command)
            if isinstance(command, ImportUploadBegin):
                chunk_size = self._require_backend().import_upload_begin(
                    command.upload_id, command.name, command.size_bytes
                )
                return ImportUploadAcceptedReceipt(
                    request_id=command.request_id,
                    upload_id=command.upload_id,
                    chunk_size=chunk_size,
                )
            if isinstance(command, ImportUploadChunk):
                received_bytes = self._require_backend().import_upload_chunk(
                    command.upload_id, command.seq, command.payload
                )
                return ImportUploadChunkAcceptedReceipt(
                    request_id=command.request_id,
                    upload_id=command.upload_id,
                    seq=command.seq,
                    received_bytes=received_bytes,
                )
            if isinstance(command, ImportUploadCommit):
                received_bytes, verified = self._require_backend().import_upload_commit(
                    command.upload_id, command.sha256
                )
                return ImportUploadCommittedReceipt(
                    request_id=command.request_id,
                    upload_id=command.upload_id,
                    received_bytes=received_bytes,
                    sha256_verified=verified,
                )
            if isinstance(command, ImportUploadCancel):
                self._require_backend().import_upload_cancel(command.upload_id)
                return ImportUploadCancelledReceipt(
                    request_id=command.request_id, upload_id=command.upload_id
                )
            if isinstance(command, ImportRun):
                result = await self._require_backend().run_import(
                    command.upload_id,
                    command.provider,
                    command.dry_run,
                    command.consent,
                    command.exclude_conversation_ids,
                )
                return ImportResultReceipt(
                    request_id=command.request_id,
                    detail=str(result.get("status", "completed")),
                    result=result,
                )
            if isinstance(command, ImportForget):
                result = await self._require_backend().run_forget(
                    command.source, command.channel_id, consent=command.consent
                )
                return ImportResultReceipt(
                    request_id=command.request_id,
                    detail=str(result.get("status", "completed")),
                    result=result,
                )
            if isinstance(command, ListPeerChats):
                return self._chat_list_receipt(command)
            if isinstance(command, ReadPeerChat):
                return self._chat_record_receipt(command)
            if isinstance(command, RestartRuntime):
                return await self._restart(command)
            if isinstance(command, ShutdownRuntime):
                return await self._shutdown(command)
            raise TypeError(f"unsupported runtime command type: {type(command).__name__}")
        except UnsupportedRuntimeCommand:
            if isinstance(command, (AcquireTextContext, RevokeTextContext)):
                raise UnsupportedRuntimeCommand("text context is unavailable in this runtime backend") from None
            raise
        except Exception as error:
            if not isinstance(command, SubmitTurn):
                reason = str(error)
                if isinstance(command, RunPrologQuery):
                    reason = "Prolog query failed"
                if isinstance(command, (AcquireTextContext, RevokeTextContext)):
                    reason = "Text context update failed. Check input limits and runtime state."
                self._publisher(
                    events.RuntimeError(
                        reason=reason,
                        fatal=False,
                        label=type(command).__name__,
                    )
                )
                if isinstance(command, (AcquireTextContext, RevokeTextContext)):
                    raise RuntimeHostError(reason) from None
            raise

    def _tracing_publisher(self, publisher: Callable[[events.RuntimeEvent], None]):
        if not debug_trace.enabled():
            return publisher

        def traced(event: events.RuntimeEvent) -> None:
            publisher(event)
            try:
                self._trace_runtime_event(event)
            except Exception:
                logger.debug(
                    "runtime event trace observation failed for %s",
                    type(event).__name__,
                    exc_info=True,
                )

        return traced

    def _trace_runtime_event(self, event: events.RuntimeEvent) -> None:
        if isinstance(event, events.ToolQueued):
            self._emit_tool_trace("tool_queued", event)
        elif isinstance(event, events.ToolStarted):
            self._emit_tool_trace("tool_started", event)
            if event.tool_run_id:
                with self._trace_lock:
                    if len(self._tool_trace_starts) >= 256:
                        self._tool_trace_starts.pop(next(iter(self._tool_trace_starts)))
                    self._tool_trace_starts[event.tool_run_id] = time.monotonic()
        elif isinstance(event, events.ToolCompleted):
            duration_ms = self._take_tool_duration(event.tool_run_id)
            fields: dict[str, object] = {}
            if duration_ms is not None:
                fields["duration_ms"] = duration_ms
            self._emit_tool_trace("tool_completed", event, success=bool(event.success), **fields)
        elif isinstance(event, events.ToolFailed):
            self._emit_tool_trace("tool_failed", event)

    def _emit_tool_trace(self, event: str, event_record, **extra: object) -> None:
        fields: dict[str, object] = dict(extra)
        if event_record.tool_run_id:
            fields["tool_run_id"] = event_record.tool_run_id
        if event_record.tool_name:
            fields["tool_name"] = event_record.tool_name
        debug_trace.emit_isolated(
            event,
            trace_id=self._turn_trace_id(event_record.turn_id),
            turn_id=str(event_record.turn_id or ""),
            **fields,
        )

    def _take_tool_duration(self, tool_run_id: Optional[str]) -> Optional[float]:
        if not tool_run_id:
            return None
        with self._trace_lock:
            started = self._tool_trace_starts.pop(tool_run_id, None)
        if started is None:
            return None
        return (time.monotonic() - started) * 1000.0

    def _note_turn_trace(self, turn_id: str, trace_id: str) -> None:
        with self._trace_lock:
            if len(self._turn_trace_meta) >= 256:
                self._turn_trace_meta.pop(next(iter(self._turn_trace_meta)))
            self._turn_trace_meta[turn_id] = (trace_id, time.monotonic())

    def _take_turn_duration(self, turn_id: str) -> tuple[str, Optional[float]]:
        with self._trace_lock:
            meta = self._turn_trace_meta.pop(turn_id, None)
        if meta is None:
            return "", None
        return meta[0], (time.monotonic() - meta[1]) * 1000.0

    def _turn_trace_id(self, turn_id: Optional[str]) -> str:
        if not turn_id:
            return ""
        with self._trace_lock:
            meta = self._turn_trace_meta.get(turn_id)
        return meta[0] if meta else ""

    def _trace_backend_name(self) -> str:
        backend = self._backend
        return type(backend).__name__ if backend is not None else "unknown"

    async def _submit_turn(self, command: SubmitTurn) -> CommandReceipt:
        reply = await self._coordinator_ask(StartTurn())
        if not isinstance(reply, TurnStartedReply):
            raise RuntimeHostError(f"unexpected turn coordinator reply: {reply!r}")
        turn_id = reply.turn_id
        lease = self._new_turn_capability_lease(turn_id)
        self._note_turn_trace(turn_id, str(command.request_id or ""))
        self._publisher(
            events.TurnStarted(
                turn_id=turn_id,
                conversation_id=command.conversation_id,
                label="runtime-host",
            )
        )
        debug_trace.emit_isolated(
            "turn_started",
            trace_id=str(command.request_id or ""),
            turn_id=turn_id,
            backend=self._trace_backend_name(),
        )
        task = asyncio.create_task(
            self._run_turn(command, turn_id, lease),
            name=f"zara-turn-{turn_id}",
        )
        self._turn_tasks[turn_id] = task
        task.add_done_callback(lambda _task, tid=turn_id: self._turn_tasks.pop(tid, None))
        return CommandReceipt(request_id=command.request_id, turn_id=turn_id, detail="turn accepted")

    def _build_turn_latency_trace(self, command: SubmitTurn):
        config = self._config
        if config is None:
            try:
                from zara.config import get_config
                config = get_config()
            except Exception:
                return None
        try:
            latency_config = config.get_latency_config()
        except Exception:
            return None
        if not latency_config.get("enabled", False):
            return LatencyTrace(trace_id=command.request_id)
        return LatencyTrace(
            trace_id=command.request_id,
            sink=JSONLMetricsSink(metrics_path(latency_config)),
        )

    async def _run_turn(
        self,
        command: SubmitTurn,
        turn_id: str,
        lease: TurnCapabilityLease,
    ) -> None:
        # #656: no silent turn deaths. Every abnormal exit from the turn task
        # below carries a specific surfaced reason — the inner machinery
        # publishes its own terminal events, so this outer guard fires only
        # for escapes the inner handling cannot reach (a dead backend, a
        # broken subscriber, internal cancellations nobody commanded).
        try:
            await self._execute_turn(command, turn_id, lease)
        except asyncio.CancelledError:
            commanded = turn_id in self._commanded_cancels
            self._commanded_cancels.discard(turn_id)
            if not commanded:
                self._publisher(
                    events.TurnCancelled(
                        turn_id=turn_id,
                        conversation_id=command.conversation_id,
                        label="runtime-host",
                        reason="internal cancellation",
                    )
                )
                trace_id, _ = self._take_turn_duration(turn_id)
                debug_trace.emit_isolated(
                    "turn_cancelled",
                    trace_id=trace_id,
                    turn_id=turn_id,
                    reason_kind="internal_cancellation",
                )
                logger.warning(
                    "[RuntimeHost] turn %s died from an internal cancellation",
                    turn_id,
                )
            raise
        except Exception as error:
            reason = reason_text_for(error)
            logger.exception(
                "[RuntimeHost] turn %s task crashed without a terminal event", turn_id
            )
            trace_id, duration_ms = self._take_turn_duration(turn_id)
            debug_trace.emit_isolated(
                "turn_failed",
                trace_id=trace_id,
                turn_id=turn_id,
                reason_kind=type(error).__name__,
                duration_ms=duration_ms,
            )
            self._publisher(
                events.AgentFailed(
                    turn_id=turn_id,
                    conversation_id=command.conversation_id,
                    label="agent",
                    reason=reason,
                )
            )
        finally:
            self._release_turn_capability_lease(turn_id, lease)
            self._commanded_cancels.discard(turn_id)

    async def _execute_turn(
        self,
        command: SubmitTurn,
        turn_id: str,
        lease: TurnCapabilityLease,
    ) -> None:
        backend = self._require_backend()
        self._publisher(
            events.AgentStarted(
                turn_id=turn_id,
                conversation_id=command.conversation_id,
                label="agent",
            )
        )
        latency_trace = self._build_turn_latency_trace(command)
        try:
            with bind_turn_capability_lease(lease):
                self._require_memory_provider_ready()
                result = await backend.submit_turn(
                    command.text,
                    turn_id=turn_id,
                    conversation_id=command.conversation_id,
                    context_ids=command.context_ids,
                    latency_trace=latency_trace,
                    regenerate_of_turn=command.regenerate_of_turn,
                )
        except asyncio.CancelledError:
            raise
        except Exception as error:
            logger.exception(
                "turn %s failed: %s",
                turn_id,
                error,
            )
            trace_id, duration_ms = self._take_turn_duration(turn_id)
            if await self._turn_is_active(turn_id):
                if is_transient_provider_error(error):
                    self._publish_degraded_turn(
                        turn_id,
                        command.conversation_id,
                        error,
                        trace_id=trace_id,
                        duration_ms=duration_ms,
                    )
                else:
                    debug_trace.emit_isolated(
                        "turn_failed",
                        trace_id=trace_id,
                        turn_id=turn_id,
                        reason_kind=type(error).__name__,
                        duration_ms=duration_ms,
                    )
                    self._publisher(
                        events.AgentFailed(
                            turn_id=turn_id,
                            conversation_id=command.conversation_id,
                            label="agent",
                            reason=reason_text_for(error),
                        )
                    )
            return
        finally:
            if latency_trace is not None:
                latency_trace.flush()

        if not isinstance(result, RuntimeTurnResult):
            trace_id, duration_ms = self._take_turn_duration(turn_id)
            if await self._turn_is_active(turn_id):
                debug_trace.emit_isolated(
                    "turn_failed",
                    trace_id=trace_id,
                    turn_id=turn_id,
                    reason_kind="invalid_turn_result",
                    duration_ms=duration_ms,
                )
                self._publisher(
                    events.AgentFailed(
                        turn_id=turn_id,
                        conversation_id=command.conversation_id,
                        label="agent",
                        reason="runtime backend returned an invalid turn result",
                    )
                )
            return
        if not await self._turn_is_active(turn_id):
            logger.debug("Suppressing stale result for cancelled turn %s", turn_id)
            return

        try:
            # Linearize any backend-owned durable metadata with the same
            # Core turn lease used for capability composition. Cancellation
            # that wins first invalidates the lease, while an accepted
            # bounded commit completes before terminal presentation.
            with lease.registration():
                backend.commit_turn_result(
                    result,
                    turn_id=turn_id,
                    conversation_id=command.conversation_id,
                )
        except Exception as error:
            trace_id, duration_ms = self._take_turn_duration(turn_id)
            if await self._turn_is_active(turn_id):
                debug_trace.emit_isolated(
                    "turn_failed",
                    trace_id=trace_id,
                    turn_id=turn_id,
                    reason_kind="commit_failed",
                    duration_ms=duration_ms,
                )
                self._publisher(
                    events.AgentFailed(
                        turn_id=turn_id,
                        conversation_id=command.conversation_id,
                        label="agent",
                        reason=reason_text_for(
                            RuntimeError(f"turn result commit failed: {error}")
                        ),
                    )
                )
            return

        if result.response:
            self._publisher(
                events.ResponseText(
                    turn_id=turn_id,
                    conversation_id=command.conversation_id,
                    label="Zara",
                    text=result.response,
                    truncated=False,
                )
            )
        self._publisher(
            events.AgentCompleted(
                turn_id=turn_id,
                conversation_id=command.conversation_id,
                label="agent",
                success=True,
            )
        )
        trace_id, duration_ms = self._take_turn_duration(turn_id)
        debug_trace.emit_isolated(
            "turn_completed",
            trace_id=trace_id,
            turn_id=turn_id,
            duration_ms=duration_ms,
            steps=len(result.tool_results),
        )
        self._publisher(
            events.OutputReady(
                turn_id=turn_id,
                conversation_id=command.conversation_id,
                label="Zara",
            )
        )

    def _publish_degraded_turn(
        self,
        turn_id: str,
        conversation_id: Optional[str],
        error: Exception,
        *,
        trace_id: str = "",
        duration_ms: Optional[float] = None,
    ) -> None:
        if getattr(error, "status_code", None) == 429:
            message = PROVIDER_RATE_LIMIT_MESSAGE
        else:
            message = PROVIDER_UNAVAILABLE_MESSAGE
        logger.warning(
            "[RuntimeHost] degrading turn %s after exhausted transient "
            "provider retries (%s)",
            turn_id,
            type(error).__name__,
        )
        self._publisher(
            events.TurnDegraded(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label="agent",
                reason=_trace_reason_kind(message),
            )
        )
        self._publisher(
            events.ResponseText(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label="Zara",
                text=message,
                truncated=False,
            )
        )
        self._publisher(
            events.AgentCompleted(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label="agent",
                success=True,
            )
        )
        debug_trace.emit_isolated(
            "turn_completed",
            trace_id=trace_id,
            turn_id=turn_id,
            duration_ms=duration_ms,
            steps=0,
        )
        self._publisher(
            events.OutputReady(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label="Zara",
            )
        )

    async def _cancel_turn(self, command: CancelTurn) -> CommandReceipt:
        reply = await self._coordinator_ask(ActorCancelTurn(turn_id=command.turn_id))
        if not isinstance(reply, TurnCancelledReply):
            raise RuntimeHostError(f"unexpected turn cancellation reply: {reply!r}")
        self._commanded_cancels.add(command.turn_id)
        self._invalidate_turn_capability_lease(command.turn_id)
        task = self._turn_tasks.get(command.turn_id)
        if task is not None and not task.done():
            task.cancel()
        self._cancel_plugin_capability_turn(command.turn_id)
        if not reply.was_already_cancelled:
            self._publisher(
                events.TurnCancelled(
                    turn_id=command.turn_id,
                    label="runtime-host",
                    reason="cancel command",
                )
            )
            trace_id, _ = self._take_turn_duration(command.turn_id)
            debug_trace.emit_isolated(
                "turn_cancelled",
                trace_id=trace_id,
                turn_id=command.turn_id,
                reason_kind="cancel_command",
            )
            backend = self._backend
            if backend is not None:
                try:
                    await backend.cancel_turn(command.turn_id)
                except Exception:
                    logger.warning(
                        "Backend cancellation hook failed for turn %s",
                        command.turn_id,
                        exc_info=True,
                    )
        detail = "turn already cancelled" if reply.was_already_cancelled else "turn cancelled"
        return CommandReceipt(
            request_id=command.request_id,
            turn_id=command.turn_id,
            detail=detail,
        )

    async def _restart(self, command: RestartRuntime) -> CommandReceipt:
        self._memory_provider_ready = False
        with self._state_lock:
            self._state = RuntimeHostState.STARTING
        await self._cancel_all_turns(reason="runtime restart")
        await self._stop_subagent_manager(reason="runtime restart")
        await self._stop_background_runs(reason="runtime restart")
        await self._stop_task_runner()
        self._invalidate_all_turn_capability_leases()
        await self._stop_backend()
        if self._coordinator is not None:
            await self._coordinator_ask(Drain())
        self._clarifications.drop_all(reason=SessionCloseReason.RESTART)
        self._publisher(events.RuntimeStopped(reason=command.reason, label="runtime-host"))
        self._stop_api_service()
        await self._stop_plugins()

        try:
            await self._start_backend()
        except Exception as error:
            with self._state_lock:
                self._state = RuntimeHostState.DEGRADED
                shutdown_requests = self._take_startup_shutdown_requests_locked()
            if shutdown_requests:
                await self._complete_startup_shutdown_requests(shutdown_requests)
            raise error

        with self._state_lock:
            shutdown_requests = self._take_startup_shutdown_requests_locked()
            if not shutdown_requests:
                self._state = RuntimeHostState.RUNNING
        if shutdown_requests:
            await self._complete_startup_shutdown_requests(shutdown_requests)
            return CommandReceipt(
                request_id=command.request_id,
                detail="runtime restart interrupted by shutdown",
            )

        await self._start_api_service()
        await self._start_plugins()
        try:
            await self._bind_configured_memory_provider()
            await self._start_task_runner()
            await self._start_background_runs()
            await self._start_subagent_manager()
            finalize_tools = getattr(self._require_backend(), "finalize_tools", None)
            if callable(finalize_tools):
                await finalize_tools()
        except Exception:
            with self._state_lock:
                self._state = RuntimeHostState.DEGRADED
            raise
        self._publisher(events.RuntimeStarted(label="runtime-host"))
        return CommandReceipt(request_id=command.request_id, detail="runtime restarted")

    async def _shutdown(self, command: ShutdownRuntime) -> CommandReceipt:
        with self._state_lock:
            self._state = RuntimeHostState.STOPPING
        await self._cancel_all_turns(reason="runtime shutdown")
        await self._stop_subagent_manager(reason="runtime shutdown")
        await self._stop_background_runs(reason="runtime shutdown")
        await self._stop_task_runner()
        self._invalidate_all_turn_capability_leases()
        await self._stop_backend()
        self._clarifications.drop_all(reason=SessionCloseReason.SHUTDOWN)
        self._publisher(events.RuntimeStopped(reason=command.reason, label="runtime-host"))
        self._stop_api_service()
        await self._stop_plugins()
        await self._stop_coordinator()
        if self._async_stop is not None:
            self._async_stop.set()
        return CommandReceipt(request_id=command.request_id, detail="runtime stopped")

    async def _turn_is_active(self, turn_id: str) -> bool:
        if self._coordinator is None:
            return False
        try:
            return bool(await self._coordinator_ask(ActorEvent(turn_id=turn_id)))
        except Exception:
            return False

    async def _cancel_all_turns(self, *, reason: str) -> None:
        turn_ids = tuple(self._turn_tasks)
        self._commanded_cancels.update(turn_ids)
        for lease_turn_id in tuple(self._turn_capability_leases):
            self._invalidate_turn_capability_lease(lease_turn_id)
            self._cancel_plugin_capability_turn(lease_turn_id)
        for turn_id in turn_ids:
            try:
                reply = await self._coordinator_ask(ActorCancelTurn(turn_id=turn_id))
            except Exception:
                logger.debug("Coordinator cancellation failed for %s", turn_id, exc_info=True)
                reply = None
            task = self._turn_tasks.get(turn_id)
            if task is not None and not task.done():
                task.cancel()
            if isinstance(reply, TurnCancelledReply) and not reply.was_already_cancelled:
                self._publisher(
                    events.TurnCancelled(turn_id=turn_id, reason=reason, label="runtime-host")
                )
                trace_id, _ = self._take_turn_duration(turn_id)
                debug_trace.emit_isolated(
                    "turn_cancelled",
                    trace_id=trace_id,
                    turn_id=turn_id,
                    reason_kind=_trace_reason_kind(reason),
                )

        backend = self._backend
        if backend is not None:
            for turn_id in turn_ids:
                try:
                    await backend.cancel_turn(turn_id)
                except Exception:
                    logger.debug("Backend cancellation hook failed for %s", turn_id, exc_info=True)

        tasks = [task for task in self._turn_tasks.values() if not task.done()]
        if tasks:
            _, pending = await asyncio.wait(tasks, timeout=self._shutdown_timeout)
            for task in pending:
                task.cancel()
            if pending:
                logger.warning("%d runtime turn task(s) did not drain before timeout", len(pending))
        self._turn_tasks.clear()

    async def _stop_backend(self) -> None:
        backend = self._backend
        self._backend = None
        if backend is None:
            return
        try:
            await asyncio.wait_for(backend.stop(), timeout=self._shutdown_timeout)
        except asyncio.TimeoutError:
            logger.warning("Runtime backend stop timed out")
        except Exception:
            logger.warning("Runtime backend stop failed", exc_info=True)

    async def _stop_coordinator(self) -> None:
        coordinator = self._coordinator
        self._coordinator = None
        if coordinator is None:
            return
        try:
            await asyncio.to_thread(coordinator.ask, Drain(), timeout=self._shutdown_timeout)
        except Exception:
            logger.debug("Turn coordinator drain failed", exc_info=True)
        try:
            await asyncio.to_thread(
                coordinator.stop,
                block=True,
                timeout=self._shutdown_timeout,
            )
        except Exception:
            logger.debug("Turn coordinator stop failed", exc_info=True)

    async def _coordinator_ask(self, message):
        coordinator = self._coordinator
        if coordinator is None:
            raise RuntimeNotReady("turn coordinator is unavailable")
        return await asyncio.to_thread(
            coordinator.ask,
            message,
            timeout=self._shutdown_timeout,
        )

    def _require_backend(self) -> RuntimeBackend:
        backend = self._backend
        if backend is None:
            raise RuntimeNotReady("runtime backend is unavailable")
        return backend
