"""Discovery and lifecycle ownership for first-party and installed plugins."""

from __future__ import annotations

import asyncio
import enum
import inspect
import logging
import threading
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Iterable, Optional, Sequence

from langchain_core.tools import BaseTool

from zara.agent.tool_cancellation import (
    _CancellationSignal,
    _bind_tool_cancellation_signal,
    _new_tool_cancellation_signal,
)
from zara.runtime import events
from zara.runtime.turn_context import TurnCapabilityLease, current_turn_capability_lease

from .api import (
    CapabilityHandle,
    PLUGIN_API_VERSION,
    PluginMetadata,
    PluginRuntime,
    RuntimeStatus,
    StartupUnavailable,
)
from .loader import iter_plugin_files, load_plugin_module

logger = logging.getLogger(__name__)

MAX_ERROR_LENGTH = 512


class PluginState(str, enum.Enum):
    INSTALLED = "installed"
    LOADED = "loaded"
    RUNNING = "running"
    UNAVAILABLE = "unavailable"
    STOPPED = "stopped"
    FAILED = "failed"
    INCOMPATIBLE = "incompatible"
    DISABLED = "disabled"


@dataclass(frozen=True)
class PluginDiagnostic:
    name: str
    version: str
    plugin_type: str
    state: PluginState
    error: str = ""
    tools: tuple[str, ...] = ()
    source: str = "user"


@dataclass
class _PluginRecord:
    path: Path
    metadata: PluginMetadata
    instance: object
    state: PluginState = PluginState.LOADED
    error: str = ""
    runtime: Optional[PluginRuntime] = None
    start_called: bool = False
    stop_called: bool = False
    tool_names: tuple[str, ...] = ()
    generation: int = 0
    active_invocations: int = 0
    source: str = "user"


@dataclass
class _CapabilityInvocation:
    caller: _PluginRecord
    target: _PluginRecord
    lease: Optional[TurnCapabilityLease]
    cancellation: _CancellationSignal
    cancelled: bool = False


def _bounded_error(error: object) -> str:
    rendered = " ".join(str(error).split())
    return rendered[:MAX_ERROR_LENGTH]


class PluginManager:
    """Discover, start, diagnose, and deterministically stop plugins."""

    def __init__(
        self,
        paths: Iterable[Path | str],
        *,
        configuration_provider: Callable[[str], dict],
        principal_id: Optional[str] = None,
        status_provider: Callable[[], RuntimeStatus],
        dispatcher,
        subscriber,
        tool_registrar: Callable[[Sequence[BaseTool]], None],
        tool_unregistrar: Callable[[Sequence[str]], None],
        publisher,
        lifecycle_timeout: float = 5.0,
        event_queue_size: int = 256,
        max_workers: int = 8,
        advice_registrar=None,
        advice_unregistrar=None,
        symbol_registrar=None,
        symbol_unregistrar=None,
        capability_approval_provider=None,
        capability_invoker=None,
    ) -> None:
        builtin_path = Path(__file__).resolve().parent / "builtin"
        discovered_paths = [builtin_path]
        discovered_paths.extend(Path(path).expanduser() for path in paths)
        self._paths = tuple(dict.fromkeys(discovered_paths))
        self._configuration_provider = configuration_provider
        self._principal_id = principal_id
        self._status_provider = status_provider
        self._dispatcher = dispatcher
        self._subscriber = subscriber
        self._tool_registrar = tool_registrar
        self._tool_unregistrar = tool_unregistrar
        self._advice_registrar = advice_registrar
        self._advice_unregistrar = advice_unregistrar
        self._symbol_registrar = symbol_registrar
        self._symbol_unregistrar = symbol_unregistrar
        self._capability_approval_provider = capability_approval_provider
        self._capability_invoker = capability_invoker
        self._publisher = publisher
        self._lifecycle_timeout = max(0.1, float(lifecycle_timeout))
        self._event_queue_size = event_queue_size
        self._max_workers = max_workers
        self._records: list[_PluginRecord] = []
        self._diagnostics: list[PluginDiagnostic] = []
        self._discovered = False
        self._started = False
        self._stopped = False
        self._next_generation = 1
        self._next_invocation_id = 1
        self._active_capability_invocations: dict[int, _CapabilityInvocation] = {}
        self._lock = threading.RLock()
        self._invocation_condition = threading.Condition(self._lock)

    def diagnostics(self) -> tuple[PluginDiagnostic, ...]:
        with self._lock:
            service_diagnostics = [
                PluginDiagnostic(
                    name=record.metadata.name,
                    version=record.metadata.version,
                    plugin_type=record.metadata.plugin_type,
                    state=record.state,
                    error=record.error,
                    tools=record.tool_names,
                    source=record.source,
                )
                for record in self._records
            ]
            return tuple(self._diagnostics + service_diagnostics)

    def _source_for(self, file_path: Path) -> str:
        return "builtin" if file_path.parent == self._paths[0] else "user"

    def discover(self) -> None:
        with self._lock:
            if self._discovered:
                return
            self._discovered = True

        names: set[str] = set()
        for file_path in iter_plugin_files(self._paths):
            try:
                module = load_plugin_module(file_path)
            except Exception as error:
                diagnostic = PluginDiagnostic(
                    name=file_path.stem,
                    version="",
                    plugin_type="unknown",
                    state=PluginState.FAILED,
                    error=_bounded_error(error),
                )
                self._append_diagnostic(diagnostic)
                self._publish_discovery_failure(diagnostic)
                continue

            factory = getattr(module, "create_plugin", None)
            if factory is None:
                if hasattr(module, "register_tools") or hasattr(module, "register_skills"):
                    self._append_diagnostic(
                        PluginDiagnostic(
                            name=file_path.stem,
                            version=str(getattr(module, "__version__", ""))[:64],
                            plugin_type="tool",
                            state=PluginState.LOADED,
                        )
                    )
                continue

            try:
                instance = factory()
                metadata = getattr(instance, "metadata", None)
                if not isinstance(metadata, PluginMetadata):
                    raise TypeError("service plugin metadata must be a PluginMetadata instance")

                default_enabled = getattr(instance, "enabled_by_default", True)
                if not isinstance(default_enabled, bool):
                    raise TypeError("enabled_by_default must be a boolean")
                configuration = self._configuration_provider(metadata.name)
                enabled = configuration.get("enabled", default_enabled)
                if not isinstance(enabled, bool):
                    raise TypeError("plugin enabled setting must be a boolean")
                if not enabled:
                    self._append_diagnostic(
                        PluginDiagnostic(
                            name=metadata.name,
                            version=metadata.version,
                            plugin_type="service",
                            state=PluginState.DISABLED,
                            source=self._source_for(file_path),
                        )
                    )
                    continue

                if metadata.name in names:
                    raise ValueError(f"duplicate service plugin name {metadata.name!r}")
                names.add(metadata.name)
                record = _PluginRecord(
                    path=file_path,
                    metadata=metadata,
                    instance=instance,
                    source=self._source_for(file_path),
                )
                if metadata.api_version != PLUGIN_API_VERSION:
                    record.state = PluginState.INCOMPATIBLE
                    record.error = _bounded_error(
                        f"plugin API {metadata.api_version!r} is incompatible "
                        f"with {PLUGIN_API_VERSION!r}"
                    )
                with self._lock:
                    self._records.append(record)
            except Exception as error:
                diagnostic = PluginDiagnostic(
                    name=file_path.stem,
                    version="",
                    plugin_type="service",
                    state=PluginState.FAILED,
                    error=_bounded_error(error),
                )
                self._append_diagnostic(diagnostic)
                self._publish_discovery_failure(diagnostic)

    async def start(self) -> None:
        with self._lock:
            if self._started:
                return
            self._started = True
            self._stopped = False
        self.discover()

        for record in tuple(self._records):
            if record.state is PluginState.INCOMPATIBLE:
                continue
            await self._start_record(record)

    async def stop(self) -> None:
        with self._lock:
            if self._stopped:
                return
            self._stopped = True
        for record in reversed(tuple(self._records)):
            await self._stop_record(record)

    def _authorize_capability(self, caller: str, capability: str) -> None:
        target = next(
            (
                record
                for record in self._records
                if capability in record.tool_names
                and record.state is PluginState.RUNNING
                and not record.stop_called
            ),
            None,
        )
        if target is not None and target.metadata.name == caller:
            return
        configuration = self._configuration_provider(caller)
        allowed = configuration.get("compose_capabilities", ())
        if not isinstance(allowed, (list, tuple)) or any(
            not isinstance(item, str) or not item for item in allowed
        ):
            raise PermissionError("calling plugin has invalid compose_capabilities policy")
        if capability not in allowed:
            raise PermissionError(
                f"calling plugin {caller!r} is not authorized for capability {capability!r}"
            )

    def _resolve_capability(
        self,
        caller_or_capability: str,
        capability: Optional[str] = None,
    ) -> Optional[CapabilityHandle]:
        approval_provider = self._capability_approval_provider
        if approval_provider is None:
            return None
        caller = None if capability is None else caller_or_capability
        capability_name = caller_or_capability if capability is None else capability
        with self._lock:
            if self._stopped:
                return None
            if caller is not None:
                caller_record = next(
                    (
                        record
                        for record in self._records
                        if record.metadata.name == caller
                        and record.state is PluginState.RUNNING
                        and not record.stop_called
                        and record.runtime is not None
                        and not record.runtime.closed
                    ),
                    None,
                )
                if caller_record is None:
                    raise RuntimeError("calling plugin is not running")
                self._authorize_capability(caller, capability_name)
            for record in self._records:
                if (
                    record.state is PluginState.RUNNING
                    and not record.stop_called
                    and capability_name in record.tool_names
                ):
                    return CapabilityHandle(
                        plugin_name=record.metadata.name,
                        capability=capability_name,
                        generation=record.generation,
                        requires_approval=bool(approval_provider(capability_name)),
                    )
        return None

    def cancel_capability_turn(self, turn_id: str) -> None:
        if not isinstance(turn_id, str) or not turn_id:
            raise ValueError("turn_id must be a non-empty string")
        with self._invocation_condition:
            for invocation in self._active_capability_invocations.values():
                lease = invocation.lease
                if lease is not None and lease.turn_id == turn_id:
                    invocation.cancelled = True
                    invocation.cancellation.cancel()

    def _invoke_capability(
        self,
        caller: str,
        handle: CapabilityHandle,
        request: dict,
    ):
        approval_provider = self._capability_approval_provider
        invoker = self._capability_invoker
        if approval_provider is None or invoker is None:
            raise RuntimeError("plugin capability composition is not available")

        lease = current_turn_capability_lease()
        caller_record = None
        target = None
        leased_records: tuple[_PluginRecord, ...] = ()
        invocation_id = 0
        invocation: Optional[_CapabilityInvocation] = None
        cancellation = _new_tool_cancellation_signal()

        def register_invocation() -> None:
            nonlocal caller_record, target, leased_records, invocation_id, invocation
            with self._invocation_condition:
                if self._stopped:
                    raise RuntimeError("plugin manager is stopping")
                caller_record = next(
                    (
                        record
                        for record in self._records
                        if record.metadata.name == caller
                        and record.state is PluginState.RUNNING
                        and not record.stop_called
                        and record.runtime is not None
                        and not record.runtime.closed
                    ),
                    None,
                )
                target = next(
                    (
                        record
                        for record in self._records
                        if record.metadata.name == handle.plugin_name
                        and record.state is PluginState.RUNNING
                        and not record.stop_called
                        and record.generation == handle.generation
                        and handle.capability in record.tool_names
                    ),
                    None,
                )
                if caller_record is None:
                    raise RuntimeError("calling plugin is not running")
                if target is None:
                    raise RuntimeError("capability handle is stale or unavailable")
                self._authorize_capability(caller, handle.capability)
                requires_approval = bool(approval_provider(handle.capability))
                if requires_approval != handle.requires_approval:
                    raise RuntimeError("capability policy changed; resolve a fresh handle")
                if requires_approval:
                    raise PermissionError(
                        "capability requires canonical interactive approval and cannot be invoked directly"
                    )

                leased_records = (
                    (caller_record,) if caller_record is target else (caller_record, target)
                )
                for record in leased_records:
                    record.active_invocations += 1
                invocation_id = self._next_invocation_id
                self._next_invocation_id += 1
                invocation = _CapabilityInvocation(
                    caller=caller_record,
                    target=target,
                    lease=lease,
                    cancellation=cancellation,
                )
                self._active_capability_invocations[invocation_id] = invocation
                self._invocation_condition.notify_all()

        if lease is None:
            register_invocation()
        else:
            with lease.registration():
                register_invocation()

        try:
            with _bind_tool_cancellation_signal(cancellation):
                result = invoker(handle.capability, request)
            if lease is not None and not lease.active:
                raise RuntimeError("composed invocation was cancelled or became stale")
            with self._invocation_condition:
                if invocation is not None and invocation.cancelled:
                    raise RuntimeError("composed invocation was cancelled or became stale")
            return result
        finally:
            with self._invocation_condition:
                self._active_capability_invocations.pop(invocation_id, None)
                for record in leased_records:
                    record.active_invocations -= 1
                self._invocation_condition.notify_all()

    async def _start_record(self, record: _PluginRecord) -> None:
        with self._lock:
            record.generation = self._next_generation
            self._next_generation += 1
        runtime = PluginRuntime(
            plugin_name=record.metadata.name,
            configuration=self._configuration_provider(record.metadata.name),
            principal_id=self._principal_id,
            status_provider=self._status_provider,
            dispatcher=self._dispatcher,
            subscriber=self._subscriber,
            failure_callback=lambda message, item=record: self._runtime_failed(item, message),
            default_event_queue_size=self._event_queue_size,
            max_workers=self._max_workers,
            worker_join_timeout=self._lifecycle_timeout,
            advice_registrar=self._advice_registrar,
            advice_unregistrar=self._advice_unregistrar,
            symbol_registrar=self._symbol_registrar,
            symbol_unregistrar=self._symbol_unregistrar,
            capability_resolver=lambda capability, caller=record.metadata.name: self._resolve_capability(
                caller, capability
            ),
            capability_invoker=self._invoke_capability,
        )
        record.runtime = runtime

        try:
            start_method = getattr(record.instance, "start", None)
            if not callable(start_method):
                raise TypeError("service plugin must define start(runtime)")
            record.start_called = True
            start_result = await self._call_lifecycle(start_method, runtime)
            if isinstance(start_result, StartupUnavailable):
                with self._lock:
                    already_failed = record.state is PluginState.FAILED
                if already_failed:
                    await self._stop_record(record, preserve_failure=True)
                else:
                    self._mark_unavailable(record, start_result.reason)
                    runtime._shutdown()
                return
            if start_result is not None:
                raise TypeError("start() must return None or StartupUnavailable")
            with self._lock:
                already_failed = record.state is PluginState.FAILED
            if already_failed:
                await self._stop_record(record, preserve_failure=True)
                return

            tools_method = getattr(record.instance, "tools", None)
            tools = (
                tuple(await self._call_plugin(tools_method))
                if callable(tools_method)
                else ()
            )
            if any(not isinstance(tool, BaseTool) for tool in tools):
                raise TypeError("service plugin tools() must return LangChain BaseTool instances")
            if tools:
                self._tool_registrar(tools)
                record.tool_names = tuple(tool.name for tool in tools)

        except Exception as error:
            self._mark_failed(record, f"startup failed: {error}")
            await self._stop_record(record, preserve_failure=True)
            return

        with self._lock:
            already_failed = record.state is PluginState.FAILED
            if not already_failed:
                record.state = PluginState.RUNNING
                record.error = ""
        if already_failed:
            await self._stop_record(record, preserve_failure=True)

    async def _stop_record(
        self,
        record: _PluginRecord,
        *,
        preserve_failure: bool = False,
    ) -> None:
        with self._invocation_condition:
            if record.stop_called or not record.start_called:
                already_stopped = True
            else:
                record.stop_called = True
                already_stopped = False

        if already_stopped:
            if record.runtime is not None:
                record.runtime._shutdown()
            self._remove_tools(record)
            return

        # Do not block the runtime/event-loop thread while an accepted synchronous
        # capability call owns this record. New invocations are rejected once
        # stop_called is set; wait only for the same bounded lifecycle deadline.
        drained = await asyncio.to_thread(self._wait_for_record_invocations, record)
        if not drained:
            self._mark_failed(
                record,
                "shutdown failed: timed out waiting for active capability invocations",
            )
            if record.runtime is not None:
                record.runtime._shutdown()
            self._remove_tools(record)
            return

        previous_failure = record.error
        stop_method = getattr(record.instance, "stop", None)
        if callable(stop_method):
            try:
                await self._call_lifecycle(stop_method)
            except Exception as error:
                self._mark_failed(record, f"shutdown failed: {error}")
                preserve_failure = True
        if record.runtime is not None:
            record.runtime._shutdown()
        self._remove_tools(record)

        with self._lock:
            if not preserve_failure and record.state is not PluginState.FAILED:
                was_unavailable = record.state is PluginState.UNAVAILABLE
                record.state = PluginState.STOPPED
                if not was_unavailable:
                    record.error = ""
            elif preserve_failure and previous_failure and not record.error:
                record.error = previous_failure

    def _wait_for_record_invocations(self, record: _PluginRecord) -> bool:
        with self._invocation_condition:
            drained = self._invocation_condition.wait_for(
                lambda: record.active_invocations == 0,
                timeout=self._lifecycle_timeout,
            )
            if drained:
                return True
            for invocation in self._active_capability_invocations.values():
                if invocation.caller is record or invocation.target is record:
                    invocation.cancelled = True
                    invocation.cancellation.cancel()
            return False

    async def _call_plugin(self, method, *args):
        if inspect.iscoroutinefunction(method):
            operation = method(*args)
        else:
            operation = asyncio.to_thread(method, *args)
        return await asyncio.wait_for(operation, timeout=self._lifecycle_timeout)

    async def _call_lifecycle(self, method, *args):
        return await self._call_plugin(method, *args)

    def _remove_tools(self, record: _PluginRecord) -> None:
        if not record.tool_names:
            return
        names = record.tool_names
        record.tool_names = ()
        try:
            self._tool_unregistrar(names)
        except Exception:
            logger.debug("Could not unregister tools for %s", record.metadata.name, exc_info=True)

    def _runtime_failed(self, record: _PluginRecord, message: str) -> None:
        self._mark_failed(record, f"runtime failed: {message}")

    def _mark_unavailable(self, record: _PluginRecord, reason: str) -> None:
        with self._lock:
            record.state = PluginState.UNAVAILABLE
            record.error = reason
        logger.info("Plugin %s is unavailable: %s", record.metadata.name, reason)

    def _mark_failed(self, record: _PluginRecord, message: str) -> None:
        bounded = _bounded_error(message)
        with self._lock:
            record.state = PluginState.FAILED
            record.error = bounded
        logger.warning("Plugin %s failed: %s", record.metadata.name, bounded)
        try:
            self._publisher(
                events.RuntimeError(
                    reason=bounded,
                    fatal=False,
                    label=f"plugin:{record.metadata.name}",
                )
            )
        except Exception:
            logger.debug("Could not publish plugin failure", exc_info=True)

    def _append_diagnostic(self, diagnostic: PluginDiagnostic) -> None:
        with self._lock:
            self._diagnostics.append(diagnostic)

    def _publish_discovery_failure(self, diagnostic: PluginDiagnostic) -> None:
        try:
            self._publisher(
                events.RuntimeError(
                    reason=diagnostic.error,
                    fatal=False,
                    label=f"plugin:{diagnostic.name}",
                )
            )
        except Exception:
            logger.debug("Could not publish plugin discovery failure", exc_info=True)


__all__ = ["PluginDiagnostic", "PluginManager", "PluginState"]
