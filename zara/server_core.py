"""Long-lived Zara service lifecycle.

``zara-server`` owns process lifecycle and RuntimeHost instances. It also owns
the local-first ZARA/1 gateway lifecycle. Authentication and hard multi-user
persistence isolation remain ordered work in issues #130-#131.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import enum
import errno
import fcntl
import hashlib
import json
import logging
import os
import signal
import stat
import sys
import tempfile
import threading
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Optional

from zara.principals import PrincipalContext
from zara.runtime import bridge, events
from zara.runtime.backend import AgentRuntimeBackend, conversation_policy_fail_closed
from zara.runtime.commands import RuntimeCommand
from zara.runtime.host import RuntimeHost

logger = logging.getLogger(__name__)


def _ipc_path_limit() -> int:
    import zmq

    return int(getattr(zmq, "IPC_PATH_MAX_LEN", 0) or 0)


def _validate_ipc_endpoint(endpoint: str) -> str:
    if not endpoint.startswith("ipc://"):
        raise ValueError("TCP and non-IPC endpoints require authentication from issue #130")
    path = endpoint.removeprefix("ipc://")
    if not path:
        raise ValueError("IPC endpoint path must not be empty")
    max_len = _ipc_path_limit()
    path_bytes = os.fsencode(path)
    if max_len and len(path_bytes) > max_len:
        raise ValueError(
            f"IPC endpoint path is too long ({len(path_bytes)} bytes; maximum {max_len})"
        )
    return endpoint


def _private_ipc_fallback(runtime_dir: Path) -> Path:
    source = os.fsencode(os.fspath(runtime_dir.absolute()))
    digest = hashlib.blake2s(source, digest_size=10).hexdigest()
    parent = Path("/tmp") / f"zarathushtra-{os.getuid()}"
    parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = os.lstat(parent)
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid():
        raise ServerError(f"IPC fallback directory is not owner-private: {parent}")
    if stat.S_IMODE(info.st_mode) != 0o700:
        os.chmod(parent, 0o700)
    return parent / f"zara-server-{digest}.sock"


def default_zmq_endpoint(runtime_dir: Path | str) -> str:
    """Return a bounded owner-private local IPC endpoint for ``zara-server``."""

    runtime_path = Path(runtime_dir).expanduser()
    candidate = runtime_path / "zara-server.sock"
    max_len = _ipc_path_limit()
    if max_len and len(os.fsencode(candidate)) > max_len:
        candidate = _private_ipc_fallback(runtime_path)
    return _validate_ipc_endpoint(f"ipc://{candidate}")


class ServerError(RuntimeError):
    pass


class ServerAlreadyRunning(ServerError):
    pass


class ServerStateError(ServerError):
    pass


class PrincipalLimitExceeded(ServerError):
    pass


class PrincipalMismatch(ServerError):
    pass


class ServerState(str, enum.Enum):
    NEW = "new"
    STARTING = "starting"
    READY = "ready"
    DEGRADED = "degraded"
    STOPPING = "stopping"
    STOPPED = "stopped"
    FAILED = "failed"


@dataclass
class PrincipalRuntime:
    principal: PrincipalContext
    host: RuntimeHost
    bus: bridge.RuntimeEventBus
    startup_error: Optional[BaseException] = None

    @property
    def healthy(self) -> bool:
        return self.startup_error is None and self.host.state.value == "running"


HostFactory = Callable[[PrincipalContext, bridge.RuntimeEventBus], RuntimeHost]
GatewayFactory = Callable[..., object]


class RuntimeSupervisor:
    """Principal-explicit lifecycle authority around RuntimeHost."""

    def __init__(
        self,
        host_factory: Optional[HostFactory] = None,
        *,
        max_active_principals: int = 1,
        shutdown_timeout: float = 5.0,
        config=None,
        prolog_factory: Optional[Callable[[PrincipalContext], Any]] = None,
    ) -> None:
        if max_active_principals < 1:
            raise ValueError("max_active_principals must be at least 1")
        self._host_factory = host_factory or self._build_default_host
        self._prolog_factory = prolog_factory or self._default_prolog_factory
        self._max_active_principals = int(max_active_principals)
        self._shutdown_timeout = max(0.1, float(shutdown_timeout))
        self._config = config
        self._state = ServerState.NEW
        self._lock = threading.RLock()
        self._shutdown_lock = threading.Lock()
        self._runtimes: dict[str, PrincipalRuntime] = {}

    @property
    def state(self) -> ServerState:
        with self._lock:
            return self._state

    @property
    def principals(self) -> tuple[PrincipalContext, ...]:
        with self._lock:
            return tuple(slot.principal for slot in self._runtimes.values())

    def _build_default_host(
        self,
        principal: PrincipalContext,
        bus: bridge.RuntimeEventBus,
    ) -> RuntimeHost:
        config = self._config
        if config is None:
            from zara.config import get_config

            config = get_config()

        prolog_engine = self._prolog_factory(principal)
        router = None
        if prolog_engine is not None:
            from zara.runtime.intent_router import PrologFirstRouter
            from zara.wake_words import resolve_wake_words

            router = PrologFirstRouter(
                prolog_engine,
                wake_words=resolve_wake_words(config, prolog_engine),
                principal_id=principal.principal_id,
            )

        def manager_factory():
            from zara.agent import AgentManager

            return AgentManager(
                config=config,
                principal=principal,
                prolog_engine=prolog_engine,
            )

        backend_name = str(config.get("agent", "backend", "langgraph")).strip().lower()
        if backend_name in {"prolog_rlm", "prolog-rlm"}:
            from zara.context import ContextAttachmentStore
            from zara.runtime.prolog_rlm import PrologRLMRuntimeBackend

            endpoint = str(config.get("agent", "prolog_rlm_endpoint", "http://127.0.0.1:18765/zara-runtime/v1"))
            from zara.runtime.backend import _prolog_rlm_approval_policy

            approval_policy = _prolog_rlm_approval_policy(config)

            def backend_factory():
                read_tooling = None
                effect_journal = None
                if config.get_tool_config().get("file_tools", False):
                    from zara.agent.tools.file_access import FileAccessPolicy
                    from zara.agent.tools.file_tools import FileTooling, FileToolingConfig, resolve_writable_repo

                    alias = config.get_section("file_tools").get("repository", "default")
                    repo_root = resolve_writable_repo(prolog_engine, alias)
                    skills = prolog_engine.query_all("file_skill_resolver:resolved_tool(Skill, Tool)")
                    if not any(row.get("Tool") == "read_file" for row in skills):
                        raise RuntimeError("Prolog file read skill is unavailable")
                    file_config = config.get_file_tool_config(repo_root)
                    access = config.get_file_access_config()
                    file_access = FileAccessPolicy(
                        default_mode=access["default_mode"],
                        guest_ceiling=access["guest_ceiling"],
                        store_path=(
                            Path(config.config_dir) / "file_access_modes.json"
                            if getattr(config, "config_dir", None)
                            else None
                        ),
                    )
                    file_config["mode_provider"] = file_access.scoped_mode
                    read_tooling = FileTooling(FileToolingConfig(**file_config))
                code_config = config.get_plugin_config("code")
                if code_config.get("enabled") is True:
                    from zara.tasks.effect_journal import RepositoryEffectJournal

                    projects = code_config.get("projects")
                    if not isinstance(projects, list) or not projects or not isinstance(projects[0], str):
                        raise RuntimeError("Prolog-RLM code effect journal needs a configured repository alias")
                    effect_journal = RepositoryEffectJournal.from_alias(prolog_engine, projects[0])
                return PrologRLMRuntimeBackend(
                    endpoint,
                    principal_id=principal.principal_id,
                    principal=principal,
                    attachment_store=ContextAttachmentStore(principal=principal),
                    prolog_engine=prolog_engine,
                    file_access_policy=file_access if read_tooling is not None else None,
                    read_tooling=read_tooling,
                    host_token=os.environ.get("ZARA_RUNTIME_HOST_TOKEN") if read_tooling or effect_journal else None,
                    effect_journal=effect_journal,
                    provider=config.get_section("agent").get("prolog_rlm_provider"),
                    approval_watchdog_seconds=config.get("agent", "prolog_rlm_approval_watchdog_seconds", 120.0),
                    approval_policy=approval_policy,
                )
        else:
            backend_factory = lambda: AgentRuntimeBackend(
                manager_factory,
                router=router,
                fail_closed=conversation_policy_fail_closed(config),
            )

        conversations = None
        chat_records = None
        try:
            from zara.desktop.conversation.store import ConversationStore

            conversations = ConversationStore()
            from zara.chat_records import bind_live_chat_records

            chat_records = bind_live_chat_records(conversations)
            from zara.chat_export import bind_live_chat_export

            bind_live_chat_export(conversations, config.get_chats_config())
        except Exception as error:
            logger.warning(
                "[ServerCore] live chat records unavailable for %s: %s",
                principal.principal_id,
                error,
            )
            conversations = None
            chat_records = None

        return RuntimeHost(
            backend_factory=backend_factory,
            publisher=bus.publish,
            subscriber=bus.subscribe,
            shutdown_timeout=self._shutdown_timeout,
            plugin_paths=tuple(config.get_module_search_paths()),
            config=config,
            chat_records=chat_records,
            conversations=conversations,
        )

    @staticmethod
    def _default_prolog_factory(principal: PrincipalContext):
        from zara.prolog_engine import PrologEngine, locate_main_pl

        try:
            prolog_path = locate_main_pl()
            logger.info(
                "Loading principal Prolog engine for %s from %s",
                principal.principal_id,
                prolog_path,
            )
            return PrologEngine(prolog_path)
        except Exception as error:
            logger.error(
                "Prolog engine unavailable for principal %s; "
                "deterministic intent routing is disabled: %s. "
                "Check ~/.config/zarathushtra/config.pl and config.local.pl for "
                "facts the Prolog loader rejects; the rejected term is named in "
                "the error above. Zara keeps running without deterministic "
                "intent routing until the offending fact is fixed.",
                principal.principal_id,
                error,
            )
            return None

    @staticmethod
    def _require_principal(principal: PrincipalContext) -> PrincipalContext:
        if not isinstance(principal, PrincipalContext):
            raise TypeError("supervisor operations require PrincipalContext")
        return principal

    def start(self, principal: PrincipalContext) -> PrincipalRuntime:
        principal = self._require_principal(principal)
        with self._lock:
            if self._state not in {ServerState.NEW, ServerState.STOPPED}:
                raise ServerStateError(f"supervisor cannot start from {self._state.value}")
            self._state = ServerState.STARTING

        try:
            slot = self._open_runtime(principal)
        except BaseException:
            with self._lock:
                self._state = ServerState.FAILED
            raise

        with self._lock:
            self._state = ServerState.READY if slot.startup_error is None else ServerState.DEGRADED
        return slot

    def open_principal(self, principal: PrincipalContext) -> PrincipalRuntime:
        principal = self._require_principal(principal)
        with self._lock:
            if self._state not in {ServerState.READY, ServerState.DEGRADED}:
                raise ServerStateError(f"supervisor is not accepting principals: {self._state.value}")
        slot = self._open_runtime(principal)
        if slot.startup_error is not None:
            with self._lock:
                self._state = ServerState.DEGRADED
        return slot

    def _open_runtime(self, principal: PrincipalContext) -> PrincipalRuntime:
        with self._lock:
            existing = self._runtimes.get(principal.principal_id)
            if existing is not None:
                if existing.principal != principal:
                    raise PrincipalMismatch(
                        f"principal id {principal.principal_id!r} already has different ownership metadata"
                    )
                return existing
            if len(self._runtimes) >= self._max_active_principals:
                raise PrincipalLimitExceeded(
                    f"active principal limit is {self._max_active_principals}; hard multi-user isolation is not enabled"
                )
            if self._state is ServerState.STOPPING:
                raise ServerStateError("supervisor is stopping")
            bus = bridge.RuntimeEventBus()
            host = self._host_factory(principal, bus)
            slot = PrincipalRuntime(principal=principal, host=host, bus=bus)
            self._runtimes[principal.principal_id] = slot

        try:
            host.start().result(timeout=self._shutdown_timeout)
        except BaseException as error:
            slot.startup_error = error
            logger.warning(
                "Runtime startup degraded for principal %s: %s",
                principal.principal_id,
                error,
            )
        return slot

    def runtime(self, principal: PrincipalContext) -> PrincipalRuntime:
        principal = self._require_principal(principal)
        with self._lock:
            slot = self._runtimes.get(principal.principal_id)
            if slot is None:
                raise KeyError(principal.principal_id)
            if slot.principal != principal:
                raise PrincipalMismatch(principal.principal_id)
            return slot

    def submit(
        self,
        principal: PrincipalContext,
        command: RuntimeCommand,
    ) -> concurrent.futures.Future:
        return self.runtime(principal).host.submit(command)

    def subscribe(
        self,
        principal: PrincipalContext,
        *,
        maxsize: int = 0,
    ) -> bridge.RuntimeEventSubscription:
        return self.runtime(principal).bus.subscribe(maxsize=maxsize)

    def publish(
        self,
        principal: PrincipalContext,
        event: events.RuntimeEvent,
    ) -> bridge.EventEnvelope:
        return self.runtime(principal).bus.publish(event)

    def shutdown(self) -> bool:
        with self._shutdown_lock:
            with self._lock:
                if self._state in {ServerState.NEW, ServerState.STOPPED}:
                    self._state = ServerState.STOPPED
                    return True
                if self._state is ServerState.FAILED and not self._runtimes:
                    return False
                self._state = ServerState.STOPPING
                slots = tuple(self._runtimes.values())

            deadline = time.monotonic() + self._shutdown_timeout
            clean = True
            futures: list[tuple[PrincipalRuntime, concurrent.futures.Future]] = []

            for slot in slots:
                try:
                    futures.append(
                        (slot, slot.host.shutdown(reason="zara-server shutdown"))
                    )
                except BaseException:
                    logger.exception(
                        "Failed to request runtime shutdown for %s",
                        slot.principal.principal_id,
                    )
                    clean = False

            for slot, future in futures:
                remaining = max(0.0, deadline - time.monotonic())
                try:
                    future.result(timeout=remaining)
                except BaseException:
                    logger.exception(
                        "Runtime shutdown failed for %s",
                        slot.principal.principal_id,
                    )
                    clean = False

            for slot in slots:
                remaining = max(0.0, deadline - time.monotonic())
                slot.host.join(timeout=remaining)
                if slot.host.is_alive:
                    logger.error(
                        "Runtime host remained alive after shutdown deadline for %s",
                        slot.principal.principal_id,
                    )
                    clean = False

            with self._lock:
                self._runtimes.clear()
                self._state = ServerState.STOPPED if clean else ServerState.FAILED
            return clean


_MAX_LOCK_METADATA_BYTES = 4096


def _owner_cmdline(pid: int) -> Optional[str]:
    try:
        raw = Path(f"/proc/{pid}/cmdline").read_bytes()
    except OSError:
        return None
    parts = [part.decode("utf-8", "replace") for part in raw.split(b"\0") if part]
    if not parts:
        return None
    return " ".join(parts)


def _describe_lock_owner(path: Path) -> str:
    try:
        raw = path.read_bytes()[:_MAX_LOCK_METADATA_BYTES]
        metadata = json.loads(raw.decode("utf-8", "replace"))
        pid = int(metadata["pid"])
    except (OSError, ValueError, KeyError, TypeError):
        return f"another zara-server owns {path} (lock metadata unreadable)"

    started_ns = metadata.get("started_ns")
    try:
        started = time.strftime(
            "%Y-%m-%dT%H:%M:%SZ", time.gmtime(int(started_ns) / 1e9)
        )
    except (TypeError, ValueError, OverflowError, OSError):
        started = "unknown start time"

    description = f"another zara-server owns {path} (owner pid {pid}, started {started}"
    cmdline = _owner_cmdline(pid)
    if cmdline:
        description += f", cmd: {cmdline}"
    return description + ")"


class ServerLease:
    """Single-process ownership held by a local advisory file lock."""

    def __init__(self, runtime_dir: Optional[Path | str] = None) -> None:
        self._runtime_dir_override = None if runtime_dir is None else Path(runtime_dir)
        self._fd: Optional[int] = None
        self._path: Optional[Path] = None

    @property
    def path(self) -> Optional[Path]:
        return self._path

    @property
    def held(self) -> bool:
        return self._fd is not None

    def _runtime_dir(self) -> Path:
        if self._runtime_dir_override is not None:
            return self._runtime_dir_override.expanduser()

        xdg_runtime = os.environ.get("XDG_RUNTIME_DIR", "").strip()
        if xdg_runtime and Path(xdg_runtime).is_absolute():
            return Path(xdg_runtime) / "zarathushtra"

        fallback = Path(tempfile.gettempdir()) / f"zarathushtra-{os.getuid()}"
        logger.warning(
            "XDG_RUNTIME_DIR is unavailable; using UID-scoped fallback %s",
            fallback,
        )
        return fallback

    @staticmethod
    def _prepare_directory(path: Path) -> None:
        path.mkdir(mode=0o700, parents=True, exist_ok=True)
        info = os.lstat(path)
        if not stat.S_ISDIR(info.st_mode):
            raise ServerError(f"runtime path is not a directory: {path}")
        if info.st_uid != os.getuid():
            raise ServerError(f"runtime directory is not owned by current user: {path}")
        if stat.S_IMODE(info.st_mode) != 0o700:
            os.chmod(path, 0o700)

    def acquire(self) -> Path:
        if self._fd is not None:
            return self._path

        runtime_dir = self._runtime_dir()
        self._prepare_directory(runtime_dir)
        path = runtime_dir / "zara-server.lock"
        flags = os.O_RDWR | os.O_CREAT | os.O_CLOEXEC
        if hasattr(os, "O_NOFOLLOW"):
            flags |= os.O_NOFOLLOW
        fd = os.open(path, flags, 0o600)
        try:
            os.fchmod(fd, 0o600)
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except OSError as error:
                if error.errno in {errno.EACCES, errno.EAGAIN}:
                    raise ServerAlreadyRunning(_describe_lock_owner(path)) from error
                raise

            metadata = {
                "pid": os.getpid(),
                "started_ns": time.time_ns(),
                "executable": "zara-server",
            }
            payload = (json.dumps(metadata, sort_keys=True) + "\n").encode("utf-8")
            os.ftruncate(fd, 0)
            os.lseek(fd, 0, os.SEEK_SET)
            os.write(fd, payload)
        except BaseException:
            os.close(fd)
            raise

        self._fd = fd
        self._path = path
        return path

    def release(self) -> None:
        fd = self._fd
        self._fd = None
        if fd is None:
            return
        try:
            fcntl.flock(fd, fcntl.LOCK_UN)
        finally:
            os.close(fd)


class ZaraServer:
    """Foreground service process owning RuntimeSupervisor and ZARA/1 gateway."""

    def __init__(
        self,
        *,
        supervisor: Optional[RuntimeSupervisor] = None,
        lease: Optional[ServerLease] = None,
        runtime_dir: Optional[Path | str] = None,
        endpoint: Optional[str] = None,
        gateway_factory: Optional[GatewayFactory] = None,
        shutdown_timeout: float = 5.0,
        principal: Optional[PrincipalContext] = None,
        config=None,
    ) -> None:
        if endpoint is not None:
            if not isinstance(endpoint, str) or not endpoint.strip():
                raise ValueError("endpoint must be a non-empty string")
            endpoint = _validate_ipc_endpoint(endpoint)
        self._shutdown_timeout = max(0.1, float(shutdown_timeout))
        self._supervisor = supervisor or RuntimeSupervisor(
            shutdown_timeout=self._shutdown_timeout,
            max_active_principals=1,
            config=config,
        )
        self._lease = lease or ServerLease(runtime_dir)
        self._runtime_dir_override = None if runtime_dir is None else Path(runtime_dir).expanduser()
        self._endpoint_override = endpoint
        self._gateway_factory = gateway_factory or self._build_default_gateway
        self._gateway = None
        self._voice_ingress = None
        self._tts_bridge = None
        self._task_announcer = None
        self._voice_resets: list = []
        self._config = config
        self._principal = principal or PrincipalContext.local_owner()
        self._state = ServerState.NEW
        self._lock = threading.RLock()

    def _build_default_gateway(self, endpoint: str, *, supervisor, principal):
        from zara.voice_runtime import RuntimeVoiceIngress
        from zara.zmq_transport import ZaraZmqGateway
        from zara.runtime.tts_output import TtsOutputBridge

        voice_ingress = RuntimeVoiceIngress(supervisor, principal=principal)
        self._voice_ingress = voice_ingress

        sample_rate = self._audio_output_sample_rate()
        try:
            tts_section = self._tts_section()
            self._tts_bridge = TtsOutputBridge(
                subscription=supervisor.subscribe(principal, maxsize=256),
                publish=lambda event: supervisor.publish(principal, event),
                engine_factory=self._build_tts_engine,
                sample_rate=sample_rate,
                phrase_backlog=int(tts_section.get("phrase_backlog", 32)),
                pipeline_depth=int(tts_section.get("pipeline_depth", 2)),
            )
        except AttributeError:
            self._tts_bridge = None
        self._task_announcer = self._build_task_announcer(
            supervisor, principal, sample_rate
        )
        self._install_voice_resets()
        return ZaraZmqGateway(
            endpoint,
            supervisor=supervisor,
            principal=principal,
            voice_ingress=voice_ingress,
            audio_output_format={
                "codec": "pcm_s16le",
                "sample_rate": sample_rate,
                "channels": 1,
            },
        )

    def _audio_output_sample_rate(self) -> int:
        try:
            config = self._config
            if config is None:
                from zara.config import get_config

                config = get_config()
            section = config.get_section("daemon") or {}
            rate = int(section.get("audio_output_sample_rate", 24000))
            if rate <= 0:
                raise ValueError
            return rate
        except Exception:
            return 24000

    def _tts_section(self) -> dict:
        config = self._config
        if config is None:
            from zara.config import get_config

            config = get_config()
        try:
            return config.get_section("tts") or {}
        except Exception:
            return {}

    def _build_tts_engine(self):
        from zara.tts.engine import TTSEngine

        tts_section = self._tts_section()
        provider = str(tts_section.get("provider", "llamacpp"))
        return TTSEngine(provider=provider, config={"tts": tts_section})

    def _install_voice_resets(self) -> None:
        from zara.voice_profile import register_voice_reset, unregister_voice_reset

        for callback in self._voice_resets:
            unregister_voice_reset(callback)
        self._voice_resets = []
        if self._tts_bridge is not None:
            register_voice_reset(self._tts_bridge.reset_engine)
            self._voice_resets.append(self._tts_bridge.reset_engine)
        if self._task_announcer is not None:
            register_voice_reset(self._task_announcer.reset_engine)
            self._voice_resets.append(self._task_announcer.reset_engine)

    def _build_task_announcer(self, supervisor, principal, sample_rate):
        config = self._config
        if config is None:
            from zara.config import get_config

            config = get_config()
        tasks_section = config.get_section("tasks") or {}
        if not bool(tasks_section.get("status_announcements", True)):
            return None
        from zara.runtime.task_announcer import TaskStatusAnnouncer

        try:
            return TaskStatusAnnouncer(
                subscription=supervisor.subscribe(principal, maxsize=256),
                engine_factory=self._build_tts_engine,
                publish=lambda event: supervisor.publish(principal, event),
                sample_rate=sample_rate,
            )
        except AttributeError:
            return None

    @property
    def state(self) -> ServerState:
        with self._lock:
            return self._state

    @property
    def principal(self) -> PrincipalContext:
        return self._principal

    @property
    def supervisor(self) -> RuntimeSupervisor:
        return self._supervisor

    def _resolve_endpoint(self, lease_path: Path) -> str:
        if self._endpoint_override is not None:
            return self._endpoint_override
        runtime_dir = self._runtime_dir_override or lease_path.parent
        return default_zmq_endpoint(runtime_dir)

    def _close_voice_ingress(self) -> bool:
        voice_ingress = self._voice_ingress
        self._voice_ingress = None
        if voice_ingress is None:
            return True
        try:
            voice_ingress.close(timeout=self._shutdown_timeout)
            return True
        except BaseException:
            logger.exception("Failed to stop daemon voice ingress cleanly")
            return False

    def _close_tts_bridge(self) -> bool:
        announcer = self._task_announcer
        self._task_announcer = None
        if announcer is not None:
            try:
                announcer.stop(timeout=self._shutdown_timeout)
            except BaseException:
                logger.exception("Failed to stop task status announcer cleanly")
        bridge = self._tts_bridge
        self._tts_bridge = None
        if bridge is None:
            return True
        try:
            bridge.stop(timeout=self._shutdown_timeout)
            return True
        except BaseException:
            logger.exception("Failed to stop daemon TTS output bridge cleanly")
            return False

    def start(self) -> ServerState:
        with self._lock:
            if self._state in {ServerState.READY, ServerState.DEGRADED}:
                return self._state
            if self._state not in {ServerState.NEW, ServerState.STOPPED}:
                raise ServerStateError(f"server cannot start from {self._state.value}")
            self._state = ServerState.STARTING

        supervisor_started = False
        gateway = None
        try:
            lease_path = Path(self._lease.acquire())
            self._supervisor.start(self._principal)
            supervisor_started = True
            endpoint = self._resolve_endpoint(lease_path)
            gateway = self._gateway_factory(
                endpoint,
                supervisor=self._supervisor,
                principal=self._principal,
            )
            self._gateway = gateway
            gateway.start().result(timeout=self._shutdown_timeout)
            if self._tts_bridge is not None:
                self._tts_bridge.start()
            if self._task_announcer is not None:
                self._task_announcer.start()
            supervisor_state = self._supervisor.state
            with self._lock:
                self._state = (
                    ServerState.READY
                    if supervisor_state is ServerState.READY
                    else ServerState.DEGRADED
                )
                return self._state
        except BaseException:
            if gateway is not None:
                try:
                    gateway.close(timeout=self._shutdown_timeout)
                except BaseException:
                    logger.exception("Failed to close ZARA/1 gateway after startup failure")
            self._gateway = None
            self._close_tts_bridge()
            self._close_voice_ingress()
            if supervisor_started:
                try:
                    self._supervisor.shutdown()
                except BaseException:
                    logger.exception("Failed to rollback runtime after gateway startup failure")
            self._lease.release()
            with self._lock:
                self._state = ServerState.FAILED
            raise

    def stop(self) -> bool:
        with self._lock:
            if self._state is ServerState.STOPPED:
                return True
            if self._state is ServerState.NEW:
                self._state = ServerState.STOPPED
                self._close_tts_bridge()
                self._close_voice_ingress()
                self._lease.release()
                return True
            self._state = ServerState.STOPPING

        clean = True
        gateway = self._gateway
        self._gateway = None
        try:
            if gateway is not None:
                try:
                    gateway.close(timeout=self._shutdown_timeout)
                except BaseException:
                    logger.exception("Failed to stop ZARA/1 gateway cleanly")
                    clean = False
            clean = self._close_tts_bridge() and clean
            clean = self._close_voice_ingress() and clean
            try:
                clean = self._supervisor.shutdown() and clean
            except BaseException:
                logger.exception("Failed to stop runtime supervisor cleanly")
                clean = False
            return clean
        finally:
            self._lease.release()
            with self._lock:
                self._state = ServerState.STOPPED if clean else ServerState.FAILED

    def run(self, stop_event: threading.Event) -> int:
        self.start()
        if self.state is ServerState.DEGRADED:
            logger.warning("zara-server started in degraded state")
        try:
            stop_event.wait()
        finally:
            clean = self.stop()
        return 0 if clean else 1


def _parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="zara-server",
        description=(
            "Long-lived Zara assistant service. ZARA/1 is local IPC only until "
            "transport authentication lands in issue #130."
        ),
    )
    parser.add_argument(
        "--runtime-dir",
        help="Override the owner-private runtime directory used for the server lease",
    )
    parser.add_argument(
        "--endpoint",
        help="Override the local ipc:// ZARA/1 endpoint; TCP is disabled until authentication",
    )
    parser.add_argument(
        "--shutdown-timeout",
        type=float,
        default=5.0,
        help="Maximum seconds allowed for runtime/gateway drain and join (default: 5)",
    )
    parser.add_argument("-v", "--verbose", action="store_true")
    return parser


def main(argv: Optional[list[str]] = None) -> int:
    args = _parser().parse_args(argv)
    logging.basicConfig(
        level=logging.DEBUG if args.verbose else logging.INFO,
        format="%(asctime)s %(levelname)s %(name)s: %(message)s",
    )

    stop_event = threading.Event()

    def request_stop(_signum, _frame) -> None:
        stop_event.set()

    signal.signal(signal.SIGINT, request_stop)
    signal.signal(signal.SIGTERM, request_stop)

    server = ZaraServer(
        runtime_dir=args.runtime_dir,
        endpoint=args.endpoint,
        shutdown_timeout=args.shutdown_timeout,
    )
    try:
        return server.run(stop_event)
    except ServerAlreadyRunning as error:
        print(str(error), file=sys.stderr)
        return 2
    except KeyboardInterrupt:
        stop_event.set()
        return 0 if server.stop() else 1
    except BaseException:
        logger.exception("zara-server failed")
        server.stop()
        return 1


if __name__ == "__main__":
    raise SystemExit(main())


__all__ = [
    "GatewayFactory",
    "PrincipalContext",
    "PrincipalLimitExceeded",
    "PrincipalMismatch",
    "PrincipalRuntime",
    "RuntimeSupervisor",
    "ServerAlreadyRunning",
    "ServerError",
    "ServerLease",
    "ServerState",
    "ServerStateError",
    "ZaraServer",
    "default_zmq_endpoint",
    "main",
]
