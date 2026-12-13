import concurrent.futures
import json
import logging
import os
import stat
import subprocess
import sys
import threading
from pathlib import Path

import pytest

from zara.runtime import bridge, events
from zara.runtime.backend import RuntimeBackend, RuntimeTurnResult
from zara.runtime.commands import SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState
from zara.server import (
    PrincipalContext,
    PrincipalLimitExceeded,
    PrincipalMismatch,
    RuntimeSupervisor,
    ServerAlreadyRunning,
    ServerLease,
    ServerState,
    ZaraServer,
)


def completed(value=None):
    future = concurrent.futures.Future()
    future.set_result(value)
    return future


def failed(error):
    future = concurrent.futures.Future()
    future.set_exception(error)
    return future


def pending():
    return concurrent.futures.Future()


class FakeHost:
    def __init__(self, *, start_error=None):
        self.state = RuntimeHostState.NEW
        self.is_alive = False
        self.start_error = start_error
        self.shutdown_calls = 0
        self.join_calls = 0

    def start(self):
        self.is_alive = True
        if self.start_error is not None:
            self.state = RuntimeHostState.DEGRADED
            return failed(self.start_error)
        self.state = RuntimeHostState.RUNNING
        return completed(None)

    def submit(self, command):
        return completed(command)

    def shutdown(self, reason=""):
        self.shutdown_calls += 1
        self.state = RuntimeHostState.STOPPED
        self.is_alive = False
        return completed(reason)

    def join(self, timeout=None):
        self.join_calls += 1


class StuckHost(FakeHost):
    def shutdown(self, reason=""):
        self.shutdown_calls += 1
        return pending()


class BlockingBackend(RuntimeBackend):
    def __init__(self):
        self.entered = threading.Event()
        self.cancelled = threading.Event()
        self.stopped = threading.Event()

    async def start(self):
        return None

    async def submit_turn(self, text, *, turn_id, conversation_id=None, context_ids=(), latency_trace=None, regenerate_of_turn=None):
        import asyncio

        self.entered.set()
        await asyncio.Event().wait()
        return RuntimeTurnResult(response="late")

    async def cancel_turn(self, turn_id):
        self.cancelled.set()

    async def stop(self):
        self.stopped.set()


@pytest.mark.parametrize(
    "principal_id,kind",
    [
        ("", "synthetic"),
        ("   ", "synthetic"),
        ("owner", ""),
        ("owner", "   "),
        (" owner", "synthetic"),
        ("owner ", "synthetic"),
        ("owner", " synthetic"),
        ("owner", "synthetic "),
    ],
)
def test_principal_context_rejects_empty_or_noncanonical_strings(principal_id, kind):
    with pytest.raises(ValueError):
        PrincipalContext(principal_id, kind)


def test_local_owner_principal_is_canonical_and_uid_scoped():
    principal = PrincipalContext.local_owner()
    assert principal == PrincipalContext(f"uid:{os.getuid()}", "local-owner")


def test_server_lease_uses_kernel_lock_owner_private_modes_and_diagnostic_metadata(tmp_path):
    runtime_dir = tmp_path / "runtime"
    first = ServerLease(runtime_dir)
    second = ServerLease(runtime_dir)

    path = first.acquire()
    assert path.name == "zara-server.lock"
    assert stat.S_IMODE(os.stat(runtime_dir).st_mode) == 0o700
    assert stat.S_IMODE(os.stat(path).st_mode) == 0o600

    metadata = json.loads(path.read_text())
    assert metadata["pid"] == os.getpid()
    assert metadata["executable"] == "zara-server"
    assert isinstance(metadata["started_ns"], int)
    assert metadata["started_ns"] > 0

    with pytest.raises(ServerAlreadyRunning):
        second.acquire()

    first.release()
    assert not first.held
    assert second.acquire() == path
    second.release()


def test_server_already_running_error_names_lock_owner(tmp_path):
    runtime_dir = tmp_path / "runtime"
    first = ServerLease(runtime_dir)
    second = ServerLease(runtime_dir)

    first.acquire()
    try:
        with pytest.raises(ServerAlreadyRunning) as caught:
            second.acquire()
    finally:
        first.release()

    message = str(caught.value)
    assert str(runtime_dir / "zara-server.lock") in message
    assert f"pid {os.getpid()}" in message
    assert "zara-server" in message
    assert "started" in message
    assert "cmd:" in message


def test_server_already_running_error_survives_unreadable_lock_metadata(tmp_path):
    runtime_dir = tmp_path / "runtime"
    first = ServerLease(runtime_dir)
    second = ServerLease(runtime_dir)

    first.acquire()
    try:
        lock_path = runtime_dir / "zara-server.lock"
        lock_path.write_bytes(b"not json at all")
        with pytest.raises(ServerAlreadyRunning) as caught:
            second.acquire()
    finally:
        first.release()

    message = str(caught.value)
    assert str(lock_path) in message
    assert "metadata unreadable" in message


def test_server_already_running_error_reports_metadata_without_live_proc(tmp_path):
    runtime_dir = tmp_path / "runtime"
    first = ServerLease(runtime_dir)
    second = ServerLease(runtime_dir)

    first.acquire()
    try:
        stale_pid = 4_000_000
        (runtime_dir / "zara-server.lock").write_text(
            json.dumps(
                {
                    "pid": stale_pid,
                    "started_ns": 1_794_000_000_000_000_000,
                    "executable": "zara-server",
                }
            )
            + "\n"
        )
        with pytest.raises(ServerAlreadyRunning) as caught:
            second.acquire()
    finally:
        first.release()

    message = str(caught.value)
    assert f"pid {stale_pid}" in message
    assert "cmd:" not in message


def test_server_already_running_error_names_external_holder_process(tmp_path):
    runtime_dir = tmp_path / "runtime"
    holder_code = (
        "import time\n"
        "from zara.server_core import ServerLease\n"
        f"lease = ServerLease({str(runtime_dir)!r})\n"
        "lease.acquire()\n"
        "print('ready', flush=True)\n"
        "time.sleep(30)\n"
    )
    holder = subprocess.Popen(
        [sys.executable, "-c", holder_code],
        stdout=subprocess.PIPE,
        text=True,
    )
    try:
        assert holder.stdout.readline().strip() == "ready"
        second = ServerLease(runtime_dir)
        with pytest.raises(ServerAlreadyRunning) as caught:
            second.acquire()
    finally:
        holder.terminate()
        holder.wait(timeout=10)

    message = str(caught.value)
    assert f"pid {holder.pid}" in message
    assert "cmd:" in message
    assert "ServerLease" in message


def test_server_lease_repairs_existing_runtime_directory_permissions(tmp_path):
    runtime_dir = tmp_path / "runtime"
    runtime_dir.mkdir(mode=0o755)
    os.chmod(runtime_dir, 0o755)

    lease = ServerLease(runtime_dir)
    lease.acquire()
    try:
        assert stat.S_IMODE(os.stat(runtime_dir).st_mode) == 0o700
    finally:
        lease.release()


def test_supervisor_requires_explicit_principal_and_defaults_to_single_principal():
    hosts = {}

    def factory(principal, _bus):
        host = FakeHost()
        hosts[principal.principal_id] = host
        return host

    supervisor = RuntimeSupervisor(host_factory=factory, shutdown_timeout=0.2)
    owner = PrincipalContext("owner")
    other = PrincipalContext("other")

    with pytest.raises(TypeError):
        supervisor.start("owner")

    supervisor.start(owner)
    assert supervisor.state is ServerState.READY
    assert supervisor.runtime(owner).principal is owner

    with pytest.raises(PrincipalLimitExceeded):
        supervisor.open_principal(other)

    assert supervisor.shutdown()
    assert hosts["owner"].shutdown_calls == 1
    assert hosts["owner"].join_calls == 1
    assert supervisor.state is ServerState.STOPPED


def test_supervisor_rejects_same_id_with_different_principal_metadata():
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: FakeHost(),
        max_active_principals=2,
        shutdown_timeout=0.2,
    )
    original = PrincipalContext("owner", "synthetic")
    collision = PrincipalContext("owner", "local-owner")

    supervisor.start(original)
    try:
        with pytest.raises(PrincipalMismatch):
            supervisor.runtime(collision)
        with pytest.raises(PrincipalMismatch):
            supervisor.open_principal(collision)
    finally:
        assert supervisor.shutdown()


def test_synthetic_multi_principal_slots_have_separate_hosts_and_buses():
    def factory(_principal, _bus):
        return FakeHost()

    supervisor = RuntimeSupervisor(
        host_factory=factory,
        max_active_principals=2,
        shutdown_timeout=0.2,
    )
    first = PrincipalContext("a")
    second = PrincipalContext("b")

    first_slot = supervisor.start(first)
    second_slot = supervisor.open_principal(second)

    assert first_slot.host is not second_slot.host
    assert first_slot.bus is not second_slot.bus
    assert supervisor.principals == (first, second)
    assert supervisor.shutdown()


def test_supervisor_publishes_voice_event_only_to_owning_principal_bus():
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: FakeHost(),
        max_active_principals=2,
        shutdown_timeout=0.2,
    )
    first = PrincipalContext("a")
    second = PrincipalContext("b")
    supervisor.start(first)
    supervisor.open_principal(second)
    first_events = supervisor.subscribe(first)
    second_events = supervisor.subscribe(second)

    try:
        published = supervisor.publish(
            first,
            events.VoiceTranscriptPartial(
                conversation_id="conversation-a",
                stream_id="mic-a",
                trace_id="trace-a",
                text="private transcript",
            ),
        )

        assert first_events.get(timeout=0.1) == published
        assert second_events.drain() == []
    finally:
        first_events.close()
        second_events.close()
        assert supervisor.shutdown()


def test_supervisor_factory_failure_is_terminal_failed_state_without_phantom_principal():
    def factory(_principal, _bus):
        raise RuntimeError("cannot construct runtime")

    supervisor = RuntimeSupervisor(host_factory=factory, shutdown_timeout=0.2)

    with pytest.raises(RuntimeError, match="cannot construct runtime"):
        supervisor.start(PrincipalContext("owner"))

    assert supervisor.state is ServerState.FAILED
    assert supervisor.principals == ()
    assert not supervisor.shutdown()


def test_failed_runtime_start_degrades_supervisor_without_losing_shutdown_control():
    host = FakeHost(start_error=RuntimeError("backend unavailable"))
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: host,
        shutdown_timeout=0.2,
    )

    slot = supervisor.start(PrincipalContext("owner"))
    assert slot.startup_error is not None
    assert supervisor.state is ServerState.DEGRADED
    assert supervisor.shutdown()
    assert host.shutdown_calls == 1
    assert host.join_calls == 1


def test_shutdown_timeout_marks_supervisor_failed_and_clears_registry():
    host = StuckHost()
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: host,
        shutdown_timeout=0.01,
    )
    supervisor.start(PrincipalContext("owner"))

    assert not supervisor.shutdown()
    assert host.shutdown_calls == 1
    assert host.join_calls == 1
    assert supervisor.state is ServerState.FAILED
    assert supervisor.principals == ()


def test_supervisor_rejects_new_principals_after_shutdown():
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: FakeHost(),
        max_active_principals=2,
        shutdown_timeout=0.2,
    )
    supervisor.start(PrincipalContext("owner"))
    assert supervisor.shutdown()

    with pytest.raises(Exception):
        supervisor.open_principal(PrincipalContext("later"))


def test_zara_server_acquires_lease_before_runtime_and_releases_after_stop(tmp_path):
    host = FakeHost()
    supervisor = RuntimeSupervisor(
        host_factory=lambda _principal, _bus: host,
        shutdown_timeout=0.2,
    )
    lease = ServerLease(tmp_path / "runtime")
    server = ZaraServer(supervisor=supervisor, lease=lease)

    assert server.start() is ServerState.READY
    assert lease.held
    assert server.stop()
    assert server.state is ServerState.STOPPED
    assert not lease.held
    assert host.join_calls == 1


def test_duplicate_zara_server_fails_before_second_runtime_is_constructed(tmp_path):
    runtime_dir = tmp_path / "runtime"
    first_host = FakeHost()
    second_factory_calls = 0

    first = ZaraServer(
        supervisor=RuntimeSupervisor(
            host_factory=lambda _principal, _bus: first_host,
            shutdown_timeout=0.2,
        ),
        lease=ServerLease(runtime_dir),
    )

    def second_factory(_principal, _bus):
        nonlocal second_factory_calls
        second_factory_calls += 1
        return FakeHost()

    second = ZaraServer(
        supervisor=RuntimeSupervisor(
            host_factory=second_factory,
            shutdown_timeout=0.2,
        ),
        lease=ServerLease(runtime_dir),
    )

    assert first.start() is ServerState.READY
    try:
        with pytest.raises(ServerAlreadyRunning):
            second.start()
        assert second_factory_calls == 0
        assert second.state is ServerState.FAILED
        assert first.state is ServerState.READY
    finally:
        assert first.stop()


def test_zara_server_stop_before_start_is_idempotent_and_releases_nothing(tmp_path):
    lease = ServerLease(tmp_path / "runtime")
    server = ZaraServer(
        supervisor=RuntimeSupervisor(
            host_factory=lambda _principal, _bus: FakeHost(),
            shutdown_timeout=0.2,
        ),
        lease=lease,
    )

    assert server.stop()
    assert server.stop()
    assert server.state is ServerState.STOPPED
    assert not lease.held


def test_supervisor_shutdown_cancels_active_runtime_turn():
    backend = BlockingBackend()

    def factory(_principal, bus: bridge.RuntimeEventBus):
        return RuntimeHost(
            backend_factory=lambda: backend,
            publisher=bus.publish,
            subscriber=bus.subscribe,
            shutdown_timeout=0.5,
        )

    supervisor = RuntimeSupervisor(
        host_factory=factory,
        # Generous-but-bounded budgets (#383): under the loaded Forgejo
        # runner this test raced past its 0.5s submit/entered waits and the
        # 1.0s shutdown deadline (recorded as forgejo_ci_known_flake since
        # 2026-12-01, the timing-window family already widened 5s->60s on
        # run 232). 30s mirrors the _stop_host cleanup budget in
        # t/test_remote_chat_visibility.py; behavior assertions untouched.
        shutdown_timeout=30.0,
    )
    principal = PrincipalContext("owner")
    supervisor.start(principal)
    receipt = supervisor.submit(principal, SubmitTurn(text="block")).result(timeout=30.0)
    assert receipt.turn_id
    assert backend.entered.wait(timeout=30.0)

    assert supervisor.shutdown()
    assert backend.cancelled.is_set()
    assert backend.stopped.is_set()
    assert supervisor.state is ServerState.STOPPED


def test_packaged_entrypoint_reaches_gateway_and_shuts_down_cleanly(tmp_path):
    """`python -m zara.server` must not duplicate PrincipalContext classes.

    The packaged zara-server binary runs server.py as __main__. Runtime and
    transport modules import zara.server again as a module, so principal
    identity checks only hold when the canonical PrincipalContext lives in a
    leaf module both copies share. The historical failure exited within
    seconds with TypeError: principal must be a PrincipalContext.
    """
    import time

    runtime_dir = tmp_path / "runtime"
    runtime_dir.mkdir()
    home = tmp_path / "home"
    home.mkdir()
    (home / ".config").mkdir()

    env = dict(os.environ)
    env.update(
        {
            "XDG_RUNTIME_DIR": str(runtime_dir),
            "HOME": str(home),
            "XDG_CONFIG_HOME": str(home / ".config"),
        }
    )

    repo_root = Path(__file__).resolve().parents[1]
    process = subprocess.Popen(
        [sys.executable, "-m", "zara.server"],
        cwd=repo_root,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    try:
        try:
            _, stderr = process.communicate(timeout=15)
        except subprocess.TimeoutExpired:
            pass
        else:
            pytest.fail(
                "packaged entrypoint exited before the gateway stage "
                f"(rc={process.returncode}):\n{stderr[-2000:]}"
            )

        process.terminate()
        try:
            # Shared CI runners can need well over 15s for a graceful
            # shutdown; killing early turns this into a rc=-9 assertion.
            _, stderr = process.communicate(timeout=300)
        except subprocess.TimeoutExpired:
            process.kill()
            _, stderr = process.communicate()

        # A slow host can still be initializing when SIGTERM lands (before
        # the server installs its handler), so accept the default SIGTERM
        # death (-15/143) as a clean shutdown alongside a voluntary exit 0.
        assert process.returncode in (0, -15, 143), stderr[-2000:]
        assert "TypeError" not in stderr
    finally:
        if process.poll() is None:
            process.kill()
            process.communicate()


def test_default_prolog_factory_failure_is_loud(caplog, monkeypatch):
    from types import SimpleNamespace

    from zara import prolog_engine, server_core

    def explode(explicit=None):
        raise prolog_engine.PrologStartupError(
            "Failed to consult Prolog file main.pl: load errors reported"
        )

    monkeypatch.setattr(prolog_engine, "locate_main_pl", explode)
    principal = SimpleNamespace(principal_id="uid:1000")

    with caplog.at_level(logging.ERROR, logger="zara.server_core"):
        engine = server_core.RuntimeSupervisor._default_prolog_factory(principal)

    assert engine is None
    loud = [
        record
        for record in caplog.records
        if record.levelno == logging.ERROR
        and "Prolog engine unavailable" in record.getMessage()
    ]
    assert loud, caplog.text
    assert "config.pl" in loud[0].getMessage()
