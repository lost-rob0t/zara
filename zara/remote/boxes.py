"""Managed SSH boxes for reaching remote Zara daemons.

A box is one operator-named SSH host that runs a ZARA/1 daemon. ``BoxTunnel``
owns one long-lived ``ssh -N -L`` subprocess that forwards a loopback TCP port
to the box's daemon listener, so desktop and CLI clients reach a remote daemon
through the plain ``tcp://127.0.0.1:<port>`` endpoint they already resolve via
``zara.daemon_client``.

The tunnel provides SSH reachability ONLY. The daemon conversation itself
stays end-to-end ZARA/1 over ZeroMQ with CURVE/ZAP (see docs/server.org): the
ssh process never terminates or inspects daemon traffic, and no credentials,
keys, or passwords are stored or logged here — tunnels rely on the operator's
SSH agent and ``~/.ssh/config``.

The running-tunnel registry is process-local: a restarted Zara process knows
nothing about earlier tunnels and reconnects on demand. Free loopback ports
are reserved by binding ``127.0.0.1:0`` and releasing it; between the release
and the ssh bind another process may claim the port, which
``ExitOnForwardFailure`` plus early-exit detection turns into a clean typed
failure instead of a silently broken forward.
"""

from __future__ import annotations

import argparse
import json
import logging
import re
import socket
import subprocess
import sys
import tempfile
import threading
import time
from dataclasses import dataclass
from pathlib import Path
from typing import IO, Optional

from zara.config import ConfigError, ZaraConfig, get_config

LOG = logging.getLogger(__name__)

DEFAULT_SSH_PORT = 22
DEFAULT_REMOTE_PORT = 17865
BOX_CONNECT_TIMEOUT_SECONDS = 10.0
PROBE_INTERVAL_SECONDS = 0.1
STOP_GRACE_SECONDS = 5.0
BOX_STORE_FILE_NAME = "boxes.json"

_NAME_PATTERN = re.compile(r"[A-Za-z0-9][A-Za-z0-9._-]*")


class BoxError(RuntimeError):
    """Base error for box storage and tunnel failures."""


class BoxValidationError(BoxError):
    """A box definition failed validation or duplicated an existing name."""


class BoxTunnelError(BoxError):
    """An ssh tunnel could not be started or never became reachable."""


def _validated_token(value: object, label: str, max_length: int) -> str:
    if not isinstance(value, str):
        raise BoxValidationError(f"box {label} must be a string")
    normalized = value.strip()
    if not normalized:
        raise BoxValidationError(f"box {label} must not be empty")
    if len(normalized) > max_length:
        raise BoxValidationError(f"box {label} exceeds maximum length {max_length}")
    if any(character.isspace() for character in normalized):
        raise BoxValidationError(f"box {label} must not contain whitespace")
    if "\x00" in normalized:
        raise BoxValidationError(f"box {label} must not contain NUL")
    return normalized


def _validated_port(value: object, label: str) -> int:
    if isinstance(value, bool) or not isinstance(value, int):
        raise BoxValidationError(f"box {label} must be an integer port")
    if not 1 <= value <= 65535:
        raise BoxValidationError(f"box {label} must be between 1 and 65535")
    return value


@dataclass(frozen=True)
class Box:
    """One operator-named SSH host running a ZARA/1 daemon.

    Instances validate themselves at construction; every stored box passed
    every field check in ``__post_init__``.
    """

    name: str
    host: str
    user: Optional[str] = None
    ssh_port: int = DEFAULT_SSH_PORT
    remote_port: int = DEFAULT_REMOTE_PORT
    local_port: Optional[int] = None
    jump: Optional[str] = None

    def __post_init__(self) -> None:
        object.__setattr__(self, "name", _validated_token(self.name, "name", 64))
        if _NAME_PATTERN.fullmatch(self.name) is None:
            raise BoxValidationError(
                "box name may only contain letters, digits, '.', '_' and '-'"
            )
        object.__setattr__(self, "host", _validated_token(self.host, "host", 255))
        if self.user is not None:
            object.__setattr__(self, "user", _validated_token(self.user, "user", 128))
        object.__setattr__(self, "ssh_port", _validated_port(self.ssh_port, "ssh_port"))
        object.__setattr__(
            self, "remote_port", _validated_port(self.remote_port, "remote_port")
        )
        if self.local_port is not None:
            object.__setattr__(
                self, "local_port", _validated_port(self.local_port, "local_port")
            )
        if self.jump is not None:
            object.__setattr__(self, "jump", _validated_token(self.jump, "jump", 255))

    def to_dict(self) -> dict:
        return {
            "name": self.name,
            "host": self.host,
            "user": self.user,
            "ssh_port": self.ssh_port,
            "remote_port": self.remote_port,
            "local_port": self.local_port,
            "jump": self.jump,
        }

    @classmethod
    def from_dict(cls, data: object) -> "Box":
        if not isinstance(data, dict):
            raise BoxValidationError("box record must be a JSON object")
        missing = [key for key in ("name", "host") if key not in data]
        if missing:
            raise BoxValidationError(f"box record is missing {', '.join(missing)}")
        return cls(
            name=data["name"],
            host=data["host"],
            user=data.get("user"),
            ssh_port=data.get("ssh_port", DEFAULT_SSH_PORT),
            remote_port=data.get("remote_port", DEFAULT_REMOTE_PORT),
            local_port=data.get("local_port"),
            jump=data.get("jump"),
        )


def ssh_destination(box: Box) -> str:
    """Return the ``[user@]host`` argument ssh connects to."""
    if box.user:
        return f"{box.user}@{box.host}"
    return box.host


class BoxStore:
    """Persist named boxes as JSON under the Zara config directory."""

    def __init__(self, config_dir: Path | str) -> None:
        self.config_dir = Path(config_dir)
        self.path = self.config_dir / BOX_STORE_FILE_NAME

    @classmethod
    def for_config(cls, config: ZaraConfig) -> "BoxStore":
        return cls(Path(config.config_dir))

    def _load(self) -> dict:
        try:
            text = self.path.read_text(encoding="utf-8")
        except FileNotFoundError:
            return {}
        except OSError as error:
            raise BoxError(f"cannot read box store {self.path}: {error}") from error
        if not text.strip():
            return {}
        try:
            data = json.loads(text)
        except json.JSONDecodeError as error:
            raise BoxError(f"box store {self.path} is not valid JSON: {error}") from error
        if not isinstance(data, dict):
            raise BoxError(f"box store {self.path} must contain a JSON object")
        return data

    def _save(self, records: dict) -> None:
        try:
            self.config_dir.mkdir(parents=True, exist_ok=True)
            self.path.write_text(
                json.dumps(records, indent=2, sort_keys=True) + "\n", encoding="utf-8"
            )
        except OSError as error:
            raise BoxError(f"cannot write box store {self.path}: {error}") from error

    def add(self, box: Box) -> Box:
        records = self._load()
        if box.name in records:
            raise BoxValidationError(f"a box named '{box.name}' already exists")
        records[box.name] = box.to_dict()
        self._save(records)
        return box

    def list(self) -> list[Box]:
        records = self._load()
        return [Box.from_dict(records[name]) for name in sorted(records)]

    def get(self, name: str) -> Box:
        records = self._load()
        if name not in records:
            raise BoxError(f"no box named '{name}'")
        return Box.from_dict(records[name])

    def remove(self, name: str) -> None:
        records = self._load()
        if name not in records:
            raise BoxError(f"no box named '{name}'")
        del records[name]
        self._save(records)


class BoxTunnel:
    """Own one ``ssh -N -L`` subprocess forwarding a loopback daemon port."""

    def __init__(
        self, box: Box, local_port: int, *, ssh_executable: str = "ssh"
    ) -> None:
        self.box = box
        self.local_port = int(local_port)
        self._ssh_executable = ssh_executable
        self._process: Optional[subprocess.Popen] = None
        self._stderr: Optional[IO[bytes]] = None

    def argv(self) -> list[str]:
        forward = f"127.0.0.1:{self.local_port}:127.0.0.1:{self.box.remote_port}"
        argv = [
            self._ssh_executable,
            "-N",
            "-T",
            "-o",
            "ExitOnForwardFailure=yes",
            "-o",
            "ServerAliveInterval=15",
            "-o",
            "ServerAliveCountMax=3",
            "-L",
            forward,
        ]
        if self.box.ssh_port != DEFAULT_SSH_PORT:
            argv.extend(["-p", str(self.box.ssh_port)])
        if self.box.jump:
            argv.extend(["-J", self.box.jump])
        argv.append(ssh_destination(self.box))
        return argv

    def start(self) -> None:
        if self.is_running():
            raise BoxTunnelError(f"tunnel for box '{self.box.name}' is already running")
        self._stderr = tempfile.TemporaryFile()
        try:
            self._process = subprocess.Popen(
                self.argv(),
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=self._stderr,
            )
        except OSError as error:
            self._close_stderr()
            self._process = None
            raise BoxTunnelError(
                f"cannot start ssh for box '{self.box.name}': {error}"
            ) from error
        LOG.info(
            "[BoxTunnel] box '%s' forwarding 127.0.0.1:%d -> 127.0.0.1:%d via %s",
            self.box.name,
            self.local_port,
            self.box.remote_port,
            ssh_destination(self.box),
        )

    def is_running(self) -> bool:
        return self._process is not None and self._process.poll() is None

    def exit_status(self) -> Optional[int]:
        process = self._process
        if process is None:
            return None
        return process.poll()

    def stderr_text(self, limit: int = 400) -> str:
        if self._stderr is None:
            return ""
        try:
            self._stderr.seek(0)
            return self._stderr.read(limit).decode("utf-8", "replace").strip()
        except (OSError, ValueError):
            return ""

    def stop(self, grace: float = STOP_GRACE_SECONDS) -> None:
        process = self._process
        self._process = None
        if process is None:
            self._close_stderr()
            return
        if process.poll() is None:
            process.terminate()
            try:
                process.wait(timeout=max(grace, 0.1))
            except subprocess.TimeoutExpired:
                process.kill()
                try:
                    process.wait(timeout=max(grace, 0.1))
                except subprocess.TimeoutExpired:
                    LOG.error(
                        "[BoxTunnel] ssh for box '%s' ignored SIGKILL", self.box.name
                    )
        else:
            process.wait()
        self._close_stderr()
        LOG.info("[BoxTunnel] tunnel for box '%s' stopped", self.box.name)

    def _close_stderr(self) -> None:
        if self._stderr is not None:
            try:
                self._stderr.close()
            except OSError:
                pass
            self._stderr = None


_active_tunnels: dict[str, BoxTunnel] = {}
_registry_lock = threading.Lock()


def active_tunnel(name: str) -> Optional[BoxTunnel]:
    """Return the running tunnel for a box, or None (process-local registry)."""
    with _registry_lock:
        tunnel = _active_tunnels.get(name)
    return tunnel


def disconnect_box(name: str) -> bool:
    """Stop the running tunnel for a box; True when one was running."""
    with _registry_lock:
        tunnel = _active_tunnels.pop(name, None)
    if tunnel is None:
        LOG.info("[BoxTunnel] no running tunnel for box '%s'", name)
        return False
    tunnel.stop()
    return True


def pick_free_local_port() -> int:
    """Reserve a free loopback port by binding 127.0.0.1:0 and releasing it."""
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
        sock.bind(("127.0.0.1", 0))
        return int(sock.getsockname()[1])


def _loopback_accepts(port: int, timeout: float = 0.25) -> bool:
    try:
        with socket.create_connection(("127.0.0.1", port), timeout=timeout):
            return True
    except OSError:
        return False


def connect_box(
    store: BoxStore,
    name: str,
    *,
    probe_timeout: float = BOX_CONNECT_TIMEOUT_SECONDS,
    probe_interval: float = PROBE_INTERVAL_SECONDS,
) -> tuple[Box, str]:
    """Open one managed tunnel to a stored box and return ``(box, endpoint)``.

    Replaces any tunnel already running for the same box name. The loopback
    port comes from the box when pinned, otherwise bind-then-release picks one
    (race note in the module docstring). Raises ``BoxTunnelError`` when ssh
    exits early or the forward does not accept TCP within ``probe_timeout``
    seconds; the failed tunnel is always stopped first.
    """
    box = store.get(name)
    with _registry_lock:
        previous = _active_tunnels.pop(name, None)
    if previous is not None:
        previous.stop()
    local_port = (
        box.local_port if box.local_port is not None else pick_free_local_port()
    )
    tunnel = BoxTunnel(box, local_port)
    tunnel.start()
    deadline = time.monotonic() + max(probe_timeout, 0.0)
    while True:
        if not tunnel.is_running():
            status = tunnel.exit_status()
            detail = tunnel.stderr_text()
            tunnel.stop()
            suffix = f": {detail}" if detail else ""
            raise BoxTunnelError(
                f"ssh for box '{name}' exited with status {status} before the "
                f"forward on 127.0.0.1:{local_port} accepted connections{suffix}"
            )
        if _loopback_accepts(local_port):
            with _registry_lock:
                _active_tunnels[name] = tunnel
            return box, f"tcp://127.0.0.1:{local_port}"
        if time.monotonic() >= deadline:
            tunnel.stop()
            raise BoxTunnelError(
                f"tunnel for box '{name}' did not accept connections on "
                f"127.0.0.1:{local_port} within {probe_timeout:.1f}s"
            )
        time.sleep(probe_interval)


def _active_config(config: Optional[ZaraConfig]) -> ZaraConfig:
    return config if config is not None else get_config()


def _run_add(args: argparse.Namespace, store: BoxStore) -> int:
    try:
        box = store.add(
            Box(
                name=args.name,
                host=args.host,
                user=args.user,
                ssh_port=args.ssh_port,
                remote_port=args.remote_port,
                local_port=args.local_port,
                jump=args.jump,
            )
        )
    except BoxValidationError as error:
        print(f"Error: {error}", file=sys.stderr)
        return 2
    print(
        f"Added box '{box.name}' -> {ssh_destination(box)} "
        f"(remote port {box.remote_port})"
    )
    return 0


def _run_list(store: BoxStore) -> int:
    boxes = store.list()
    if not boxes:
        print("No boxes configured. Add one with 'zara box add NAME --host HOST'.")
        return 0
    for box in boxes:
        state = "connected" if active_tunnel(box.name) is not None else "idle"
        print(
            f"{box.name}: {ssh_destination(box)} ssh port {box.ssh_port} -> "
            f"daemon port {box.remote_port} [{state}]"
        )
    return 0


def _run_remove(args: argparse.Namespace, store: BoxStore) -> int:
    try:
        store.remove(args.name)
    except BoxError as error:
        print(f"Error: {error}", file=sys.stderr)
        return 2
    print(f"Removed box '{args.name}'.")
    return 0


def _run_connect(
    args: argparse.Namespace, store: BoxStore, config: ZaraConfig
) -> int:
    try:
        _box, endpoint = connect_box(store, args.name)
    except BoxError as error:
        print(f"Error: {error}", file=sys.stderr)
        return 2
    try:
        config.set_value("daemon", "endpoint", endpoint)
    except (ConfigError, OSError) as error:
        disconnect_box(args.name)
        print(f"Error: could not persist the daemon endpoint: {error}", file=sys.stderr)
        return 2
    LOG.info("[BoxCLI] box '%s' selected as daemon endpoint %s", args.name, endpoint)
    print(f"Tunnel for '{args.name}' is up at {endpoint}; saved as the daemon endpoint.")
    return 0


def _run_disconnect(args: argparse.Namespace, store: BoxStore) -> int:
    try:
        store.get(args.name)
    except BoxError as error:
        print(f"Error: {error}", file=sys.stderr)
        return 2
    if disconnect_box(args.name):
        print(f"Tunnel for '{args.name}' stopped.")
    else:
        print(f"No running tunnel for '{args.name}'.")
    return 0


def build_box_parser() -> argparse.ArgumentParser:
    """Build the ``zara box`` argument parser."""
    parser = argparse.ArgumentParser(
        prog="zara box",
        description="Manage SSH tunnel boxes for remote Zara daemons",
    )
    subparsers = parser.add_subparsers(dest="action", required=True)

    add_parser = subparsers.add_parser("add", help="Register a named remote daemon box")
    add_parser.add_argument("name", help="Short unique box name")
    add_parser.add_argument("--host", required=True, help="SSH hostname of the box")
    add_parser.add_argument(
        "--user", help="SSH login user; omitted uses your ssh config default"
    )
    add_parser.add_argument(
        "--ssh-port", type=int, default=DEFAULT_SSH_PORT, help="SSH port (default: 22)"
    )
    add_parser.add_argument(
        "--remote-port",
        type=int,
        default=DEFAULT_REMOTE_PORT,
        help="Daemon port on the box (default: 17865)",
    )
    add_parser.add_argument(
        "--local-port",
        type=int,
        default=None,
        help="Pin the loopback forward port; default auto-picks a free port",
    )
    add_parser.add_argument("--jump", help="Optional ssh -J jump-host spec")

    subparsers.add_parser("list", help="List stored boxes")

    remove_parser = subparsers.add_parser("remove", help="Remove a stored box")
    remove_parser.add_argument("name", help="Box name to remove")

    connect_parser = subparsers.add_parser(
        "connect", help="Open the tunnel and select it as the daemon endpoint"
    )
    connect_parser.add_argument("name", help="Box name to connect")

    disconnect_parser = subparsers.add_parser(
        "disconnect", help="Stop the running tunnel for a box"
    )
    disconnect_parser.add_argument("name", help="Box name to disconnect")

    return parser


def main(argv: Optional[list[str]] = None, *, config: Optional[ZaraConfig] = None) -> int:
    """Run ``zara box`` subcommands against the stored boxes."""
    parser = build_box_parser()
    args = parser.parse_args(argv)
    active = _active_config(config)
    store = BoxStore.for_config(active)

    if args.action == "add":
        return _run_add(args, store)
    if args.action == "list":
        return _run_list(store)
    if args.action == "remove":
        return _run_remove(args, store)
    if args.action == "connect":
        return _run_connect(args, store, active)
    if args.action == "disconnect":
        return _run_disconnect(args, store)
    parser.error(f"unknown box action {args.action!r}")
    return 2


__all__ = [
    "BOX_CONNECT_TIMEOUT_SECONDS",
    "BOX_STORE_FILE_NAME",
    "DEFAULT_REMOTE_PORT",
    "DEFAULT_SSH_PORT",
    "Box",
    "BoxError",
    "BoxStore",
    "BoxTunnel",
    "BoxTunnelError",
    "BoxValidationError",
    "active_tunnel",
    "build_box_parser",
    "connect_box",
    "disconnect_box",
    "main",
    "pick_free_local_port",
    "ssh_destination",
]
