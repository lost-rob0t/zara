"""Short-lived QR bootstrap for enrolling Zara Android clients.

The QR contains only public server identity, the reachable ZARA/1 endpoint, and
one ephemeral bearer token. Long-term client secrets are generated on Android
and never leave the device; the daemon's long-term secret never leaves its
owner-private security state.
"""

from __future__ import annotations

import argparse
import hashlib
import hmac
import io
import json
import os
import queue
import secrets
import socket
import threading
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, Optional
from urllib.parse import parse_qs, urlencode, urlparse

from zara.pairing_code import (
    PairingCodeError,
    generate_pairing_code,
    normalize_pairing_code,
)
from zara.security import SecurityRegistry

_PROTOCOL_VERSION = 1
_MAX_MESSAGE_BYTES = 4096
_MAX_CLAIM_CODE_ATTEMPTS = 3
_REQUEST_WINDOW_SECONDS = 5.0
_DEFAULT_DECISION_TIMEOUT_SECONDS = 60.0
_DEFAULT_TIMEOUT_SECONDS = 120
_WILDCARD_HOSTS = {"", "0.0.0.0", "::", "*"}
_LOOPBACK_HOSTS = {"localhost", "127.0.0.1", "::1"}
_CLIENT_KINDS = {"android", "desktop"}


class PairingError(RuntimeError):
    pass


class PairingExpired(PairingError):
    pass


class PairingCancelled(PairingError):
    pass


@dataclass
class PairingClaim:
    public_key: str
    device_id: str
    verification_code: str
    _connection: socket.socket = field(repr=False)
    _decision: queue.Queue[tuple[str, str | None]] = field(
        default_factory=lambda: queue.Queue(maxsize=1),
        repr=False,
    )


@dataclass(frozen=True)
class PairingResult:
    approved: bool
    code: str


def derive_device_id(public_key: str, client_kind: str = "android") -> str:
    normalized = SecurityRegistry._normalize_public_key(public_key)
    normalized_kind = str(client_kind).strip().lower()
    if normalized_kind not in _CLIENT_KINDS:
        raise ValueError("unsupported pairing client kind")
    digest = hashlib.sha256(normalized.encode("ascii")).hexdigest()
    return f"{normalized_kind}-{digest[:12]}"


def verification_code(token: str, public_key: str) -> str:
    if not isinstance(token, str) or not token:
        raise ValueError("pairing token must not be empty")
    normalized = SecurityRegistry._normalize_public_key(public_key)
    digest = hmac.new(
        token.encode("utf-8"),
        normalized.encode("ascii"),
        hashlib.sha256,
    ).digest()
    value = int.from_bytes(digest[:4], "big") % 1_000_000
    return f"{value:06d}"


def _encode_message(payload: object) -> bytes:
    encoded = (json.dumps(payload, sort_keys=True, separators=(",", ":")) + "\n").encode(
        "utf-8"
    )
    if len(encoded) > _MAX_MESSAGE_BYTES:
        raise PairingError("pairing message exceeds byte limit")
    return encoded


def _recv_message(connection: socket.socket) -> object:
    raw = bytearray()
    while True:
        block = connection.recv(min(1024, _MAX_MESSAGE_BYTES + 1 - len(raw)))
        if not block:
            raise PairingError("pairing connection closed before message completion")
        raw.extend(block)
        if len(raw) > _MAX_MESSAGE_BYTES:
            raise PairingError("pairing message exceeds byte limit")
        newline = raw.find(b"\n")
        if newline >= 0:
            if bytes(raw[newline + 1 :]).strip():
                raise PairingError("pairing accepts one request per connection")
            payload = bytes(raw[:newline])
            break
    try:
        value = json.loads(payload.decode("utf-8"))
    except (UnicodeError, ValueError, RecursionError) as error:
        raise PairingError("pairing request is invalid JSON") from error
    return value


def _safe_send(connection: socket.socket, payload: object) -> None:
    try:
        connection.sendall(_encode_message(payload))
    except (OSError, PairingError):
        pass


class PairingBroker:
    """Single-use pairing actor with an explicit operator approval boundary."""

    def __init__(
        self,
        *,
        endpoint: str,
        server_public_key: str,
        token: str,
        expires_at: int,
        bind_host: str = "0.0.0.0",
        bind_port: int = 0,
        decision_timeout: float = _DEFAULT_DECISION_TIMEOUT_SECONDS,
        enroll: Optional[Callable[[str, str], object]] = None,
    ) -> None:
        self.endpoint = _validate_tcp_endpoint(endpoint)
        self.server_public_key = SecurityRegistry._normalize_public_key(server_public_key)
        if not isinstance(token, str) or len(token.encode("utf-8")) < 8:
            raise ValueError("pairing token is too short")
        self.token = token
        self.expires_at = int(expires_at)
        self._decision_timeout = max(0.1, min(float(decision_timeout), 600.0))
        self._enroll = enroll or (lambda _public_key, _device_id: None)
        self._claims: queue.Queue[PairingClaim] = queue.Queue(maxsize=1)
        self._result: queue.Queue[PairingResult] = queue.Queue(maxsize=1)
        self._stop = threading.Event()
        self._claimed = threading.Event()
        self._locked = threading.Event()
        self._failed_code_attempts = 0
        self._claim_code: str | None = None
        self._listener = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        self._listener.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        self._listener.bind((bind_host, int(bind_port)))
        self._listener.listen(8)
        self._listener.settimeout(0.1)
        self._thread = threading.Thread(
            target=self._run,
            name="zara-pairing-broker",
            daemon=True,
        )
        self._thread.start()

    @property
    def address(self) -> tuple[str, int]:
        host, port = self._listener.getsockname()[:2]
        return str(host), int(port)

    def issue_claim_code(self) -> str:
        """Issue the one-time OTP claim code for this pairing session.

        The code lets a remote desktop or service pair by typing a short
        secret instead of pasting the long ``zara://pair/v1`` URI. One code
        per broker: the session itself is single-claim.
        """
        if self._claim_code is not None:
            raise PairingError("pairing claim code was already issued")
        self._claim_code = generate_pairing_code()
        return self._claim_code

    def pairing_uri(self, *, advertise_host: str) -> str:
        host = str(advertise_host).strip()
        if not host or any(character.isspace() for character in host):
            raise ValueError("advertised pairing host is invalid")
        query = urlencode(
            {
                "broker_host": host,
                "broker_port": str(self.address[1]),
                "endpoint": self.endpoint,
                "server_key": self.server_public_key,
                "token": self.token,
                "expires": str(self.expires_at),
            }
        )
        return f"zara://pair/v1?{query}"

    def wait_for_claim(self, *, stop: Optional[threading.Event] = None) -> PairingClaim:
        while True:
            remaining = self.expires_at - time.time()
            if remaining <= 0:
                raise PairingExpired("pairing session expired")
            if self._locked.is_set():
                raise PairingError("pairing session locked after repeated wrong claim codes")
            if stop is not None and stop.is_set():
                raise PairingCancelled("pairing session was cancelled")
            try:
                return self._claims.get(timeout=min(0.25, remaining))
            except queue.Empty:
                continue

    def approve(self, claim: PairingClaim) -> None:
        self._decide(claim, "approve", None)

    def reject(self, claim: PairingClaim, *, code: str = "operator_rejected") -> None:
        normalized = str(code).strip()
        if not normalized or len(normalized) > 64:
            raise ValueError("pairing rejection code is invalid")
        self._decide(claim, "reject", normalized)

    def wait_for_result(self, timeout: float = 5.0) -> PairingResult:
        try:
            return self._result.get(timeout=max(0.0, float(timeout)))
        except queue.Empty as error:
            raise PairingError("pairing broker did not finish") from error

    def close(self) -> None:
        self._stop.set()
        try:
            self._listener.close()
        except OSError:
            pass
        self._thread.join(timeout=2.0)

    def _decide(self, claim: PairingClaim, action: str, code: str | None) -> None:
        if not self._claimed.is_set():
            raise PairingError("pairing claim is not active")
        try:
            claim._decision.put_nowait((action, code))
        except queue.Full as error:
            raise PairingError("pairing claim was already decided") from error

    def _run(self) -> None:
        while not self._stop.is_set() and time.time() < self.expires_at:
            try:
                connection, _address = self._listener.accept()
            except socket.timeout:
                continue
            except OSError:
                break
            if self._handle_connection(connection):
                return
        if not self._claimed.is_set():
            self._put_result(PairingResult(False, "expired"))

    def _handle_connection(self, connection: socket.socket) -> bool:
        if self._locked.is_set():
            _safe_send(connection, {"status": "rejected", "code": "invalid_code"})
            connection.close()
            return False
        connection.settimeout(
            max(0.1, min(_REQUEST_WINDOW_SECONDS, self.expires_at - time.time()))
        )
        try:
            request = _recv_message(connection)
            if not isinstance(request, dict):
                raise PairingError("pairing request must be an object")
            fields = set(request)
            base_fields = {"version", "public_key", "client_kind"}
            if "token" in fields and "code" in fields:
                raise PairingError("pairing request must use token or code, not both")
            if not base_fields <= fields or not fields <= base_fields | {"token", "code"}:
                raise PairingError("pairing request has invalid fields")
            if request.get("version") != _PROTOCOL_VERSION:
                _safe_send(connection, {"status": "rejected", "code": "unsupported_version"})
                connection.close()
                return False
            if "code" in fields:
                supplied_code = _normalize_claim_code(request.get("code"))
                if self._claim_code is None or not hmac.compare_digest(
                    supplied_code, self._claim_code
                ):
                    self._register_wrong_claim_code()
                    _safe_send(connection, {"status": "rejected", "code": "invalid_code"})
                    connection.close()
                    return False
            else:
                token = request.get("token")
                if not isinstance(token, str) or not hmac.compare_digest(token, self.token):
                    _safe_send(connection, {"status": "rejected", "code": "invalid_token"})
                    connection.close()
                    return False
            public_key = request.get("public_key")
            if not isinstance(public_key, str):
                raise PairingError("pairing public key is invalid")
            client_kind = request.get("client_kind")
            if not isinstance(client_kind, str) or client_kind not in _CLIENT_KINDS:
                raise PairingError("pairing client kind is invalid")
            normalized_key = SecurityRegistry._normalize_public_key(public_key)
        except (OSError, PairingError, TypeError, ValueError):
            _safe_send(connection, {"status": "rejected", "code": "invalid_payload"})
            connection.close()
            return False

        device_id = derive_device_id(normalized_key, client_kind)
        code = verification_code(self.token, normalized_key)
        claim = PairingClaim(
            public_key=normalized_key,
            device_id=device_id,
            verification_code=code,
            _connection=connection,
        )
        self._claimed.set()
        _safe_send(
            connection,
            {
                "status": "pending",
                "verification_code": code,
                "device_id": device_id,
            },
        )
        self._claims.put(claim)
        self._finish_claim(claim)
        return True

    def _register_wrong_claim_code(self) -> None:
        self._failed_code_attempts += 1
        if self._failed_code_attempts >= _MAX_CLAIM_CODE_ATTEMPTS:
            self._locked.set()

    def _finish_claim(self, claim: PairingClaim) -> None:
        deadline = min(float(self.expires_at), time.time() + self._decision_timeout)
        decision: tuple[str, str | None] | None = None
        while not self._stop.is_set() and time.time() < deadline:
            try:
                decision = claim._decision.get(timeout=min(0.1, max(0.01, deadline - time.time())))
                break
            except queue.Empty:
                continue

        if decision is None:
            _safe_send(claim._connection, {"status": "rejected", "code": "expired"})
            claim._connection.close()
            self._put_result(PairingResult(False, "expired"))
            return

        action, rejection_code = decision
        if action != "approve":
            code = rejection_code or "operator_rejected"
            _safe_send(claim._connection, {"status": "rejected", "code": code})
            claim._connection.close()
            self._put_result(PairingResult(False, code))
            return

        try:
            self._enroll(claim.public_key, claim.device_id)
        except Exception:
            _safe_send(claim._connection, {"status": "rejected", "code": "enrollment_failed"})
            claim._connection.close()
            self._put_result(PairingResult(False, "enrollment_failed"))
            return

        _safe_send(
            claim._connection,
            {
                "status": "approved",
                "endpoint": self.endpoint,
                "server_key": self.server_public_key,
                "device_id": claim.device_id,
            },
        )
        claim._connection.close()
        self._put_result(PairingResult(True, "ok"))

    def _put_result(self, result: PairingResult) -> None:
        try:
            self._result.put_nowait(result)
        except queue.Full:
            pass


@dataclass(frozen=True)
class PairingClientProgress:
    verification_code: str
    device_id: str


@dataclass(frozen=True)
class PairingClientOutcome:
    endpoint: str
    device_id: str


@dataclass(frozen=True)
class PairingPayload:
    broker_host: str
    broker_port: int
    endpoint: str
    server_key: str
    token: str
    expires_at: int


def parse_pairing_uri(raw: str, *, now: int | None = None) -> PairingPayload:
    parsed = urlparse(str(raw).strip())
    if parsed.scheme.lower() != "zara" or parsed.netloc.lower() != "pair" or parsed.path != "/v1":
        raise PairingError("invalid Zara pairing URI")
    if parsed.fragment or parsed.username or parsed.password:
        raise PairingError("pairing URI has invalid extras")
    try:
        query = parse_qs(parsed.query, strict_parsing=True, keep_blank_values=True)
    except ValueError as error:
        raise PairingError("pairing URI query is malformed") from error
    required = {"broker_host", "broker_port", "endpoint", "server_key", "token", "expires"}
    if set(query) != required or any(len(values) != 1 for values in query.values()):
        raise PairingError("pairing URI fields are invalid")
    broker_host = query["broker_host"][0].strip()
    if not broker_host or len(broker_host) > 255 or any(ch.isspace() for ch in broker_host):
        raise PairingError("pairing broker host is invalid")
    try:
        broker_port = int(query["broker_port"][0])
    except ValueError as error:
        raise PairingError("pairing broker port is invalid") from error
    if not 1 <= broker_port <= 65535:
        raise PairingError("pairing broker port is invalid")
    endpoint = _validate_tcp_endpoint(query["endpoint"][0])
    server_key = SecurityRegistry._normalize_public_key(query["server_key"][0])
    token = query["token"][0]
    if not 8 <= len(token) <= 512 or any(ord(ch) < 0x20 for ch in token):
        raise PairingError("pairing token is invalid")
    try:
        expires_at = int(query["expires"][0])
    except ValueError as error:
        raise PairingError("pairing expiry is invalid") from error
    current = int(time.time()) if now is None else int(now)
    if expires_at <= current:
        raise PairingExpired("pairing URI has expired")
    if expires_at - current > 600:
        raise PairingError("pairing URI lifetime is invalid")
    return PairingPayload(
        broker_host=broker_host,
        broker_port=broker_port,
        endpoint=endpoint,
        server_key=server_key,
        token=token,
        expires_at=expires_at,
    )


def _read_client_message(stream) -> dict[str, object]:
    raw = stream.readline(_MAX_MESSAGE_BYTES + 2)
    if not raw or not raw.endswith(b"\n") or len(raw) > _MAX_MESSAGE_BYTES + 1:
        raise PairingError("pairing server response is invalid")
    try:
        payload = json.loads(raw.decode("utf-8"))
    except (UnicodeError, ValueError, RecursionError) as error:
        raise PairingError("pairing server returned invalid JSON") from error
    if not isinstance(payload, dict):
        raise PairingError("pairing server response must be an object")
    return payload


def pair_client(
    raw_uri: str,
    *,
    store=None,
    config=None,
    on_progress: Callable[[PairingClientProgress], None] | None = None,
) -> PairingClientOutcome:
    from zara.client_enrollment import ClientEnrollmentStore
    from zara.config import get_config

    payload = parse_pairing_uri(raw_uri)
    active_store = store or ClientEnrollmentStore.for_config(config or get_config())
    public_key, _secret_key = active_store.identity_or_create()
    return _pair_with_broker(
        broker_contact=(payload.broker_host, payload.broker_port),
        request={
            "version": _PROTOCOL_VERSION,
            "token": payload.token,
            "public_key": public_key,
            "client_kind": "desktop",
        },
        expected=payload,
        session_timeout=max(1.0, min(600.0, payload.expires_at - time.time())),
        active_store=active_store,
        on_progress=on_progress,
    )


def pair_client_with_code(
    server_contact: str,
    code: str,
    *,
    store=None,
    config=None,
    on_progress: Callable[[PairingClientProgress], None] | None = None,
    timeout: float = _DEFAULT_TIMEOUT_SECONDS,
) -> PairingClientOutcome:
    """Pair against a remote broker using its one-time OTP claim code."""
    from zara.client_enrollment import ClientEnrollmentStore
    from zara.config import get_config

    host, port = _parse_server_contact(server_contact)
    canonical = normalize_pairing_code(code)
    active_store = store or ClientEnrollmentStore.for_config(config or get_config())
    public_key, _secret_key = active_store.identity_or_create()
    return _pair_with_broker(
        broker_contact=(host, port),
        request={
            "version": _PROTOCOL_VERSION,
            "code": canonical,
            "public_key": public_key,
            "client_kind": "desktop",
        },
        expected=None,
        session_timeout=timeout,
        active_store=active_store,
        on_progress=on_progress,
    )


def _parse_server_contact(raw: str) -> tuple[str, int]:
    value = str(raw).strip()
    if not value:
        raise ValueError("pairing server contact must be HOST:PORT")
    if value.startswith("["):
        host, separator, rest = value[1:].partition("]")
        if not separator or not rest.startswith(":"):
            raise ValueError("pairing server contact must be HOST:PORT")
        port_text = rest[1:]
    else:
        host, separator, port_text = value.rpartition(":")
        if not separator:
            raise ValueError("pairing server contact must be HOST:PORT")
    try:
        port = int(port_text)
    except ValueError as error:
        raise ValueError("pairing server contact must be HOST:PORT") from error
    if not 1 <= port <= 65535 or not host or any(character.isspace() for character in host):
        raise ValueError("pairing server contact must be HOST:PORT")
    return host, port


def _pair_with_broker(
    broker_contact: tuple[str, int],
    request: dict[str, object],
    *,
    expected: PairingPayload | None,
    session_timeout: float,
    active_store,
    on_progress: Callable[[PairingClientProgress], None] | None,
) -> PairingClientOutcome:
    timeout = max(1.0, min(600.0, float(session_timeout)))
    try:
        connection = socket.create_connection(broker_contact, timeout=min(5.0, timeout))
    except OSError as error:
        raise PairingError("could not reach pairing broker") from error
    try:
        connection.settimeout(timeout)
        stream = connection.makefile("rwb", buffering=0)
        try:
            stream.write(_encode_message(request))
            pending = _read_client_message(stream)
            if pending.get("status") != "pending":
                raise PairingError(f"pairing rejected: {pending.get('code', 'protocol_failure')}")
            if set(pending) != {"status", "verification_code", "device_id"}:
                raise PairingError("pairing pending response has invalid fields")
            server_code = str(pending["verification_code"])
            server_device_id = str(pending["device_id"])
            if expected is not None:
                public_key = str(request["public_key"])
                if server_code != verification_code(expected.token, public_key) or (
                    server_device_id != derive_device_id(public_key, "desktop")
                ):
                    raise PairingError("pairing verification response did not match this desktop")
            if on_progress is not None:
                on_progress(
                    PairingClientProgress(
                        verification_code=server_code,
                        device_id=server_device_id,
                    )
                )
            final = _read_client_message(stream)
            if final.get("status") != "approved":
                raise PairingError(f"pairing rejected: {final.get('code', 'protocol_failure')}")
            if set(final) != {"status", "endpoint", "server_key", "device_id"}:
                raise PairingError("pairing approval response has invalid fields")
            endpoint = _validate_tcp_endpoint(str(final["endpoint"]))
            server_key = SecurityRegistry._normalize_public_key(str(final["server_key"]))
            if final.get("device_id") != server_device_id:
                raise PairingError("pairing approval did not match the claimed device")
            if expected is not None and (
                endpoint != expected.endpoint or server_key != expected.server_key
            ):
                raise PairingError("pairing approval did not match the selected server")
            active_store.complete_pairing(endpoint=endpoint, server_public_key=server_key)
            return PairingClientOutcome(endpoint, str(final["device_id"]))
        finally:
            stream.close()
    except OSError as error:
        raise PairingError("pairing connection failed") from error
    finally:
        connection.close()


def pair_client_main(argv: Optional[list[str]] = None, *, config=None) -> int:
    parser = argparse.ArgumentParser(
        prog="zara pair-client",
        description="Enroll this desktop Zara client with a server pairing URI or OTP code.",
    )
    parser.add_argument("uri", nargs="?", help="zara://pair/v1 URI from the server")
    parser.add_argument("--code", help="16-letter pairing code shown by 'zara pair code'")
    parser.add_argument("--server", help="pairing broker contact HOST:PORT used with --code")
    args = parser.parse_args(argv)

    if (args.code or args.server) and args.uri:
        parser.error("give either a URI or --code with --server, not both")
    if bool(args.code) != bool(args.server):
        parser.error("--code and --server must be used together")
    if not args.uri and not args.code:
        parser.error("provide a zara://pair/v1 URI or --code with --server")

    try:
        if args.code:
            outcome = pair_client_with_code(
                args.server,
                args.code,
                config=config,
                on_progress=lambda progress: print(
                    f"Verification code: {progress.verification_code}\n"
                    f"Device: {progress.device_id}\n"
                    "Confirm the same code on the server."
                ),
            )
        else:
            outcome = pair_client(
                args.uri,
                config=config,
                on_progress=lambda progress: print(
                    f"Verification code: {progress.verification_code}\n"
                    f"Device: {progress.device_id}\n"
                    "Confirm the same code on the server."
                ),
            )
    except (OSError, PairingError, TypeError, ValueError) as error:
        print(f"Pairing failed: {error}", file=os.sys.stderr)
        return 2
    print(f"Paired {outcome.device_id}. Zara will now use {outcome.endpoint}.")
    return 0


def _normalize_claim_code(value: object) -> str:
    try:
        return normalize_pairing_code(value if isinstance(value, str) else "")
    except PairingCodeError as error:
        raise PairingError("pairing claim code is invalid") from error


def _validate_tcp_endpoint(endpoint: str) -> str:
    value = str(endpoint).strip()
    parsed = urlparse(value)
    if parsed.scheme != "tcp" or not parsed.hostname or parsed.port is None:
        raise ValueError("pairing requires a tcp://HOST:PORT Zara endpoint")
    if parsed.username is not None or parsed.password is not None:
        raise ValueError("pairing endpoint must not contain user information")
    if parsed.path not in ("", "/") or parsed.query or parsed.fragment:
        raise ValueError("pairing endpoint must be a bare tcp://HOST:PORT origin")
    return value.rstrip("/")


@dataclass(frozen=True)
class PairingHostPlan:
    """Everything a pairing host needs before opening a broker session."""

    endpoint: str
    advertise_host: str
    bind_host: str
    server_public_key: str
    security_dir: Path
    control_socket_path: Path


def plan_host_pairing(
    config=None,
    *,
    endpoint: Optional[str] = None,
    advertise_host: Optional[str] = None,
    security_dir: Optional[str] = None,
) -> PairingHostPlan:
    """Resolve the host-side pairing prerequisites shared by CLI and desktop.

    Raises the underlying ``SecurityAdminError`` when the daemon's owner-local
    control plane is not live, so callers can surface one actionable message.
    """
    from zara.daemon_client import resolve_daemon_endpoint
    from zara.security_admin import SecurityAdminClient
    from zara.security_state import PersistentSecurityState

    resolved = _validate_tcp_endpoint(resolve_daemon_endpoint(config, explicit=endpoint))
    host = str(advertise_host or _endpoint_host(resolved)).strip()
    if not host:
        host = _local_route_address()
    directory = security_directory(config, security_dir)
    state = PersistentSecurityState(directory)
    control_socket_path = _live_owner_control_socket(config, security_dir)
    SecurityAdminClient(control_socket_path).request("list")
    return PairingHostPlan(
        endpoint=_endpoint_with_host(resolved, host),
        advertise_host=host,
        bind_host="0.0.0.0",
        server_public_key=state.server_public_key(),
        security_dir=directory,
        control_socket_path=control_socket_path,
    )


def _live_owner_control_socket(config, security_dir: str | None) -> Path:
    """Return the live owner-local admin socket: security-dir first, then the
    runtime-lease gateway location used by ``--remote-endpoint`` daemons."""
    from zara.server import default_control_socket_path
    from zara.security_admin import SecurityAdminClient, SecurityAdminError
    from zara.security_state import PersistentSecurityState

    candidates = [
        PersistentSecurityState(security_directory(config, security_dir)).control_socket_path,
        default_control_socket_path(),
    ]
    for path in candidates:
        try:
            SecurityAdminClient(path).request("list")
        except SecurityAdminError:
            continue
        return path
    raise SecurityAdminError("security admin endpoint is not running")


def ensure_local_pairing(config=None):
    """Self-enroll a same-host desktop or service through the owner trust boundary.

    A local client never runs the pairing ceremony: when the daemon endpoint is
    owner-local (private IPC or loopback TCP) and the daemon's owner-local admin
    control socket is live, this process is already inside the same owner trust
    boundary that socket guards, so it enrolls its own CURVE identity directly.
    A daemon on a remote host keeps the manual QR / OTP code / URI ceremony.
    """
    from zara.client_enrollment import ClientEnrollmentStore
    from zara.daemon_client import resolve_daemon_endpoint
    from zara.security_admin import SecurityAdminClient, SecurityAdminError
    from zara.security_state import PersistentSecurityState, SecurityStateError

    endpoint = str(resolve_daemon_endpoint(config)).strip()
    if not _endpoint_is_owner_local(endpoint):
        return None
    if getattr(config, "config_dir", None) is None:
        return None
    store = ClientEnrollmentStore.for_config(config)
    if store.ready_profile() is not None:
        return None
    try:
        control_socket_path = _live_owner_control_socket(config, None)
        server_key = PersistentSecurityState(security_directory(config, None)).server_public_key()
    except (SecurityAdminError, SecurityStateError, OSError):
        return None
    public_key, _secret_key = store.identity_or_create()
    device_id = derive_device_id(public_key, "desktop")
    try:
        SecurityAdminClient(control_socket_path).request(
            "enroll", public_key=public_key, device_id=device_id
        )
    except SecurityAdminError:
        return None
    return store.complete_pairing(endpoint=endpoint, server_public_key=server_key)


def _endpoint_is_owner_local(endpoint: str) -> bool:
    parsed = urlparse(endpoint)
    if parsed.scheme == "ipc":
        return True
    if parsed.scheme == "tcp":
        return (parsed.hostname or "").lower() in _LOOPBACK_HOSTS
    return False


def security_directory(config, explicit: str | None) -> Path:
    if explicit:
        return Path(explicit).expanduser()
    environment = os.getenv("ZARA_SECURITY_DIR", "").strip()
    if environment:
        return Path(environment).expanduser()
    if config is not None:
        section = config.get_section("daemon") or {}
        if isinstance(section, dict):
            configured = str(section.get("security_dir") or "").strip()
            if configured:
                return Path(configured).expanduser()
    state_home = os.getenv("XDG_STATE_HOME", "").strip()
    base = Path(state_home).expanduser() if state_home else Path.home() / ".local" / "state"
    return base / "zarathushtra" / "security"


def _endpoint_host(endpoint: str) -> str:
    parsed = urlparse(endpoint)
    host = parsed.hostname or ""
    if host in _WILDCARD_HOSTS or host in _LOOPBACK_HOSTS:
        return ""
    return host


def _endpoint_with_host(endpoint: str, host: str) -> str:
    parsed = urlparse(endpoint)
    port = parsed.port
    if port is None:
        raise ValueError("pairing endpoint has no port")
    formatted = f"[{host}]" if ":" in host and not host.startswith("[") else host
    return f"tcp://{formatted}:{port}"


def _local_route_address() -> str:
    probe = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    try:
        probe.connect(("192.0.2.1", 9))
        address = str(probe.getsockname()[0])
    except OSError as error:
        raise PairingError("could not determine a reachable local address; use --advertise-host") from error
    finally:
        probe.close()
    if address in _LOOPBACK_HOSTS or address in _WILDCARD_HOSTS:
        raise PairingError("could not determine a reachable local address; use --advertise-host")
    return address


_PAIR_MODES = ("qr", "code", "desktop")


def _split_pair_mode(argv: Optional[list[str]]) -> tuple[str, list[str]]:
    arguments = list(argv or [])
    if arguments and arguments[0] in _PAIR_MODES:
        return arguments[0], arguments[1:]
    return "qr", arguments


def _render_pairing_qr(uri: str) -> str | None:
    """Render the bootstrap URI as terminal QR art via the shared qrcode package."""
    try:
        import qrcode
    except ImportError:
        return None
    buffer = io.StringIO()
    code = qrcode.QRCode(border=2)
    code.add_data(uri)
    code.make(fit=True)
    code.print_ascii(out=buffer, invert=False)
    return buffer.getvalue()


def _pairing_announcement(
    mode: str,
    uri: str,
    code: str,
    contact: str,
    qr_text: str | None,
) -> list[str]:
    if mode == "code":
        return [
            "Pair a remote device without a URI - run this on the device:",
            f"  zara pair-client --server {contact} --code {code}",
            "Or enter these in Zara Android > Settings > Connection:",
            f"  Server: {contact}",
            f"  Code:   {code}",
        ]
    if mode == "desktop":
        return [
            "Paste this URI into Zara Desktop or any Zara service:",
            uri,
            "Or pair by code instead of pasting the URI:",
            f"  zara pair-client --server {contact} --code {code}",
        ]
    lines = ["Scan this with Zara Android, or paste the URI into Zara Desktop:"]
    if qr_text:
        lines.append(qr_text)
    lines.append(uri)
    return lines


def _fingerprint(public_key: str) -> str:
    return hashlib.sha256(public_key.encode("ascii")).hexdigest()[:16]


def main(argv: Optional[list[str]] = None, *, config=None) -> int:
    mode, rest = _split_pair_mode(argv)
    parser = argparse.ArgumentParser(
        prog="zara pair",
        description="Pair one Zara client with the running secure Zara daemon.",
    )
    parser.add_argument("--endpoint", help="Reachable tcp:// Zara endpoint to store on clients")
    parser.add_argument("--security-dir", help="Override Zara's owner-private security directory")
    parser.add_argument("--advertise-host", help="Host/IP the pairing device can reach")
    parser.add_argument("--bind-host", default="0.0.0.0", help=argparse.SUPPRESS)
    parser.add_argument(
        "--pairing-port",
        type=int,
        default=None,
        help="Broker port for 'code' mode (default: endpoint port + 1)",
    )
    parser.add_argument("--timeout", type=int, default=_DEFAULT_TIMEOUT_SECONDS)
    args = parser.parse_args(rest)

    if args.timeout < 15 or args.timeout > 600:
        parser.error("--timeout must be between 15 and 600 seconds")
    if args.pairing_port is not None and not 1 <= args.pairing_port <= 65535:
        parser.error("--pairing-port must be between 1 and 65535")

    from zara.security_admin import SecurityAdminClient, SecurityAdminError
    from zara.security_state import SecurityStateError

    try:
        plan = plan_host_pairing(
            config,
            endpoint=args.endpoint,
            advertise_host=args.advertise_host,
            security_dir=args.security_dir,
        )
    except (OSError, PairingError, SecurityAdminError, SecurityStateError, TypeError, ValueError) as error:
        print(f"Pairing unavailable: {error}", file=os.sys.stderr)
        return 2

    token = secrets.token_urlsafe(32)
    expires_at = int(time.time()) + args.timeout
    admin = SecurityAdminClient(plan.control_socket_path)

    def enroll(public_key: str, device_id: str) -> object:
        return admin.request("enroll", public_key=public_key, device_id=device_id)

    bind_port = 0
    if mode == "code":
        bind_port = args.pairing_port or urlparse(plan.endpoint).port + 1
    try:
        broker = PairingBroker(
            endpoint=plan.endpoint,
            server_public_key=plan.server_public_key,
            token=token,
            expires_at=expires_at,
            bind_host=args.bind_host,
            bind_port=bind_port,
            enroll=enroll,
        )
    except (OSError, TypeError, ValueError) as error:
        print(f"Pairing unavailable: {error}", file=os.sys.stderr)
        return 2

    try:
        uri = broker.pairing_uri(advertise_host=plan.advertise_host)
        code = broker.issue_claim_code()
        contact = f"{plan.advertise_host}:{broker.address[1]}"
        qr_text = _render_pairing_qr(uri) if mode == "qr" else None
        for line in _pairing_announcement(mode, uri, code, contact, qr_text):
            print(line)
        print()
        print(f"Pairing expires in {args.timeout} seconds.")
        print("Waiting for Zara client...")

        claim = broker.wait_for_claim()
        print()
        print(f"Client device: {claim.device_id}")
        print(f"Client fingerprint: {_fingerprint(claim.public_key)}")
        print(f"Verification code: {claim.verification_code}")
        print("Confirm that the client shows the same six-digit code.")
        try:
            approved = input("Approve this device? [y/N] ").strip().lower() in {"y", "yes"}
        except EOFError:
            approved = False

        if approved:
            broker.approve(claim)
        else:
            broker.reject(claim)
        result = broker.wait_for_result(timeout=5.0)
        if not result.approved:
            print(f"Pairing rejected: {result.code}", file=os.sys.stderr)
            return 1
        print(f"Paired {claim.device_id}. The client can now authenticate to {plan.endpoint}.")
        return 0
    except (OSError, PairingError, PairingExpired) as error:
        print(f"Pairing failed: {error}", file=os.sys.stderr)
        return 2
    finally:
        broker.close()


__all__ = [
    "PairingBroker",
    "PairingCancelled",
    "PairingClientOutcome",
    "PairingClientProgress",
    "PairingHostPlan",
    "PairingPayload",
    "PairingClaim",
    "PairingError",
    "PairingExpired",
    "PairingResult",
    "derive_device_id",
    "ensure_local_pairing",
    "main",
    "pair_client",
    "pair_client_main",
    "pair_client_with_code",
    "parse_pairing_uri",
    "plan_host_pairing",
    "security_directory",
    "verification_code",
]
