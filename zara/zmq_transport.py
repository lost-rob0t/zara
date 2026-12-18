"""Owned-thread ZeroMQ transport for the local-first ZARA/1 protocol.

Issue #129 intentionally keeps authentication out of this module. ROUTER
routing identities are delivery metadata only; every request is dispatched to
the explicitly injected local-owner principal until #130 binds authenticated
transport identity to principal ownership.
"""

from __future__ import annotations

import concurrent.futures
import enum
import hmac
import json
import logging
import queue
import secrets
import threading
import time
import uuid
import weakref
from collections import OrderedDict, deque
from dataclasses import dataclass, field
from typing import Optional, Sequence

import zmq

from zara import debug_trace
from zara.client import ZaraClient, ZaraClientState
from zara.protocol import (
    AUDIO_INPUT_CHANNELS,
    AUDIO_INPUT_CODEC,
    AUDIO_INPUT_CONTENT_TYPE,
    AUDIO_INPUT_FRAME_SAMPLES,
    AUDIO_INPUT_SAMPLE_RATE,
    AUDIO_OUTPUT_CODEC,
    IMPORT_UPLOAD_CONTENT_TYPE,
    SUPPORTED_PROTOCOL_VERSIONS,
    ProtocolLimits,
    ProtocolMessage,
    ProtocolValidationError,
    ZaraProtocolError,
    decode_message,
    encode_message,
)
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    context_usage_body,
    context_usage_from_wire,
    import_receipt_body,
    plugin_catalog_body,
    plugin_catalog_entries_from_wire,
    provider_catalog_body,
    provider_catalog_entries_from_wire,
    provider_selection_body,
    conversation_pinned_body,
    conversation_pinned_from_wire,
    conversation_pin_body,
    conversation_pin_from_wire,
    skills_receipt_body,
    skills_receipt_from_wire,
    skill_catalog_body,
    skill_catalog_from_wire,
    chat_list_body,
    chat_list_from_wire,
    chat_record_body,
    chat_record_from_wire,
    runtime_event_to_message,
)
from zara.runtime import bridge, events
from zara.runtime.commands import (
    AcquireTextContext,
    AllowToolAlways,
    ApprovalInputsReceipt,
    ApprovalPolicyReceipt,
    ApproveTool,
    CancelTurn,
    CommandReceipt,
    CompactContext,
    ContextAcquiredReceipt,
    ContextRevokedReceipt,
    ChatListReceipt,
    ChatRecordReceipt,
    ClearToolAlways,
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
    PluginCatalogReceipt,
    PrologQueryReceipt,
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    ConversationPinReceipt,
    ConversationSkillsReceipt,
    PinConversation,
    PinConversationReceipt,
    RequestConversationPin,
    RequestSkillCatalog,
    SetConversationSkills,
    SkillCatalogReceipt,
    ReadPeerChat,
    RejectTool,
    RequestPluginCatalog,
    RequestProviderCatalog,
    RevokeTextContext,
    RuntimeCommand,
    RunPrologQuery,
    SelectProvider,
    SetChatApprovalPolicy,
    SetContextAutoCompact,
    SetFileAccess,
    SubmitTurn,
)
from zara.security_transport import CurveClientConfig, configure_curve_client_socket
from zara.server import PrincipalContext


logger = logging.getLogger(__name__)

RUNTIME_REQUEST_TYPES = frozenset(
    {
        "turn.submit",
        "turn.cancel",
        "tool.approve",
        "tool.reject",
        "approval.policy",
        "approval.always",
        "approval.always.clear",
        "approval.inputs",
        "file.access",
        "prolog.query",
        "plugin.catalog",
        "provider.catalog",
        "provider.select",
        "chats.list",
        "chats.read",
        "context.text.acquire",
        "context.text.revoke",
        "context.usage",
        "context.compact",
        "context.compaction",
        "import.upload.begin",
        "import.upload.chunk",
        "import.upload.commit",
        "import.upload.cancel",
        "import.run",
        "import.forget",
    }
)

_DEFAULT_AUDIO_OUTPUT_FORMAT = {
    "codec": AUDIO_OUTPUT_CODEC,
    "sample_rate": 24000,
    "channels": 1,
}
_AUDIO_OUTPUT_FORMAT_KEYS = frozenset(_DEFAULT_AUDIO_OUTPUT_FORMAT)


class ClientNotReady(RuntimeError):
    pass


class ClientDisconnected(RuntimeError):
    pass


class ClientBackpressureError(RuntimeError):
    pass


class ProtocolRemoteError(RuntimeError):
    def __init__(self, code: str, message: str, *, retryable: bool = False) -> None:
        super().__init__(message)
        self.code = code
        self.retryable = retryable


class DeviceCapabilityUnavailable(RuntimeError):
    pass


class DeviceActionCancelled(RuntimeError):
    pass


class DeviceActionRemoteError(RuntimeError):
    def __init__(self, code: str, message: str = "device action failed") -> None:
        super().__init__(message)
        self.code = code


@dataclass(frozen=True)
class DeviceActionResult:
    action_id: str
    capability: str
    outcome: str


class DeviceActionHandle(concurrent.futures.Future):
    def __init__(self, action_id: str) -> None:
        super().__init__()
        self.action_id = action_id


def _normalize_audio_output_format(value: object) -> dict[str, object]:
    if not isinstance(value, dict) or set(value) != _AUDIO_OUTPUT_FORMAT_KEYS:
        raise ValueError("audio output format requires codec, sample_rate and channels")
    codec = value.get("codec")
    sample_rate = value.get("sample_rate")
    channels = value.get("channels")
    if codec != AUDIO_OUTPUT_CODEC:
        raise ValueError(f"audio output codec must be {AUDIO_OUTPUT_CODEC}")
    if type(sample_rate) is not int or sample_rate <= 0:
        raise ValueError("audio output sample_rate must be a positive integer")
    if type(channels) is not int or channels <= 0:
        raise ValueError("audio output channels must be a positive integer")
    return {
        "codec": codec,
        "sample_rate": sample_rate,
        "channels": channels,
    }


def _normalize_audio_output_formats(values: object) -> list[dict[str, object]]:
    if not isinstance(values, (list, tuple)) or not values:
        raise ValueError("audio_output_formats must be a non-empty sequence")
    normalized = [_normalize_audio_output_format(value) for value in values]
    if len({tuple(item.items()) for item in normalized}) != len(normalized):
        raise ValueError("audio_output_formats must not contain duplicates")
    return normalized


@dataclass(frozen=True)
class TransportConfig:
    sndhwm: int = 256
    rcvhwm: int = 256
    max_message_bytes: int = 5 * 1024 * 1024
    heartbeat_interval_ms: int = 10_000
    heartbeat_timeout_ms: int = 30_000
    linger_ms: int = 0
    request_timeout: float = 5.0
    poll_interval_ms: int = 10
    event_queue_size: int = 256
    pending_request_limit: int = 256
    idempotency_cache_size: int = 512

    def __post_init__(self) -> None:
        for name in (
            "sndhwm",
            "rcvhwm",
            "max_message_bytes",
            "heartbeat_interval_ms",
            "heartbeat_timeout_ms",
            "poll_interval_ms",
            "event_queue_size",
            "pending_request_limit",
            "idempotency_cache_size",
        ):
            value = getattr(self, name)
            if type(value) is not int or value <= 0:
                raise ValueError(f"{name} must be a positive integer")
        if type(self.linger_ms) is not int or self.linger_ms < 0:
            raise ValueError("linger_ms must be a non-negative integer")
        if not isinstance(self.request_timeout, (int, float)) or self.request_timeout <= 0:
            raise ValueError("request_timeout must be positive")


def apply_socket_options(socket: zmq.Socket, config: TransportConfig, *, router: bool) -> None:
    socket.setsockopt(zmq.SNDHWM, config.sndhwm)
    socket.setsockopt(zmq.RCVHWM, config.rcvhwm)
    socket.setsockopt(zmq.MAXMSGSIZE, config.max_message_bytes)
    socket.setsockopt(zmq.LINGER, config.linger_ms)
    if hasattr(zmq, "HEARTBEAT_IVL"):
        socket.setsockopt(zmq.HEARTBEAT_IVL, config.heartbeat_interval_ms)
    if hasattr(zmq, "HEARTBEAT_TIMEOUT"):
        socket.setsockopt(zmq.HEARTBEAT_TIMEOUT, config.heartbeat_timeout_ms)
    if router:
        socket.setsockopt(zmq.ROUTER_MANDATORY, 1)
        if hasattr(zmq, "ROUTER_HANDOVER"):
            socket.setsockopt(zmq.ROUTER_HANDOVER, 1)


def _message_id() -> str:
    return uuid.uuid4().hex


# Server-side ceiling for the ZARA/1 v2 turn_event_wait_ms negotiation. The
# ack may clamp the client's offer down to this ceiling; it never raises it.
MAX_TURN_EVENT_WAIT_MS = 600_000


def _now_ns() -> int:
    return time.time_ns()


def _protocol_error(
    *,
    reply_to: Optional[str],
    code: str,
    message: str,
    retryable: bool,
) -> ProtocolMessage:
    return ProtocolMessage(
        type="protocol.error",
        id=_message_id(),
        reply_to=reply_to,
        timestamp_ns=_now_ns(),
        payload_count=0,
        body={"code": code, "message": message, "retryable": retryable},
    )


@dataclass
class _AudioInputState:
    principal: PrincipalContext
    conversation_id: Optional[str]
    trace_id: Optional[str]
    next_seq: int = 0


@dataclass
class _RouteState:
    session_id: str
    principal_id: str
    ready: bool = False
    conversation_id: Optional[str] = None
    audio_output: bool = False
    audio_inputs: dict[str, _AudioInputState] = field(default_factory=dict)
    capabilities: frozenset[str] = frozenset()
    next_action_seq: int = 1
    protocol_version: int = 1


@dataclass(frozen=True)
class _ReplayEntry:
    command: RuntimeCommand | bytes
    response: ProtocolMessage


@dataclass
class _InflightEntry:
    command: RuntimeCommand
    routes: list["_RequestRoute"]
    backpressured_turn_ids: set[str] = field(default_factory=set)


@dataclass(frozen=True)
class _RequestRoute:
    route: bytes
    principal_id: str
    session_id: str


@dataclass(frozen=True)
class _ApprovalOwner:
    route: bytes
    session_id: str


@dataclass
class _DeviceActionPending:
    route: bytes
    principal_id: str
    session_id: str
    capability: str
    future: DeviceActionHandle
    accepted: bool = False


@dataclass(frozen=True)
class _GatewayOutbound:
    message: ProtocolMessage
    payloads: tuple[bytes, ...] = ()


class ZaraZmqGateway:
    """ROUTER owner loop bridging ZARA/1 requests to RuntimeSupervisor."""

    def __init__(
        self,
        endpoint: str,
        *,
        supervisor,
        principal: PrincipalContext,
        context: Optional[zmq.Context] = None,
        config: Optional[TransportConfig] = None,
        limits: Optional[ProtocolLimits] = None,
        voice_ingress=None,
        audio_output_format: Optional[dict[str, object]] = None,
    ) -> None:
        if not isinstance(endpoint, str) or not endpoint.strip():
            raise ValueError("endpoint must be a non-empty string")
        if not isinstance(principal, PrincipalContext):
            raise TypeError("gateway requires PrincipalContext")
        self._endpoint = endpoint
        self._supervisor = supervisor
        self._principal = principal
        self._context = context or zmq.Context()
        self._owns_context = context is None
        self._config = config or TransportConfig()
        self._limits = limits or ProtocolLimits()
        self._voice_ingress = voice_ingress
        self._audio_output_format = _normalize_audio_output_format(
            audio_output_format or _DEFAULT_AUDIO_OUTPUT_FORMAT
        )
        self._thread: Optional[threading.Thread] = None
        self._stop = threading.Event()
        self._started: concurrent.futures.Future = concurrent.futures.Future()
        self._route_outbound: OrderedDict[bytes, deque[_GatewayOutbound]] = OrderedDict()
        self._routes: dict[bytes, _RouteState] = {}
        self._turn_routes: dict[tuple[str, str], bytes] = {}
        self._retired_turns: OrderedDict[tuple[str, str], None] = OrderedDict()
        self._early_turn_events: OrderedDict[tuple[str, str], deque] = OrderedDict()
        self._turns_awaiting_accept: set[tuple[str, str]] = set()
        self._approval_owners: dict[tuple[str, str], _ApprovalOwner] = {}
        self._replay: OrderedDict[tuple[str, str], _ReplayEntry] = OrderedDict()
        self._context_replay_key = secrets.token_bytes(32)
        self._inflight: dict[tuple[str, str], _InflightEntry] = {}
        self._device_actions: dict[str, _DeviceActionPending] = {}
        self._event_subscription = None
        self._lock = threading.RLock()
        self._generation = 0
        self._outbound_drop_total = 0

    @property
    def is_alive(self) -> bool:
        thread = self._thread
        return bool(thread and thread.is_alive())

    def start(self) -> concurrent.futures.Future:
        with self._lock:
            if self.is_alive:
                return self._started
            if self._owns_context and self._context.closed:
                self._context = zmq.Context()
            self._generation += 1
            self._routes.clear()
            self._turn_routes.clear()
            self._retired_turns.clear()
            self._early_turn_events.clear()
            self._turns_awaiting_accept.clear()
            self._approval_owners.clear()
            self._replay.clear()
            self._inflight.clear()
            for pending in self._device_actions.values():
                if not pending.future.done():
                    pending.future.set_exception(ClientDisconnected("gateway restarted"))
            self._device_actions.clear()
            self._route_outbound.clear()
            self._stop.clear()
            self._started = concurrent.futures.Future()
            self._thread = threading.Thread(
                target=self._run,
                name="zara-zmq-gateway",
                daemon=True,
            )
            self._thread.start()
            return self._started

    def _run(self) -> None:
        socket = self._context.socket(zmq.ROUTER)
        apply_socket_options(socket, self._config, router=True)
        bound_endpoint = None
        try:
            socket.bind(self._endpoint)
            bound_endpoint = socket.getsockopt(zmq.LAST_ENDPOINT)
            self._event_subscription = self._supervisor.subscribe(
                self._principal,
                maxsize=self._config.event_queue_size,
            )
            self._started.set_result(True)
            poller = zmq.Poller()
            poller.register(socket, zmq.POLLIN)
            while not self._stop.is_set():
                self._drain_runtime_events(socket)
                self._drain_outbound(socket)
                ready = dict(poller.poll(self._config.poll_interval_ms))
                if ready.get(socket) == zmq.POLLIN:
                    self._receive(socket)
        except BaseException as error:
            if not self._started.done():
                self._started.set_exception(error)
            else:
                logger.exception("gateway loop terminated unexpectedly")
        finally:
            subscription = self._event_subscription
            self._event_subscription = None
            try:
                if subscription is not None:
                    subscription.close()
            finally:
                try:
                    if bound_endpoint is not None:
                        socket.unbind(bound_endpoint)
                finally:
                    socket.close(self._config.linger_ms)

    def _voice_ingress_context(
        self,
        stream_id: str,
        stream: _AudioInputState,
    ) -> dict[str, object]:
        return {
            "principal": stream.principal,
            "conversation_id": stream.conversation_id,
            "stream_id": stream_id,
            "trace_id": stream.trace_id,
        }

    def _send_audio_ingress_error(
        self,
        socket: zmq.Socket,
        route: bytes,
        message: ProtocolMessage,
    ) -> None:
        self._send(
            socket,
            route,
            _protocol_error(
                reply_to=message.id,
                code="audio_ingress_error",
                message="audio input runtime is unavailable",
                retryable=True,
            ),
        )

    def _cancel_audio_inputs(self, state: Optional[_RouteState]) -> None:
        if state is None:
            return
        streams = tuple(state.audio_inputs.items())
        state.audio_inputs.clear()
        if self._voice_ingress is None:
            return
        for stream_id, stream in streams:
            try:
                self._voice_ingress.cancel(
                    **self._voice_ingress_context(stream_id, stream)
                )
            except BaseException:
                logger.exception("Failed to cancel voice ingress stream %s", stream_id)

    def _drop_route_locked(self, route: bytes) -> Optional[_RouteState]:
        state = self._routes.pop(route, None)
        orphaned_turns = [
            turn_id
            for _principal_id, turn_id in self._turn_routes
            if self._turn_routes.get((_principal_id, turn_id)) == route
        ]
        if state is not None and orphaned_turns:
            logger.warning(
                "Dropping route with %d active turn(s): %s",
                len(orphaned_turns),
                sorted(orphaned_turns)[:8],
            )
        self._route_outbound.pop(route, None)
        for turn_key, candidate in tuple(self._turn_routes.items()):
            if candidate == route:
                self._mark_turn_retired_locked(turn_key)
                self._turn_routes.pop(turn_key, None)
                self._early_turn_events.pop(turn_key, None)
                self._turns_awaiting_accept.discard(turn_key)
        for key, owner in tuple(self._approval_owners.items()):
            if owner.route == route:
                self._approval_owners.pop(key, None)
        for inflight in self._inflight.values():
            inflight.routes[:] = [
                candidate for candidate in inflight.routes if candidate.route != route
            ]
        for action_id, pending in tuple(self._device_actions.items()):
            if pending.route == route:
                self._device_actions.pop(action_id, None)
                if not pending.future.done():
                    pending.future.set_exception(ClientDisconnected("device route disconnected"))
        if state is not None:
            debug_trace.emit_isolated(
                "route_dropped",
                principal_id=state.principal_id,
                active_turns=len(orphaned_turns),
            )
            debug_trace.emit_isolated(
                "client_disconnected",
                principal_id=state.principal_id,
                session_id=state.session_id,
                reason_kind="route_lost",
            )
        return state

    def _drop_route(self, route: bytes) -> None:
        with self._lock:
            state = self._drop_route_locked(route)
        self._cancel_audio_inputs(state)

    def _mark_turn_retired_locked(self, key: tuple[str, str]) -> None:
        self._retired_turns[key] = None
        self._retired_turns.move_to_end(key)
        while len(self._retired_turns) > self._config.idempotency_cache_size:
            self._retired_turns.popitem(last=False)

    def _enqueue_outbound(
        self,
        route: bytes,
        message: ProtocolMessage,
        payloads: Sequence[bytes] = (),
    ) -> bool:
        item = _GatewayOutbound(message=message, payloads=tuple(payloads))
        overflow_state = None
        with self._lock:
            if route not in self._routes:
                return False
            outbound = self._route_outbound.get(route)
            if outbound is None:
                outbound = deque()
                self._route_outbound[route] = outbound
            if len(outbound) >= self._config.event_queue_size:
                drop_index = next(
                    (
                        index
                        for index, queued in enumerate(outbound)
                        if queued.message.type != "turn.accepted"
                    ),
                    None,
                )
                if drop_index is None:
                    logger.warning(
                        "Outbound queue saturated by turn.accepted barriers; "
                        "dropping route (event_queue_size=%d)",
                        self._config.event_queue_size,
                    )
                    overflow_state = self._drop_route_locked(route)
                else:
                    outbound.rotate(-drop_index)
                    dropped = outbound.popleft()
                    outbound.rotate(drop_index)
                    self._outbound_drop_total += 1
                    if dropped.message.type == "tool.waiting":
                        tool_run_id = dict(dropped.message.body or {}).get("tool_run_id")
                        state = self._routes.get(route)
                        if isinstance(tool_run_id, str) and state is not None:
                            approval_key = (state.principal_id, tool_run_id)
                            owner = self._approval_owners.get(approval_key)
                            if owner is not None and owner.route == route:
                                self._approval_owners.pop(approval_key, None)
                    logger.warning(
                        "Outbound queue full; dropping oldest non-barrier %s "
                        "(event_queue_size=%d)",
                        dropped.message.type,
                        self._config.event_queue_size,
                    )
                    drop_fields: dict[str, object] = {
                        "queue_maxsize": self._config.event_queue_size,
                        "dropped_total": self._outbound_drop_total,
                        "evicted_event": dropped.message.type,
                    }
                    if dropped.message.seq is not None:
                        drop_fields["evicted_sequence"] = dropped.message.seq
                    state = self._routes.get(route)
                    if state is not None:
                        drop_fields["principal_id"] = state.principal_id
                    debug_trace.emit_isolated("event_queue_dropped", **drop_fields)
            if overflow_state is None:
                outbound.append(item)
        if overflow_state is not None:
            self._cancel_audio_inputs(overflow_state)
            return False
        return True

    def _route_for_session_locked(self, principal_id: str, session_id: str) -> tuple[bytes, _RouteState] | None:
        matches = [
            (route, state)
            for route, state in self._routes.items()
            if state.ready
            and state.principal_id == principal_id
            and state.session_id == session_id
        ]
        return matches[0] if len(matches) == 1 else None

    def capabilities_for(self, principal_id: str, session_id: str) -> frozenset[str]:
        with self._lock:
            match = self._route_for_session_locked(principal_id, session_id)
            return frozenset() if match is None else match[1].capabilities

    def request_device_action(
        self,
        *,
        principal_id: str,
        session_id: str,
        capability: str,
        args: dict[str, object],
        deadline_ns: int,
        idempotency: str = "at_most_once",
        trace_id: Optional[str] = None,
    ) -> DeviceActionHandle:
        if type(deadline_ns) is not int:
            raise TypeError("deadline_ns must be an integer")
        if deadline_ns <= _now_ns():
            raise ValueError("device action deadline has expired")
        action_id = _message_id()
        future = DeviceActionHandle(action_id)
        with self._lock:
            match = self._route_for_session_locked(principal_id, session_id)
            if match is None:
                raise DeviceCapabilityUnavailable("device session is unavailable")
            route, state = match
            if capability not in state.capabilities:
                raise DeviceCapabilityUnavailable(f"device capability is unavailable: {capability}")
            if len(self._device_actions) >= self._config.pending_request_limit:
                raise ClientBackpressureError("too many device actions are pending")
            action_seq = state.next_action_seq
            message = ProtocolMessage(
                type="device.action.request",
                id=_message_id(),
                session_id=session_id,
                trace_id=trace_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={
                    "action_id": action_id,
                    "action_seq": action_seq,
                    "capability": capability,
                    "args": dict(args),
                    "deadline_ns": deadline_ns,
                    "idempotency": idempotency,
                },
            )
            encode_message(message, limits=self._limits)
            state.next_action_seq += 1
            self._device_actions[action_id] = _DeviceActionPending(
                route=route,
                principal_id=principal_id,
                session_id=session_id,
                capability=capability,
                future=future,
            )
        if not self._enqueue_outbound(route, message):
            with self._lock:
                self._device_actions.pop(action_id, None)
            future.set_exception(ClientDisconnected("device route disconnected"))
        return future

    def cancel_device_action(self, action_id: str, *, reason: str = "cancelled") -> bool:
        with self._lock:
            pending = self._device_actions.pop(action_id, None)
        if pending is None:
            return False
        message = ProtocolMessage(
            type="device.action.cancel",
            id=_message_id(),
            session_id=pending.session_id,
            timestamp_ns=_now_ns(),
            payload_count=0,
            body={"action_id": action_id, "reason": reason},
        )
        encode_message(message, limits=self._limits)
        self._enqueue_outbound(pending.route, message)
        if not pending.future.done():
            pending.future.set_exception(DeviceActionCancelled(reason))
        return True

    def _device_action_pending(
        self,
        route: bytes,
        state: _RouteState,
        action_id: str,
    ) -> _DeviceActionPending | None:
        pending = self._device_actions.get(action_id)
        if pending is None:
            return None
        if (
            pending.route != route
            or pending.principal_id != state.principal_id
            or pending.session_id != state.session_id
        ):
            return None
        return pending

    def _buffer_early_turn_event(
        self,
        principal_id: str,
        turn_id: str,
        held: tuple[bridge.EventEnvelope, tuple[bytes, ...]],
    ) -> bool:
        key = (principal_id, turn_id)
        with self._lock:
            buffer = self._early_turn_events.get(key)
            if buffer is None:
                if len(self._early_turn_events) >= 64:
                    logger.warning(
                        "Early turn-event capacity full; refusing new buffer "
                        "principal=%s turn_id=%s",
                        principal_id,
                        turn_id,
                    )
                    return False
                buffer = self._early_turn_events[key] = deque(maxlen=128)
            if len(buffer) >= 128:
                logger.warning(
                    "Early turn-event per-turn capacity full; refusing event "
                    "principal=%s turn_id=%s",
                    principal_id,
                    turn_id,
                )
                return False
            buffer.append(held)
            return True

    def _handle_device_message(
        self,
        socket: zmq.Socket,
        route: bytes,
        state: _RouteState,
        message: ProtocolMessage,
    ) -> None:
        if message.session_id != state.session_id:
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="stale_session",
                    message="message session is stale",
                    retryable=False,
                ),
            )
            return
        body = dict(message.body or {})
        if message.type == "capability.snapshot":
            capabilities = frozenset(entry["id"] for entry in body["capabilities"])
            with self._lock:
                current = self._routes.get(route)
                if current is None or current.session_id != state.session_id:
                    return
                current.capabilities = capabilities
            self._send(
                socket,
                route,
                ProtocolMessage(
                    type="capability.snapshot.ok",
                    id=_message_id(),
                    reply_to=message.id,
                    session_id=state.session_id,
                    timestamp_ns=_now_ns(),
                    payload_count=0,
                    body={
                        "capabilities": [
                            {"id": capability, "version": 1}
                            for capability in sorted(capabilities)
                        ]
                    },
                ),
            )
            return

        action_id = body["action_id"]
        with self._lock:
            pending = self._device_action_pending(route, state, action_id)
            if pending is None:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="unknown_action",
                        message="device action is unknown or stale",
                        retryable=False,
                    ),
                )
                return
            if message.type == "device.action.accepted":
                pending.accepted = True
                return
            if not pending.accepted:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="action_not_accepted",
                        message="device action has not been accepted",
                        retryable=False,
                    ),
                )
                return
            self._device_actions.pop(action_id, None)

        if message.type == "device.action.result":
            if not pending.future.done():
                pending.future.set_result(
                    DeviceActionResult(
                        action_id=action_id,
                        capability=pending.capability,
                        outcome=body["outcome"],
                    )
                )
            return
        if not pending.future.done():
            pending.future.set_exception(
                DeviceActionRemoteError(body["code"], body.get("message", "device action failed"))
            )

    def _receive(self, socket: zmq.Socket) -> None:
        frames = socket.recv_multipart()
        if len(frames) < 2:
            return
        route, app_frames = frames[0], frames[1:]
        try:
            decoded = decode_message(app_frames, limits=self._limits)
        except ZaraProtocolError:
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=None,
                    code="invalid_message",
                    message="invalid protocol message",
                    retryable=False,
                ),
            )
            return

        message = decoded.message
        state = self._routes.get(route)
        if message.type == "hello":
            self._handle_hello(socket, route, message)
            return
        if state is None or not state.ready:
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="handshake_required",
                    message="handshake required",
                    retryable=True,
                ),
            )
            return
        if message.type in {
            "capability.snapshot",
            "device.action.accepted",
            "device.action.result",
            "device.action.error",
        }:
            self._handle_device_message(socket, route, state, message)
            return
        if message.type == "ping":
            self._send(
                socket,
                route,
                ProtocolMessage(
                    type="pong",
                    id=_message_id(),
                    reply_to=message.id,
                    session_id=state.session_id,
                    timestamp_ns=_now_ns(),
                    payload_count=0,
                ),
            )
            return
        if message.type == "runtime.status":
            supervisor_state = self._supervisor.state
            status = supervisor_state.value if isinstance(supervisor_state, enum.Enum) else str(supervisor_state)
            self._send(
                socket,
                route,
                ProtocolMessage(
                    type="runtime.status.ok",
                    id=_message_id(),
                    reply_to=message.id,
                    session_id=state.session_id,
                    timestamp_ns=_now_ns(),
                    payload_count=0,
                    body={"state": status},
                ),
            )
            return
        if message.type == "conversation.open":
            conversation_id = message.conversation_id or _message_id()
            state.conversation_id = conversation_id
            self._send(
                socket,
                route,
                ProtocolMessage(
                    type="conversation.opened",
                    id=_message_id(),
                    reply_to=message.id,
                    session_id=state.session_id,
                    conversation_id=conversation_id,
                    timestamp_ns=_now_ns(),
                    payload_count=0,
                ),
            )
            return
        if message.type in {
            "audio.input.start",
            "audio.input.chunk",
            "audio.input.commit",
            "audio.input.cancel",
        }:
            self._handle_audio_input(socket, route, state, message, decoded.payloads)
            return
        if message.type in RUNTIME_REQUEST_TYPES:
            self._dispatch_runtime(socket, route, state, message, decoded.payloads)
            return
        self._send(
            socket,
            route,
            _protocol_error(
                reply_to=message.id,
                code="not_implemented",
                message="message is not implemented",
                retryable=False,
            ),
        )

    def _handle_audio_input(
        self,
        socket: zmq.Socket,
        route: bytes,
        state: _RouteState,
        message: ProtocolMessage,
        payloads: tuple[bytes, ...],
    ) -> None:
        stream_id = message.stream_id
        if stream_id is None:
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="invalid_message",
                    message="audio input requires stream id",
                    retryable=False,
                ),
            )
            return

        stream = state.audio_inputs.get(stream_id)
        if message.type == "audio.input.start":
            if stream is not None:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="audio_stream_already_open",
                        message="audio input stream is already open",
                        retryable=False,
                    ),
                )
                return
            stream = _AudioInputState(
                principal=self._principal,
                conversation_id=state.conversation_id,
                trace_id=message.trace_id,
            )
            if self._voice_ingress is not None:
                try:
                    self._voice_ingress.start(
                        **self._voice_ingress_context(stream_id, stream)
                    )
                except Exception:
                    logger.exception("Voice ingress start failed for stream %s", stream_id)
                    self._send_audio_ingress_error(socket, route, message)
                    return
            state.audio_inputs[stream_id] = stream
            response_type = "audio.input.started"
        elif message.type == "audio.input.chunk":
            if stream is None:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="audio_stream_not_open",
                        message="audio input stream is not open",
                        retryable=False,
                    ),
                )
                return
            if message.seq != stream.next_seq:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="audio_sequence_error",
                        message="audio input sequence is not contiguous",
                        retryable=False,
                    ),
                )
                return
            if self._voice_ingress is not None:
                try:
                    self._voice_ingress.chunk(
                        payloads[0],
                        **self._voice_ingress_context(stream_id, stream),
                        seq=message.seq,
                    )
                except queue.Full:
                    self._send(
                        socket,
                        route,
                        _protocol_error(
                            reply_to=message.id,
                            code="audio_backpressure",
                            message="audio input is temporarily backpressured",
                            retryable=True,
                        ),
                    )
                    return
                except Exception:
                    logger.exception("Voice ingress chunk failed for stream %s", stream_id)
                    self._send_audio_ingress_error(socket, route, message)
                    return
            stream.next_seq += 1
            response_type = "audio.input.accepted"
        else:
            if stream is None:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="audio_stream_not_open",
                        message="audio input stream is not open",
                        retryable=False,
                    ),
                )
                return
            if self._voice_ingress is not None:
                ingress_context = self._voice_ingress_context(stream_id, stream)
                try:
                    if message.type == "audio.input.cancel":
                        self._voice_ingress.cancel(**ingress_context)
                    else:
                        self._voice_ingress.commit(**ingress_context)
                except Exception:
                    logger.exception(
                        "Voice ingress terminal operation failed for stream %s",
                        stream_id,
                    )
                    self._send_audio_ingress_error(socket, route, message)
                    return
            state.audio_inputs.pop(stream_id, None)
            response_type = (
                "audio.input.cancelled"
                if message.type == "audio.input.cancel"
                else "audio.input.committed"
            )

        self._send(
            socket,
            route,
            ProtocolMessage(
                type=response_type,
                id=_message_id(),
                reply_to=message.id,
                session_id=state.session_id,
                conversation_id=state.conversation_id,
                stream_id=stream_id,
                seq=message.seq if message.type == "audio.input.chunk" else None,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
        )

    def _handle_hello(self, socket: zmq.Socket, route: bytes, message: ProtocolMessage) -> None:
        body = message.body or {}
        versions = body.get("versions", [1])
        if (
            not isinstance(versions, list)
            or not versions
            or any(type(version) is not int or version < 0 for version in versions)
            or 1 not in versions
        ):
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="unsupported_version",
                    message="no supported protocol version",
                    retryable=False,
                ),
            )
            return
        negotiated_version = max(
            (version for version in SUPPORTED_PROTOCOL_VERSIONS if version in versions),
        )

        selected_audio_output = None
        if "audio_output_formats" in body:
            try:
                offered_formats = _normalize_audio_output_formats(body["audio_output_formats"])
            except ValueError:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="invalid_message",
                        message="invalid audio output format offer",
                        retryable=False,
                    ),
                )
                return
            if self._audio_output_format not in offered_formats:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="unsupported_audio_output",
                        message="no compatible audio output format",
                        retryable=False,
                    ),
                )
                return
            selected_audio_output = dict(self._audio_output_format)

        session_id = _message_id()
        with self._lock:
            continuing_turn_keys = [
                key
                for key, candidate in self._turn_routes.items()
                if candidate == route and key not in self._turns_awaiting_accept
            ]
            previous_state = self._drop_route_locked(route)
            state = _RouteState(
                session_id=session_id,
                principal_id=self._principal.principal_id,
                ready=True,
                audio_output=selected_audio_output is not None,
                protocol_version=negotiated_version,
            )
            self._routes[route] = state
            for key in continuing_turn_keys:
                self._retired_turns.pop(key, None)
                self._turn_routes[key] = route
        debug_trace.emit_isolated(
            "client_connected",
            principal_id=state.principal_id,
            session_id=state.session_id,
        )
        self._cancel_audio_inputs(previous_state)
        try:
            self._route_ready(route, state)
        except (KeyError, RuntimeError):
            self._drop_route(route)
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="runtime_unavailable",
                    message="runtime is unavailable",
                    retryable=True,
                ),
            )
            return
        response_body = {
            "version": negotiated_version,
            "max_payload_frames": self._limits.max_payload_frames,
            "max_payload_frame_bytes": self._limits.max_payload_frame_bytes,
            "max_payload_bytes": self._limits.max_payload_bytes,
        }
        if negotiated_version >= 2:
            offered_wait = body.get("turn_event_wait_ms")
            if type(offered_wait) is int and offered_wait > 0:
                response_body["turn_event_wait_ms"] = min(offered_wait, MAX_TURN_EVENT_WAIT_MS)
        if selected_audio_output is not None:
            response_body["audio_output_format"] = selected_audio_output
        self._send(
            socket,
            route,
            ProtocolMessage(
                type="hello.ok",
                id=_message_id(),
                reply_to=message.id,
                session_id=session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=response_body,
            ),
        )

    def _route_ready(self, _route: bytes, _state: _RouteState) -> None:
        pass

    def _idempotency_key(self, message: ProtocolMessage) -> tuple[str, str]:
        return self._principal.principal_id, message.id

    def _response_for_route(self, response: ProtocolMessage, route: bytes) -> ProtocolMessage:
        state = self._routes.get(route)
        session_id = state.session_id if state is not None and state.ready else response.session_id
        return ProtocolMessage(
            type=response.type,
            id=response.id,
            timestamp_ns=response.timestamp_ns,
            payload_count=response.payload_count,
            reply_to=response.reply_to,
            session_id=session_id,
            conversation_id=response.conversation_id,
            turn_id=response.turn_id,
            stream_id=response.stream_id,
            seq=response.seq,
            trace_id=response.trace_id,
            content_type=response.content_type,
            flags=response.flags,
            body=response.body,
        )

    def _send_idempotency_conflict(
        self,
        socket: zmq.Socket,
        route: bytes,
        message: ProtocolMessage,
    ) -> None:
        self._send(
            socket,
            route,
            _protocol_error(
                reply_to=message.id,
                code="idempotency_conflict",
                message="request id was already used for a different command",
                retryable=False,
            ),
        )

    def _remember_response(
        self,
        key: tuple[str, str],
        command: RuntimeCommand,
        response: ProtocolMessage,
    ) -> None:
        self._replay[key] = _ReplayEntry(command=self._replay_identity(command), response=response)
        self._replay.move_to_end(key)
        while len(self._replay) > self._config.idempotency_cache_size:
            self._replay.popitem(last=False)

    def _replay_identity(self, command: RuntimeCommand) -> RuntimeCommand | bytes:
        if not isinstance(command, AcquireTextContext):
            return command
        payload = json.dumps([
            command.text, command.conversation_id, command.display_name, command.sensitivity.value,
        ], ensure_ascii=False, separators=(",", ":")).encode("utf-8")
        return hmac.digest(self._context_replay_key, payload, "sha256")

    def _dispatch_runtime(
        self,
        socket: zmq.Socket,
        route: bytes,
        state: _RouteState,
        message: ProtocolMessage,
        payloads: tuple[bytes, ...] = (),
    ) -> None:
        if message.type == "turn.submit" and message.conversation_id is None:
            message = ProtocolMessage(
                type=message.type,
                id=message.id,
                timestamp_ns=message.timestamp_ns,
                payload_count=message.payload_count,
                reply_to=message.reply_to,
                session_id=message.session_id,
                conversation_id=state.conversation_id,
                turn_id=message.turn_id,
                stream_id=message.stream_id,
                seq=message.seq,
                trace_id=message.trace_id,
                content_type=message.content_type,
                flags=message.flags,
                body=message.body,
            )
        try:
            command = command_from_message(message, payloads)
        except (RuntimeCodecError, KeyError, RuntimeError):
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="invalid_command",
                    message="invalid runtime command",
                    retryable=False,
                ),
            )
            return

        replay_key = self._idempotency_key(message)
        request_route = _RequestRoute(
            route=route,
            principal_id=state.principal_id,
            session_id=state.session_id,
        )
        with self._lock:
            replay = self._replay.get(replay_key)
            if replay is not None:
                if replay.command != self._replay_identity(command):
                    self._send_idempotency_conflict(socket, route, message)
                    return
                self._replay.move_to_end(replay_key)
                if replay.response.turn_id:
                    turn_key = (state.principal_id, replay.response.turn_id)
                    if (
                        replay.response.type == "turn.accepted"
                        and turn_key in self._turns_awaiting_accept
                    ):
                        previous_route = self._turn_routes.get(turn_key)
                        if previous_route == route:
                            return
                        if previous_route is not None:
                            previous_outbound = self._route_outbound.get(previous_route)
                            if previous_outbound is not None:
                                retained = [
                                    item
                                    for item in previous_outbound
                                    if not (
                                        item.message.type == "turn.accepted"
                                        and item.message.turn_id == replay.response.turn_id
                                    )
                                ]
                                previous_outbound.clear()
                                previous_outbound.extend(retained)
                                if not previous_outbound:
                                    self._route_outbound.pop(previous_route, None)
                        self._retired_turns.pop(turn_key, None)
                        self._turn_routes[turn_key] = route
                        self._turns_awaiting_accept.add(turn_key)
                        self._enqueue_outbound(
                            route,
                            self._response_for_route(replay.response, route),
                        )
                        return
                    if self._turn_routes.get(turn_key) is None:
                        self._retired_turns.pop(turn_key, None)
                        self._turn_routes[turn_key] = route
                self._send(socket, route, self._response_for_route(replay.response, route))
                return

            inflight = self._inflight.get(replay_key)
            if inflight is not None:
                if inflight.command != command:
                    self._send_idempotency_conflict(socket, route, message)
                    return
                if request_route not in inflight.routes:
                    inflight.routes.append(request_route)
                return

            if len(self._inflight) >= self._config.pending_request_limit:
                self._send(
                    socket,
                    route,
                    _protocol_error(
                        reply_to=message.id,
                        code="server_backpressure",
                        message="too many runtime commands are pending",
                        retryable=True,
                    ),
                )
                return
            allow_always_with_run = isinstance(command, AllowToolAlways) and bool(command.tool_run_id)
            inputs_fetch = isinstance(command, FetchApprovalInputs)
            if (
                isinstance(command, (ApproveTool, RejectTool))
                or allow_always_with_run
                or inputs_fetch
            ):
                owner = self._approval_owners.get((state.principal_id, command.tool_run_id))
                if (
                    owner is None
                    or owner.route != route
                    or owner.session_id != state.session_id
                    or message.session_id != state.session_id
                ):
                    self._send(
                        socket,
                        route,
                        _protocol_error(
                            reply_to=message.id,
                            code="approval_not_owned",
                            message="tool approval is not owned by this session",
                            retryable=False,
                        ),
                    )
                    return
                if not inputs_fetch:
                    self._approval_owners.pop((state.principal_id, command.tool_run_id), None)
            inflight_entry = _InflightEntry(
                command=command,
                routes=[request_route],
            )
            self._inflight[replay_key] = inflight_entry

        try:
            future = self._supervisor.submit(self._principal, command)
        except (RuntimeCodecError, KeyError, RuntimeError):
            with self._lock:
                if self._inflight.get(replay_key) is inflight_entry:
                    self._inflight.pop(replay_key, None)
            self._send(
                socket,
                route,
                _protocol_error(
                    reply_to=message.id,
                    code="invalid_command",
                    message="invalid runtime command",
                    retryable=False,
                ),
            )
            return

        generation = self._generation

        def completed(done: concurrent.futures.Future) -> None:
            receipt = None
            try:
                receipt = done.result()
                if not isinstance(receipt, CommandReceipt):
                    raise TypeError("runtime returned invalid receipt")
                receipt_types = {
                    SetChatApprovalPolicy: ApprovalPolicyReceipt,
                    FetchChatApprovalPolicy: ApprovalPolicyReceipt,
                    ClearToolAlways: ApprovalPolicyReceipt,
                    FetchApprovalInputs: ApprovalInputsReceipt,
                    FetchFileAccess: FileAccessReceipt,
                    SetFileAccess: FileAccessReceipt,
                    ImportUploadBegin: ImportUploadAcceptedReceipt,
                    ImportUploadChunk: ImportUploadChunkAcceptedReceipt,
                    ImportUploadCommit: ImportUploadCommittedReceipt,
                    ImportUploadCancel: ImportUploadCancelledReceipt,
                    ImportRun: ImportResultReceipt,
                    ImportForget: ImportResultReceipt,
                    FetchContextUsage: ContextUsageReceipt,
                    CompactContext: ContextCompactedReceipt,
                    SetContextAutoCompact: ContextAutoCompactReceipt,
                    SelectProvider: ProviderSelectionReceipt,
                    RequestProviderCatalog: ProviderCatalogReceipt,
                    PinConversation: PinConversationReceipt,
                    RequestConversationPin: ConversationPinReceipt,
                    SetConversationSkills: ConversationSkillsReceipt,
                    RequestSkillCatalog: SkillCatalogReceipt,
                }
                expected_receipt = receipt_types.get(type(command))
                if expected_receipt is not None and not isinstance(receipt, expected_receipt):
                    raise TypeError("runtime returned invalid receipt")
                response_types = {
                    "turn.submit": "turn.accepted",
                    "turn.cancel": "turn.cancel.accepted",
                    "tool.approve": "tool.approve.accepted",
                    "tool.reject": "tool.reject.accepted",
                    "approval.policy": "approval.policy.accepted",
                    "approval.always": "approval.always.accepted",
                    "approval.always.clear": "approval.always.clear.accepted",
                    "approval.inputs": "approval.inputs.accepted",
                    "file.access": "file.access.accepted",
                    "prolog.query": "prolog.query.completed",
                    "plugin.catalog": "plugin.catalog.completed",
                    "chats.list": "chats.list.completed",
                    "chats.read": "chats.read.completed",
                    "context.text.acquire": "context.text.acquired",
                    "context.text.revoke": "context.text.revoked",
                    "context.usage": "context.usage.ok",
                    "context.compact": "context.compact.ok",
                    "context.compaction": "context.compaction.ok",
                    "import.upload.begin": "import.upload.accepted",
                    "import.upload.chunk": "import.upload.chunk.accepted",
                    "import.upload.commit": "import.upload.committed",
                    "import.upload.cancel": "import.upload.cancelled",
                    "import.run": "import.run.completed",
                    "import.forget": "import.forget.completed",
                    "provider.select": "provider.selected",
                    "provider.catalog": "provider.catalog.completed",
                    "conversation.pin": "conversation.pinned",
                    "conversation.pin.fetch": "conversation.pin.snapshot",
                    "conversation.skills": "conversation.skills.accepted",
                    "skill.catalog": "skill.catalog.completed",
                }
                response_body = None
                if isinstance(command, AcquireTextContext):
                    if not isinstance(receipt, ContextAcquiredReceipt) or receipt.conversation_id != command.conversation_id:
                        raise TypeError("invalid context acquisition receipt")
                    response_body = {"context_id": receipt.context_id}
                elif isinstance(command, RevokeTextContext):
                    if not isinstance(receipt, ContextRevokedReceipt) or receipt.context_id != command.context_id:
                        raise TypeError("invalid context revocation receipt")
                    response_body = {"context_id": receipt.context_id, "revoked": receipt.revoked}
                elif isinstance(receipt, ApprovalPolicyReceipt):
                    response_body = {
                        "conversation_id": receipt.conversation_id,
                        "policy": receipt.policy,
                        "allowed_tools": list(receipt.allowed_tools),
                    }
                    if isinstance(command, ClearToolAlways):
                        response_body["revoked"] = receipt.revoked
                elif isinstance(receipt, ApprovalInputsReceipt):
                    response_body = {
                        "tool_name": receipt.tool_name,
                        "inputs": receipt.inputs,
                    }
                elif isinstance(receipt, FileAccessReceipt):
                    response_body = {
                        "conversation_id": receipt.conversation_id,
                        "mode": receipt.mode,
                        "revision": receipt.revision,
                    }
                if isinstance(receipt, PrologQueryReceipt):
                    response_body = {"solutions": list(receipt.solutions)}
                if isinstance(receipt, PluginCatalogReceipt):
                    response_body = plugin_catalog_body(receipt)
                if isinstance(
                    receipt,
                    (
                        ImportUploadAcceptedReceipt,
                        ImportUploadChunkAcceptedReceipt,
                        ImportUploadCommittedReceipt,
                        ImportUploadCancelledReceipt,
                        ImportResultReceipt,
                    ),
                ):
                    response_body = import_receipt_body(receipt)
                if isinstance(receipt, ChatListReceipt):
                    response_body = chat_list_body(receipt)
                if isinstance(receipt, ChatRecordReceipt):
                    response_body = chat_record_body(receipt)
                if isinstance(
                    receipt,
                    (ContextUsageReceipt, ContextCompactedReceipt, ContextAutoCompactReceipt),
                ):
                    response_body = context_usage_body(receipt)
                if isinstance(receipt, ProviderSelectionReceipt):
                    response_body = provider_selection_body(receipt)
                if isinstance(receipt, ProviderCatalogReceipt):
                    response_body = provider_catalog_body(receipt)
                if isinstance(receipt, PinConversationReceipt):
                    response_body = conversation_pinned_body(receipt)
                if isinstance(receipt, ConversationPinReceipt):
                    response_body = conversation_pin_body(receipt)
                if isinstance(receipt, ConversationSkillsReceipt):
                    response_body = skills_receipt_body(receipt)
                if isinstance(receipt, SkillCatalogReceipt):
                    response_body = skill_catalog_body(receipt)
                response = ProtocolMessage(
                    type=response_types[message.type],
                    id=_message_id(),
                    reply_to=message.id,
                    conversation_id=message.conversation_id,
                    turn_id=receipt.turn_id,
                    timestamp_ns=_now_ns(),
                    payload_count=0,
                    body=response_body,
                )
                if isinstance(command, (AcquireTextContext, RevokeTextContext)):
                    encode_message(self._response_for_route(response, route), limits=self._limits)
            except BaseException:
                response = _protocol_error(
                    reply_to=message.id,
                    code="runtime_error",
                    message="runtime command failed",
                    retryable=False,
                )

            with self._lock:
                current_inflight = self._inflight.get(replay_key)
                if generation != self._generation or self._stop.is_set():
                    if current_inflight is inflight_entry:
                        self._inflight.pop(replay_key, None)
                    return
                if current_inflight is not inflight_entry:
                    return
                inflight = self._inflight.pop(replay_key)
                routes = list(inflight.routes)
                live_routes = [
                    candidate
                    for candidate in routes
                    if (
                        (current := self._routes.get(candidate.route)) is not None
                        and current.principal_id == candidate.principal_id
                        and current.session_id == candidate.session_id
                    )
                ]
                if (
                    response.type == "turn.accepted"
                    and receipt is not None
                    and receipt.turn_id in inflight.backpressured_turn_ids
                ):
                    turn_key = (replay_key[0], receipt.turn_id)
                    self._early_turn_events.pop(turn_key, None)
                    self._turns_awaiting_accept.discard(turn_key)
                    owner_route = self._turn_routes.get(turn_key)
                    if owner_route is None or any(candidate.route == owner_route for candidate in routes):
                        self._turn_routes.pop(turn_key, None)
                    response = _protocol_error(
                        reply_to=message.id,
                        code="server_backpressure",
                        message="too many turn events are awaiting acceptance",
                        retryable=True,
                    )
                if response.turn_id and live_routes:
                    latest = live_routes[-1]
                    turn_key = (latest.principal_id, response.turn_id)
                    self._retired_turns.pop(turn_key, None)
                    self._turn_routes[turn_key] = latest.route
                    if response.type == "turn.accepted":
                        self._turns_awaiting_accept.add(turn_key)
                self._remember_response(replay_key, command, response)

            delivery_routes = live_routes
            if isinstance(command, SubmitTurn) and live_routes:
                delivery_routes = [live_routes[-1]]
            for candidate in delivery_routes:
                self._enqueue_outbound(
                    candidate.route,
                    self._response_for_route(response, candidate.route),
                )

        future.add_done_callback(completed)

    def _drain_runtime_events(self, socket: zmq.Socket) -> None:
        subscription = self._event_subscription
        if subscription is None:
            return
        self._drain_runtime_subscription(
            socket,
            subscription,
            principal_id=self._principal.principal_id,
        )

    def _drain_runtime_subscription(
        self,
        socket: zmq.Socket,
        subscription,
        *,
        principal_id: str,
    ) -> None:
        for envelope in subscription.drain(limit=32):
            event = envelope.event
            route = None
            audio_output_event = isinstance(
                event,
                (
                    events.AudioOutputStarted,
                    events.AudioOutputChunk,
                    events.AudioOutputFinished,
                ),
            )
            payloads: tuple[bytes, ...] = ()
            if type(event) is events.AudioOutputChunk:
                payloads = (event.pcm,)
            if event.turn_id:
                with self._lock:
                    turn_key = (principal_id, event.turn_id)
                    if turn_key in self._turns_awaiting_accept:
                        route = self._turn_routes.get(turn_key)
                        state = self._routes.get(route) if route is not None else None
                        if audio_output_event and (
                            state is None or not state.ready or not state.audio_output
                        ):
                            continue
                        buffered = self._buffer_early_turn_event(
                            principal_id,
                            event.turn_id,
                            (envelope, payloads),
                        )
                        if not buffered:
                            self._fail_queued_turn_accept_backpressure_locked(
                                principal_id,
                                event.turn_id,
                            )
                        continue
                    route = self._turn_routes.get(turn_key)
                    if route is None:
                        if turn_key in self._retired_turns:
                            continue
                        pending_accepts = [
                            inflight
                            for (inflight_principal, _request_id), inflight in self._inflight.items()
                            if inflight_principal == principal_id
                            and isinstance(inflight.command, SubmitTurn)
                            and inflight.command.conversation_id == event.conversation_id
                        ]
                        if pending_accepts:
                            if audio_output_event:
                                audio_capable = any(
                                    (
                                        (state := self._routes.get(candidate.route)) is not None
                                        and state.ready
                                        and state.principal_id == candidate.principal_id
                                        and state.session_id == candidate.session_id
                                        and state.audio_output
                                    )
                                    for inflight in pending_accepts
                                    for candidate in inflight.routes
                                )
                                if not audio_capable:
                                    continue
                            buffered = self._buffer_early_turn_event(
                                principal_id,
                                event.turn_id,
                                (envelope, payloads),
                            )
                            if not buffered:
                                for inflight in pending_accepts:
                                    inflight.backpressured_turn_ids.add(event.turn_id)
                            continue
                        if event.conversation_id:
                            matches = [
                                candidate
                                for candidate, state in self._routes.items()
                                if state.ready
                                and state.principal_id == principal_id
                                and state.conversation_id == event.conversation_id
                            ]
                            if len(matches) == 1:
                                route = matches[0]
            if route is None and event.turn_id is None and event.conversation_id:
                with self._lock:
                    matches = [
                        candidate
                        for candidate, state in self._routes.items()
                        if state.ready
                        and state.principal_id == principal_id
                        and state.conversation_id == event.conversation_id
                    ]
                    if len(matches) == 1:
                        route = matches[0]
            if route is None:
                continue
            state = self._routes.get(route)
            if state is None or not state.ready:
                continue
            try:
                message = runtime_event_to_message(
                    envelope,
                    message_id=_message_id(),
                    timestamp_ns=_now_ns(),
                    negotiated_version=state.protocol_version,
                )
            except RuntimeCodecError:
                continue
            if audio_output_event and not state.audio_output:
                continue
            tool_run_id = getattr(event, "tool_run_id", None)
            if isinstance(event, events.ToolWaitingForUser) and tool_run_id:
                owner_key = (principal_id, tool_run_id)
                if (
                    owner_key not in self._approval_owners
                    and len(self._approval_owners) >= self._config.pending_request_limit
                ):
                    continue
                self._approval_owners[owner_key] = _ApprovalOwner(
                    route=route,
                    session_id=state.session_id,
                )
            wire_message = self._response_for_route(message, route)
            try:
                if event.turn_id is not None:
                    encode_message(wire_message, payloads=payloads, limits=self._limits)
                    self._enqueue_outbound(route, wire_message, payloads)
                else:
                    self._send(socket, route, wire_message, payloads)
            except ProtocolValidationError:
                logger.warning(
                    "Dropping undeliverable %s event for route turn %s",
                    message.type,
                    event.turn_id,
                    exc_info=True,
                )
                continue
            if isinstance(
                event,
                (events.ToolStarted, events.ToolCompleted, events.ToolFailed, events.ToolCancelled),
            ) and tool_run_id:
                self._approval_owners.pop((principal_id, tool_run_id), None)

    def _release_turn_events_after_accept(self, route: bytes, turn_id: str) -> None:
        while True:
            with self._lock:
                state = self._routes.get(route)
                if state is None or not state.ready:
                    return
                key = (state.principal_id, turn_id)
                if self._turn_routes.get(key) != route:
                    return
                held_batch = list(self._early_turn_events.pop(key, ()))
                if not held_batch:
                    self._turns_awaiting_accept.discard(key)
                    return
            for held_envelope, held_payloads in held_batch:
                with self._lock:
                    state = self._routes.get(route)
                    if state is None or not state.ready:
                        return
                try:
                    held_message = runtime_event_to_message(
                        held_envelope,
                        message_id=_message_id(),
                        timestamp_ns=_now_ns(),
                        negotiated_version=state.protocol_version,
                    )
                except RuntimeCodecError:
                    continue
                approval_key = None
                if held_message.type in {
                    "audio.output.start",
                    "audio.output.chunk",
                    "audio.output.done",
                }:
                    with self._lock:
                        state = self._routes.get(route)
                        if state is None or not state.ready or not state.audio_output:
                            continue
                if held_message.type == "tool.waiting":
                    tool_run_id = dict(held_message.body or {}).get("tool_run_id")
                    if isinstance(tool_run_id, str) and tool_run_id:
                        with self._lock:
                            state = self._routes.get(route)
                            if state is None or not state.ready:
                                return
                            approval_key = (state.principal_id, tool_run_id)
                            if (
                                approval_key not in self._approval_owners
                                and len(self._approval_owners) >= self._config.pending_request_limit
                            ):
                                logger.warning(
                                    "Tool approval capacity full; refusing held approval "
                                    "principal=%s turn_id=%s tool_run_id=%s",
                                    state.principal_id,
                                    turn_id,
                                    tool_run_id,
                                )
                                return
                            self._approval_owners[approval_key] = _ApprovalOwner(
                                route=route,
                                session_id=state.session_id,
                            )
                if not self._enqueue_outbound(
                    route,
                    self._response_for_route(held_message, route),
                    held_payloads,
                ):
                    if approval_key is not None:
                        with self._lock:
                            owner = self._approval_owners.get(approval_key)
                            if owner is not None and owner.route == route:
                                self._approval_owners.pop(approval_key, None)
                    return

    def _fail_queued_turn_accept_backpressure_locked(
        self,
        principal_id: str,
        turn_id: str,
    ) -> None:
        key = (principal_id, turn_id)
        route = self._turn_routes.get(key)
        if route is None:
            self._early_turn_events.pop(key, None)
            self._turns_awaiting_accept.discard(key)
            return
        outbound = self._route_outbound.get(route)
        replaced = False
        if outbound is not None:
            for index, queued in enumerate(outbound):
                if queued.message.type == "turn.accepted" and queued.message.turn_id == turn_id:
                    response = self._response_for_route(
                        _protocol_error(
                            reply_to=queued.message.reply_to,
                            code="server_backpressure",
                            message="too many turn events are awaiting acceptance",
                            retryable=True,
                        ),
                        route,
                    )
                    outbound[index] = _GatewayOutbound(message=response)
                    replaced = True
                    break
        self._mark_turn_retired_locked(key)
        self._early_turn_events.pop(key, None)
        self._turns_awaiting_accept.discard(key)
        self._turn_routes.pop(key, None)
        if not replaced:
            logger.warning(
                "Acceptance overflow had no queued barrier; refusing stale turn "
                "principal=%s turn_id=%s",
                principal_id,
                turn_id,
            )

    def _retire_turn_after_terminal_locked(self, route: bytes, turn_id: str) -> None:
        state = self._routes.get(route)
        if state is None:
            return
        key = (state.principal_id, turn_id)
        if self._turn_routes.get(key) != route:
            return
        self._mark_turn_retired_locked(key)
        self._turn_routes.pop(key, None)
        self._early_turn_events.pop(key, None)
        self._turns_awaiting_accept.discard(key)
        outbound = self._route_outbound.get(route)
        if outbound is not None:
            retained = [
                queued
                for queued in outbound
                if queued.message.turn_id != turn_id
            ]
            if len(retained) != len(outbound):
                outbound.clear()
                outbound.extend(retained)
            if not outbound:
                self._route_outbound.pop(route, None)

    def _drain_outbound(self, socket: zmq.Socket) -> None:
        sent = 0
        while sent < 32:
            with self._lock:
                if not self._route_outbound:
                    return
                route = next(iter(self._route_outbound))
                outbound = self._route_outbound[route]
                self._route_outbound.move_to_end(route)
                if not outbound:
                    self._route_outbound.pop(route, None)
                    continue
                item = outbound[0]
            if not self._send(
                socket,
                route,
                item.message,
                item.payloads,
                queue_on_again=False,
            ):
                return
            release_turn_id = None
            with self._lock:
                current = self._route_outbound.get(route)
                if current is outbound and outbound and outbound[0] is item:
                    outbound.popleft()
                    if not outbound:
                        self._route_outbound.pop(route, None)
                    if item.message.type == "turn.accepted" and item.message.turn_id:
                        release_turn_id = item.message.turn_id
                    elif item.message.type == "turn.completed" and item.message.turn_id:
                        self._retire_turn_after_terminal_locked(route, item.message.turn_id)
            sent += 1
            if release_turn_id is not None:
                self._release_turn_events_after_accept(route, release_turn_id)

    def _send(
        self,
        socket: zmq.Socket,
        route: bytes,
        message: ProtocolMessage,
        payloads: Sequence[bytes] = (),
        *,
        queue_on_again: bool = True,
    ) -> bool:
        try:
            socket.send_multipart(
                [route, *encode_message(message, payloads=payloads, limits=self._limits)],
                flags=zmq.NOBLOCK,
            )
        except zmq.Again as error:
            logger.warning(
                "outbound send failed: %s message=%s stream_id=%s turn_id=%s",
                type(error).__name__,
                message.type,
                message.stream_id,
                message.turn_id,
            )
            if queue_on_again:
                self._enqueue_outbound(route, message, payloads)
            return False
        except zmq.ZMQError as error:
            logger.warning(
                "outbound send failed: %s errno=%s message=%s stream_id=%s turn_id=%s",
                type(error).__name__,
                getattr(error, "errno", "?"),
                message.type,
                message.stream_id,
                message.turn_id,
            )
            self._drop_route(route)
            return False
        return True

    def close(self, timeout: Optional[float] = None) -> None:
        with self._lock:
            pending_actions = tuple(self._device_actions.values())
            self._device_actions.clear()
        for pending in pending_actions:
            if not pending.future.done():
                pending.future.set_exception(ClientDisconnected("gateway closed"))
        self._stop.set()
        thread = self._thread
        if thread is not None:
            thread.join(self._config.request_timeout if timeout is None else max(0.0, timeout))
            if thread.is_alive():
                raise TimeoutError("gateway owner thread did not stop")
        if self._owns_context and not self._context.closed:
            self._context.term()


class _PendingKind(str, enum.Enum):
    HELLO = "hello"
    PING = "ping"
    STATUS = "status"
    CONVERSATION = "conversation"
    COMMAND = "command"
    AUDIO = "audio"


@dataclass
class _Pending:
    kind: _PendingKind
    future: concurrent.futures.Future
    context_response_type: Optional[str] = None
    context_conversation_id: Optional[str] = None
    context_reference: Optional[str] = None


@dataclass(frozen=True)
class _ClientOutbound:
    message: ProtocolMessage
    payloads: tuple[bytes, ...] = ()


def _client_import_message(
    command: RuntimeCommand,
    session_id: str,
    *,
    timestamp_ns: Optional[int] = None,
) -> tuple[ProtocolMessage, tuple[bytes, ...]]:
    """Encode one import runtime command into the wire shape ZaraImportWire.kt pins.

    Field-for-field mirror of the android encoder: begin carries
    {upload_id, name, size_bytes}; chunks are single application/octet-stream
    payload frames with stream_id=upload_id and seq from 1; commit carries the
    streaming digest; run/forget carry the consent flags verbatim (forget
    omits channel_id when empty, matching the optional Kotlin field).
    """
    moment = _now_ns() if timestamp_ns is None else int(timestamp_ns)
    if isinstance(command, ImportUploadBegin):
        message = ProtocolMessage(
            type="import.upload.begin",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=0,
            body={
                "name": command.name,
                "size_bytes": command.size_bytes,
                "upload_id": command.upload_id,
            },
        )
        return message, ()
    if isinstance(command, ImportUploadChunk):
        message = ProtocolMessage(
            type="import.upload.chunk",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=1,
            stream_id=command.upload_id,
            seq=command.seq,
            content_type=IMPORT_UPLOAD_CONTENT_TYPE,
        )
        return message, (command.payload,)
    if isinstance(command, ImportUploadCommit):
        message = ProtocolMessage(
            type="import.upload.commit",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=0,
            body={"sha256": command.sha256, "upload_id": command.upload_id},
        )
        return message, ()
    if isinstance(command, ImportUploadCancel):
        message = ProtocolMessage(
            type="import.upload.cancel",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=0,
            body={"upload_id": command.upload_id},
        )
        return message, ()
    if isinstance(command, ImportRun):
        message = ProtocolMessage(
            type="import.run",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=0,
            body={
                "consent": command.consent,
                "dry_run": command.dry_run,
                "exclude_conversation_ids": list(command.exclude_conversation_ids),
                "provider": command.provider,
                "upload_id": command.upload_id,
            },
        )
        return message, ()
    if isinstance(command, ImportForget):
        body = {"consent": command.consent, "source": command.source}
        if command.channel_id:
            body["channel_id"] = command.channel_id
        message = ProtocolMessage(
            type="import.forget",
            id=command.request_id,
            session_id=session_id,
            timestamp_ns=moment,
            payload_count=0,
            body=body,
        )
        return message, ()
    raise TypeError("ZmqZaraClient does not support this runtime command in ZARA/1 v1")


class ZmqZaraClient(ZaraClient):
    """Thread-owned DEALER client implementing the existing ZaraClient seam."""

    def __init__(
        self,
        endpoint: str,
        *,
        context: Optional[zmq.Context] = None,
        config: Optional[TransportConfig] = None,
        limits: Optional[ProtocolLimits] = None,
        voice_output=None,
        audio_output_formats: Optional[list[dict[str, object]]] = None,
        curve_client: Optional[CurveClientConfig] = None,
    ) -> None:
        if not isinstance(endpoint, str) or not endpoint.strip():
            raise ValueError("endpoint must be a non-empty string")
        self._endpoint = endpoint
        self._context = context or zmq.Context()
        self._owns_context = context is None
        self._config = config or TransportConfig()
        self._limits = limits or ProtocolLimits()
        if curve_client is not None and not isinstance(curve_client, CurveClientConfig):
            raise TypeError("curve_client must be CurveClientConfig")
        self._curve_client = curve_client
        self._voice_output = voice_output
        self._audio_output_formats = _normalize_audio_output_formats(
            audio_output_formats or [_DEFAULT_AUDIO_OUTPUT_FORMAT]
        )
        self._audio_output_format: Optional[dict[str, object]] = None
        self._routing_id = uuid.uuid4().hex.encode("ascii")
        self._bus = bridge.RuntimeEventBus()
        self._subscriptions: weakref.WeakSet[bridge.RuntimeEventSubscription] = weakref.WeakSet()
        self._state = ZaraClientState.NEW
        self._state_lock = threading.RLock()
        self._thread: Optional[threading.Thread] = None
        self._stop = threading.Event()
        self._outbound: queue.Queue[_ClientOutbound] = queue.Queue(maxsize=self._config.sndhwm)
        self._pending: dict[str, _Pending] = {}
        self._pending_lock = threading.RLock()
        self._session_id: Optional[str] = None
        self._conversation_id: Optional[str] = None
        self._started: concurrent.futures.Future = concurrent.futures.Future()
        self._active_voice_outputs: dict[str, dict[str, object]] = {}
        self._cancelled_voice_turns: OrderedDict[str, None] = OrderedDict()
        self._handshake_queue: list[tuple[RuntimeCommand, concurrent.futures.Future]] = []
        self._handshake_lock = threading.RLock()

    @property
    def state(self) -> ZaraClientState:
        with self._state_lock:
            return self._state

    @property
    def session_id(self) -> Optional[str]:
        return self._session_id

    @property
    def audio_output_format(self) -> Optional[dict[str, object]]:
        if self._audio_output_format is None:
            return None
        return dict(self._audio_output_format)

    @property
    def is_alive(self) -> bool:
        thread = self._thread
        return bool(thread and thread.is_alive())

    def start(self) -> concurrent.futures.Future:
        with self._state_lock:
            if self._state is ZaraClientState.READY:
                completed = concurrent.futures.Future()
                completed.set_result(True)
                return completed
            if self._state is ZaraClientState.STARTING:
                return self._started
            if self._state not in {ZaraClientState.NEW, ZaraClientState.STOPPED}:
                raise ClientNotReady(f"client cannot start from {self._state.value}")
            if self._owns_context and self._context.closed:
                self._context = zmq.Context()
            self._state = ZaraClientState.STARTING
        self._session_id = None
        self._audio_output_format = None
        self._outbound = queue.Queue(maxsize=self._config.sndhwm)
        self._active_voice_outputs.clear()
        self._cancelled_voice_turns.clear()
        self._stop.clear()
        self._started = concurrent.futures.Future()
        self._thread = threading.Thread(target=self._run, name="zara-zmq-client", daemon=True)
        self._thread.start()
        return self._started

    def _run(self) -> None:
        socket = self._context.socket(zmq.DEALER)
        apply_socket_options(socket, self._config, router=False)
        if self._curve_client is not None:
            configure_curve_client_socket(socket, self._curve_client)
        socket.setsockopt(zmq.IDENTITY, self._routing_id)
        poller = zmq.Poller()
        try:
            socket.connect(self._endpoint)
            poller.register(socket, zmq.POLLIN)
            hello_id = _message_id()
            with self._pending_lock:
                self._pending[hello_id] = _Pending(_PendingKind.HELLO, self._started)
            socket.send_multipart(
                encode_message(
                    ProtocolMessage(
                        type="hello",
                        id=hello_id,
                        timestamp_ns=_now_ns(),
                        payload_count=0,
                        body={
                            "versions": [1, 2, 3, 4],
                            "audio_output_formats": [
                                dict(format_spec) for format_spec in self._audio_output_formats
                            ],
                        },
                    ),
                    limits=self._limits,
                )
            )
            deadline = time.monotonic() + self._config.request_timeout
            while not self._stop.is_set():
                self._expire_start(deadline)
                self._drain_client_outbound(socket)
                ready = dict(poller.poll(self._config.poll_interval_ms))
                if ready.get(socket) == zmq.POLLIN:
                    self._receive(socket)
        except BaseException as error:
            if not self._started.done():
                self._started.set_exception(error)
            self._fail_handshake_queue(error)
            with self._state_lock:
                if self._state is not ZaraClientState.STOPPING:
                    self._state = ZaraClientState.FAILED
        finally:
            socket.close(self._config.linger_ms)
            self._fail_pending(ClientDisconnected("client transport stopped"))
            self._fail_handshake_queue(ClientDisconnected("client transport stopped"))
            with self._state_lock:
                if self._state is ZaraClientState.STOPPING:
                    self._state = ZaraClientState.STOPPED

    def _expire_start(self, deadline: float) -> None:
        if self.state is not ZaraClientState.STARTING or time.monotonic() < deadline:
            return
        error = ClientDisconnected("ZARA/1 handshake timed out")
        if not self._started.done():
            self._started.set_exception(error)
        with self._state_lock:
            self._state = ZaraClientState.FAILED
        self._stop.set()
        self._fail_handshake_queue(ClientNotReady("client handshake is not ready"))

    def _drain_client_outbound(self, socket: zmq.Socket) -> None:
        for _ in range(32):
            try:
                outbound = self._outbound.get_nowait()
            except queue.Empty:
                return
            socket.send_multipart(
                encode_message(
                    outbound.message,
                    payloads=outbound.payloads,
                    limits=self._limits,
                )
            )

    def _receive(self, socket: zmq.Socket) -> None:
        frames = socket.recv_multipart()
        decoded = decode_message(frames, limits=self._limits)
        message = decoded.message
        if (
            message.type.startswith("tool.")
            and self._session_id is not None
            and message.session_id != self._session_id
        ):
            return
        if message.reply_to:
            with self._pending_lock:
                pending = self._pending.pop(message.reply_to, None)
            if pending is None:
                return
            self._resolve_pending(pending, message)
            return
        if self._handle_voice_output(message, decoded.payloads):
            return
        if message.type == "turn.cancelled":
            self._cancel_voice_output(message)
        self._publish_runtime_event(message)

    def _remember_cancelled_voice_turn(self, turn_id: str) -> None:
        self._cancelled_voice_turns[turn_id] = None
        self._cancelled_voice_turns.move_to_end(turn_id)
        while len(self._cancelled_voice_turns) > self._config.idempotency_cache_size:
            self._cancelled_voice_turns.popitem(last=False)

    def _cancel_voice_output(self, message: ProtocolMessage) -> None:
        turn_id = message.turn_id
        if not turn_id:
            return
        self._stop_voice_output_turn(turn_id)

    def _stop_voice_output_turn(self, turn_id: str) -> None:
        common = self._active_voice_outputs.pop(turn_id, None)
        self._remember_cancelled_voice_turn(turn_id)
        if common is not None and self._voice_output is not None:
            try:
                self._voice_output.cancel(**common)
            except Exception:
                logger.exception("Voice output cancel failed for turn %s", turn_id)

    def _barge_in_active_voice_outputs(self) -> None:
        for turn_id in tuple(self._active_voice_outputs):
            self._stop_voice_output_turn(turn_id)
            self.submit(CancelTurn(turn_id=turn_id))

    def _handle_voice_output(
        self,
        message: ProtocolMessage,
        payloads: tuple[bytes, ...],
    ) -> bool:
        if message.type not in {
            "audio.output.start",
            "audio.output.chunk",
            "audio.output.done",
        }:
            return False
        turn_id = message.turn_id
        if turn_id and turn_id in self._cancelled_voice_turns:
            return True
        if self._voice_output is None:
            return True
        common = {
            "conversation_id": message.conversation_id,
            "turn_id": turn_id,
            "stream_id": message.stream_id,
            "trace_id": message.trace_id,
        }
        if message.type == "audio.output.start":
            output_format = dict(message.body or {})
            if output_format != self._audio_output_format:
                return True
            if turn_id:
                self._active_voice_outputs[turn_id] = common
            self._voice_output.start(format=output_format, **common)
        elif message.type == "audio.output.chunk":
            self._voice_output.chunk(payloads[0], seq=message.seq, **common)
        else:
            if turn_id:
                self._active_voice_outputs.pop(turn_id, None)
            self._voice_output.finish(**common)
        return True

    def _resolve_pending(self, pending: _Pending, message: ProtocolMessage) -> None:
        if message.type == "protocol.error":
            body = message.body or {}
            pending.future.set_exception(
                ProtocolRemoteError(
                    str(body.get("code", "protocol_error")),
                    str(body.get("message", "remote protocol error")),
                    retryable=bool(body.get("retryable", False)),
                )
            )
            if pending.kind is _PendingKind.HELLO:
                with self._state_lock:
                    self._state = ZaraClientState.FAILED
                self._stop.set()
            return
        if pending.context_response_type is not None:
            if (message.type != pending.context_response_type
                    or message.session_id != self._session_id
                    or message.conversation_id != pending.context_conversation_id
                    or (pending.context_reference is not None
                        and (message.body or {}).get("context_id") != pending.context_reference)):
                pending.future.set_exception(ProtocolValidationError("invalid context command response"))
                return
        if pending.kind is _PendingKind.HELLO:
            if message.type != "hello.ok" or not message.session_id:
                pending.future.set_exception(ProtocolValidationError("invalid hello response"))
                self._stop.set()
                return
            body = message.body or {}
            try:
                selected_audio_output = _normalize_audio_output_format(
                    body.get("audio_output_format")
                )
            except ValueError:
                pending.future.set_exception(
                    ProtocolValidationError("invalid negotiated audio output format")
                )
                self._stop.set()
                return
            if selected_audio_output not in self._audio_output_formats:
                pending.future.set_exception(
                    ProtocolValidationError("server selected unadvertised audio output format")
                )
                self._stop.set()
                return
            self._audio_output_format = selected_audio_output
            self._session_id = message.session_id
            with self._state_lock:
                self._state = ZaraClientState.READY
            pending.future.set_result(True)
            self._flush_handshake_queue()
            return
        if pending.kind is _PendingKind.PING:
            if message.type != "pong":
                pending.future.set_exception(ProtocolValidationError("invalid ping response"))
            else:
                pending.future.set_result(message)
            return
        if pending.kind is _PendingKind.STATUS:
            body = message.body or {}
            state = body.get("state")
            if message.type != "runtime.status.ok" or not isinstance(state, str) or not state:
                pending.future.set_exception(ProtocolValidationError("invalid runtime status response"))
            else:
                pending.future.set_result(state)
            return
        if pending.kind is _PendingKind.CONVERSATION:
            if message.type != "conversation.opened" or not message.conversation_id:
                pending.future.set_exception(ProtocolValidationError("invalid conversation response"))
            else:
                pending.future.set_result(message.conversation_id)
            return
        if pending.kind is _PendingKind.COMMAND:
            if message.type not in {
                "turn.accepted",
                "turn.cancel.accepted",
                "tool.approve.accepted",
                "tool.reject.accepted",
                "approval.policy.accepted",
                "approval.always.accepted",
                "approval.always.clear.accepted",
                "approval.inputs.accepted",
                "file.access.accepted",
                "prolog.query.completed",
                "plugin.catalog.completed",
                "chats.list.completed",
                "chats.read.completed",
                "context.text.acquired",
                "context.text.revoked",
                "context.usage.ok",
                "context.compact.ok",
                "context.compaction.ok",
                "import.upload.accepted",
                "import.upload.chunk.accepted",
                "import.upload.committed",
                "import.upload.cancelled",
                "import.run.completed",
                "import.forget.completed",
                "provider.selected",
                "provider.catalog.completed",
                "conversation.pinned",
                "conversation.pin.snapshot",
                "conversation.skills.accepted",
                "skill.catalog.completed",
            }:
                pending.future.set_exception(ProtocolValidationError("invalid command response"))
            else:
                if message.type == "import.upload.accepted":
                    body = message.body or {}
                    chunk_size = body.get("chunk_size")
                    upload_id = body.get("upload_id")
                    if (
                        isinstance(chunk_size, bool)
                        or not isinstance(chunk_size, int)
                        or chunk_size <= 0
                        or not isinstance(upload_id, str)
                        or not upload_id
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid import upload response")
                        )
                    else:
                        pending.future.set_result(
                            ImportUploadAcceptedReceipt(
                                request_id=message.reply_to or "",
                                upload_id=upload_id,
                                chunk_size=chunk_size,
                            )
                        )
                    return
                if message.type == "import.upload.chunk.accepted":
                    body = message.body or {}
                    seq = body.get("seq")
                    received_bytes = body.get("received_bytes")
                    upload_id = body.get("upload_id")
                    if (
                        isinstance(seq, bool)
                        or not isinstance(seq, int)
                        or seq < 1
                        or isinstance(received_bytes, bool)
                        or not isinstance(received_bytes, int)
                        or received_bytes < 0
                        or not isinstance(upload_id, str)
                        or not upload_id
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid import chunk response")
                        )
                    else:
                        pending.future.set_result(
                            ImportUploadChunkAcceptedReceipt(
                                request_id=message.reply_to or "",
                                upload_id=upload_id,
                                seq=seq,
                                received_bytes=received_bytes,
                            )
                        )
                    return
                if message.type == "import.upload.committed":
                    body = message.body or {}
                    received_bytes = body.get("received_bytes")
                    sha256_verified = body.get("sha256_verified")
                    upload_id = body.get("upload_id")
                    if (
                        isinstance(received_bytes, bool)
                        or not isinstance(received_bytes, int)
                        or received_bytes < 0
                        or type(sha256_verified) is not bool
                        or not isinstance(upload_id, str)
                        or not upload_id
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid import commit response")
                        )
                    else:
                        pending.future.set_result(
                            ImportUploadCommittedReceipt(
                                request_id=message.reply_to or "",
                                upload_id=upload_id,
                                received_bytes=received_bytes,
                                sha256_verified=sha256_verified,
                            )
                        )
                    return
                if message.type == "import.upload.cancelled":
                    body = message.body or {}
                    upload_id = body.get("upload_id")
                    if not isinstance(upload_id, str) or not upload_id:
                        pending.future.set_exception(
                            ProtocolValidationError("invalid import cancel response")
                        )
                    else:
                        pending.future.set_result(
                            ImportUploadCancelledReceipt(
                                request_id=message.reply_to or "", upload_id=upload_id
                            )
                        )
                    return
                if message.type in {"import.run.completed", "import.forget.completed"}:
                    body = message.body or {}
                    if "result" not in body or body["result"] is None:
                        pending.future.set_exception(
                            ProtocolValidationError("invalid import result response")
                        )
                    else:
                        pending.future.set_result(
                            ImportResultReceipt(
                                request_id=message.reply_to or "", result=body["result"]
                            )
                        )
                    return
                if message.type == "context.text.acquired":
                    pending.future.set_result(ContextAcquiredReceipt(
                        request_id=message.reply_to or "", context_id=message.body["context_id"],
                        conversation_id=message.conversation_id,
                    ))
                elif message.type == "context.text.revoked":
                    pending.future.set_result(ContextRevokedReceipt(
                        request_id=message.reply_to or "", context_id=message.body["context_id"],
                        revoked=message.body["revoked"],
                    ))
                elif message.type == "prolog.query.completed":
                    solutions = (message.body or {}).get("solutions")
                    if not isinstance(solutions, list) or any(
                        not isinstance(solution, dict) for solution in solutions
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid Prolog query response")
                        )
                    else:
                        pending.future.set_result(
                            PrologQueryReceipt(
                                request_id=message.reply_to or "",
                                solutions=tuple(solutions),
                            )
                        )
                elif message.type == "approval.policy.accepted":
                    body = message.body or {}
                    policy = body.get("policy")
                    allowed_tools = body.get("allowed_tools")
                    if not isinstance(policy, str) or not policy or not isinstance(allowed_tools, list):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid approval policy response")
                        )
                    else:
                        pending.future.set_result(
                            ApprovalPolicyReceipt(
                                request_id=message.reply_to or "",
                                conversation_id=message.conversation_id or str(body.get("conversation_id", "")),
                                policy=policy,
                                allowed_tools=tuple(
                                    tool for tool in allowed_tools if isinstance(tool, str)
                                ),
                            )
                        )
                elif message.type == "approval.always.clear.accepted":
                    body = message.body or {}
                    policy = body.get("policy")
                    allowed_tools = body.get("allowed_tools")
                    revoked = body.get("revoked")
                    if (
                        not isinstance(policy, str)
                        or not policy
                        or not isinstance(allowed_tools, list)
                        or type(revoked) is not bool
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid approval revocation response")
                        )
                    else:
                        pending.future.set_result(
                            ApprovalPolicyReceipt(
                                request_id=message.reply_to or "",
                                conversation_id=str(body.get("conversation_id", "")),
                                policy=policy,
                                allowed_tools=tuple(
                                    tool for tool in allowed_tools if isinstance(tool, str)
                                ),
                                revoked=revoked,
                            )
                        )
                elif message.type == "file.access.accepted":
                    body = message.body or {}
                    mode = body.get("mode")
                    revision = body.get("revision")
                    conversation_id = body.get("conversation_id")
                    if (
                        not isinstance(mode, str)
                        or not isinstance(conversation_id, str)
                        or isinstance(revision, bool)
                        or not isinstance(revision, int)
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid file access response")
                        )
                    else:
                        pending.future.set_result(
                            FileAccessReceipt(
                                request_id=message.reply_to or "",
                                conversation_id=conversation_id,
                                mode=mode,
                                revision=revision,
                            )
                        )
                elif message.type == "approval.inputs.accepted":
                    body = message.body or {}
                    tool_name = body.get("tool_name")
                    inputs = body.get("inputs")
                    if not isinstance(tool_name, str) or not isinstance(inputs, str):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid approval inputs response")
                        )
                    else:
                        pending.future.set_result(
                            ApprovalInputsReceipt(
                                request_id=message.reply_to or "",
                                tool_name=tool_name,
                                inputs=inputs,
                            )
                        )
                elif message.type == "plugin.catalog.completed":
                    try:
                        entries = plugin_catalog_entries_from_wire(message.body or {})
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid plugin catalog response: {error}")
                        )
                    else:
                        pending.future.set_result(
                            PluginCatalogReceipt(
                                request_id=message.reply_to or "",
                                entries=entries,
                                truncated=bool((message.body or {}).get("truncated", False)),
                            )
                        )
                elif message.type == "provider.selected":
                    body = message.body or {}
                    provider = body.get("provider")
                    model = body.get("model")
                    applied = body.get("applied")
                    error = body.get("error")
                    if (
                        not isinstance(provider, str)
                        or not provider
                        or not isinstance(model, str)
                        or not isinstance(error, str)
                        or type(applied) is not bool
                    ):
                        pending.future.set_exception(
                            ProtocolValidationError("invalid provider selection response")
                        )
                    else:
                        pending.future.set_result(
                            ProviderSelectionReceipt(
                                request_id=message.reply_to or "",
                                provider=provider,
                                model=model,
                                applied=applied,
                                error=error,
                            )
                        )
                elif message.type == "provider.catalog.completed":
                    body = message.body or {}
                    try:
                        providers = provider_catalog_entries_from_wire(body)
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid provider catalog response: {error}")
                        )
                    else:
                        active = body.get("active")
                        active_provider = None
                        active_model = None
                        if isinstance(active, dict):
                            active_provider = active.get("provider")
                            active_model = active.get("model")
                            if not isinstance(active_provider, str) or not isinstance(active_model, str):
                                pending.future.set_exception(
                                    ProtocolValidationError("invalid provider catalog response")
                                )
                                return
                        pending.future.set_result(
                            ProviderCatalogReceipt(
                                request_id=message.reply_to or "",
                                providers=providers,
                                active_provider=active_provider,
                                active_model=active_model,
                            )
                        )
                elif message.type in (
                    "conversation.pinned",
                    "conversation.pin.snapshot",
                    "conversation.skills.accepted",
                    "skill.catalog.completed",
                ):
                    body = message.body or {}
                    try:
                        if message.type == "conversation.pinned":
                            receipt = conversation_pinned_from_wire(body, request_id=message.reply_to or "")
                        elif message.type == "conversation.pin.snapshot":
                            receipt = conversation_pin_from_wire(body, request_id=message.reply_to or "")
                        elif message.type == "conversation.skills.accepted":
                            receipt = skills_receipt_from_wire(body, request_id=message.reply_to or "")
                        else:
                            receipt = skill_catalog_from_wire(body, request_id=message.reply_to or "")
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid conversation pin response: {error}")
                        )
                    else:
                        pending.future.set_result(receipt)
                elif message.type == "chats.list.completed":
                    try:
                        chats = chat_list_from_wire(message.body or {})
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid chat list response: {error}")
                        )
                    else:
                        pending.future.set_result(
                            ChatListReceipt(
                                request_id=message.reply_to or "",
                                chats=chats,
                                truncated=bool((message.body or {}).get("truncated", False)),
                            )
                        )
                elif message.type == "chats.read.completed":
                    try:
                        record = chat_record_from_wire(message.body or {})
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid chat record response: {error}")
                        )
                    else:
                        pending.future.set_result(
                            ChatRecordReceipt(
                                request_id=message.reply_to or "",
                                record=record,
                            )
                        )
                elif message.type in {
                    "context.usage.ok",
                    "context.compact.ok",
                    "context.compaction.ok",
                }:
                    try:
                        snapshot = context_usage_from_wire(message.body or {})
                    except (RuntimeCodecError, KeyError, TypeError, ValueError) as error:
                        pending.future.set_exception(
                            ProtocolValidationError(f"invalid context usage response: {error}")
                        )
                    else:
                        request_id = message.reply_to or ""
                        if message.type == "context.compact.ok":
                            body = message.body or {}
                            changed = body.get("changed")
                            before = body.get("before_tokens")
                            after = body.get("after_tokens")
                            if (
                                type(changed) is not bool
                                or isinstance(before, bool) or not isinstance(before, int)
                                or isinstance(after, bool) or not isinstance(after, int)
                            ):
                                pending.future.set_exception(
                                    ProtocolValidationError("invalid compaction response")
                                )
                            else:
                                pending.future.set_result(ContextCompactedReceipt(
                                    request_id=request_id,
                                    snapshot=snapshot,
                                    changed=changed,
                                    before_tokens=before,
                                    after_tokens=after,
                                ))
                        elif message.type == "context.compaction.ok":
                            pending.future.set_result(ContextAutoCompactReceipt(
                                request_id=request_id, snapshot=snapshot,
                            ))
                        else:
                            pending.future.set_result(ContextUsageReceipt(
                                request_id=request_id, snapshot=snapshot,
                            ))
                else:
                    pending.future.set_result(
                        CommandReceipt(request_id=message.reply_to or "", turn_id=message.turn_id)
                    )
            return
        if pending.kind is _PendingKind.AUDIO:
            if message.type not in {
                "audio.input.started",
                "audio.input.accepted",
                "audio.input.committed",
                "audio.input.cancelled",
            }:
                pending.future.set_exception(ProtocolValidationError("invalid audio input response"))
            else:
                pending.future.set_result(message)

    def _publish_runtime_event(self, message: ProtocolMessage) -> None:
        body = message.body or {}
        common = {
            "turn_id": message.turn_id,
            "conversation_id": message.conversation_id,
        }
        event = None
        if message.type == "turn.started":
            event = events.TurnStarted(**common)
        elif message.type == "turn.cancelled":
            event = events.TurnCancelled(reason=str(body.get("reason", "")), **common)
        elif message.type == "turn.completed":
            if bool(body.get("success", False)):
                event = events.AgentCompleted(success=True, **common)
            else:
                event = events.AgentFailed(reason=str(body.get("reason", "")), **common)
        elif message.type == "assistant.started":
            event = events.AssistantStarted(**common)
        elif message.type == "assistant.delta":
            event = events.AssistantDelta(text=str(body.get("text", "")), **common)
        elif message.type == "assistant.thought":
            event = events.ReasoningDelta(
                text=str(body.get("text", ""))[: events.MAX_THOUGHT_CHARS], **common
            )
        elif message.type == "assistant.completed":
            event = events.AssistantComplete(
                text=str(body.get("text", "")),
                success=bool(body.get("success", False)),
                **common,
            )
        elif message.type == "assistant.response":
            event = events.ResponseText(
                text=str(body.get("text", "")),
                truncated=bool(body.get("truncated", False)),
                **common,
            )
        elif message.type == "voice.speech.started":
            event = events.VoiceSpeechStarted(
                stream_id=message.stream_id or "",
                trace_id=message.trace_id,
                pre_speech_samples=body["pre_speech_samples"],
                **common,
            )
        elif message.type == "voice.transcript.partial":
            event = events.VoiceTranscriptPartial(
                stream_id=message.stream_id or "",
                trace_id=message.trace_id,
                text=body["text"],
                **common,
            )
        elif message.type == "voice.speech.ended":
            event = events.VoiceSpeechEnded(
                stream_id=message.stream_id or "",
                trace_id=message.trace_id,
                reason=body["reason"],
                **common,
            )
        elif message.type == "voice.transcript.final":
            event = events.VoiceTranscriptFinal(
                stream_id=message.stream_id or "",
                trace_id=message.trace_id,
                text=body["text"],
                **common,
            )
        elif message.type == "runtime.error":
            event = events.RuntimeError(
                reason=str(body.get("reason", "")),
                fatal=bool(body.get("fatal", False)),
                **common,
            )
        elif message.type == "runtime.stopped":
            event = events.RuntimeStopped(reason=str(body.get("reason", "")), **common)
        elif message.type in {
            "tool.queued",
            "tool.waiting",
            "tool.started",
            "tool.completed",
            "tool.failed",
            "tool.cancelled",
        }:
            tool = {
                "tool_run_id": body["tool_run_id"],
                "tool_name": body["tool_name"],
            }
            wire_inputs = body.get("inputs")
            wire_diff = body.get("diff")
            if message.type == "tool.queued":
                event = events.ToolQueued(**tool, **common)
            elif message.type == "tool.waiting":
                event = events.ToolWaitingForUser(
                    kind=body["kind"],
                    prompt=body["prompt"],
                    **tool,
                    **common,
                )
            elif message.type == "tool.started":
                event = events.ToolStarted(
                    inputs=wire_inputs if isinstance(wire_inputs, str) else "",
                    **tool,
                    **common,
                )
            elif message.type == "tool.completed":
                wire_result = body.get("result")
                event = events.ToolCompleted(
                    success=body["success"],
                    result=wire_result if isinstance(wire_result, str) else "",
                    diff=wire_diff if isinstance(wire_diff, str) else "",
                    **tool,
                    **common,
                )
            elif message.type == "tool.failed":
                wire_result = body.get("result")
                event = events.ToolFailed(
                    reason=body["reason"],
                    result=wire_result if isinstance(wire_result, str) else "",
                    **tool,
                    **common,
                )
            else:
                event = events.ToolCancelled(reason=body["reason"], **tool, **common)
        if event is not None:
            self._bus.publish(event)

    def _request(
        self,
        message: ProtocolMessage,
        kind: _PendingKind,
        *,
        payloads: tuple[bytes, ...] = (),
    ) -> concurrent.futures.Future:
        if self.state is not ZaraClientState.READY:
            raise ClientNotReady("client handshake is not ready")
        future = concurrent.futures.Future()
        with self._pending_lock:
            if message.id in self._pending:
                raise ClientBackpressureError("request id is already pending")
            if len(self._pending) >= self._config.pending_request_limit:
                raise ClientBackpressureError("client pending request limit reached")
            context_response = {
                "context.text.acquire": "context.text.acquired",
                "context.text.revoke": "context.text.revoked",
            }.get(message.type)
            self._pending[message.id] = _Pending(
                kind, future, context_response_type=context_response,
                context_conversation_id=message.conversation_id if context_response else None,
                context_reference=(message.body or {}).get("context_id") if context_response else None,
            )
        try:
            self._outbound.put_nowait(_ClientOutbound(message, payloads))
        except queue.Full as error:
            with self._pending_lock:
                self._pending.pop(message.id, None)
            raise ClientBackpressureError("client outbound queue is full") from error
        return future

    def ping(self) -> concurrent.futures.Future:
        return self._request(
            ProtocolMessage(
                type="ping",
                id=_message_id(),
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
            _PendingKind.PING,
        )

    def runtime_status(self) -> concurrent.futures.Future:
        return self._request(
            ProtocolMessage(
                type="runtime.status",
                id=_message_id(),
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
            _PendingKind.STATUS,
        )

    def open_conversation(self, conversation_id: Optional[str] = None) -> concurrent.futures.Future:
        future = self._request(
            ProtocolMessage(
                type="conversation.open",
                id=_message_id(),
                session_id=self._session_id,
                conversation_id=conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
            _PendingKind.CONVERSATION,
        )

        def remember_opened(done: concurrent.futures.Future) -> None:
            try:
                opened_id = done.result()
            except BaseException:
                return
            if isinstance(opened_id, str) and opened_id:
                self._conversation_id = opened_id

        future.add_done_callback(remember_opened)
        return future

    def start_audio_input(
        self,
        stream_id: str,
        *,
        trace_id: Optional[str] = None,
    ) -> concurrent.futures.Future:
        self._barge_in_active_voice_outputs()
        return self._request(
            ProtocolMessage(
                type="audio.input.start",
                id=_message_id(),
                session_id=self._session_id,
                stream_id=stream_id,
                trace_id=trace_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={
                    "codec": AUDIO_INPUT_CODEC,
                    "sample_rate": AUDIO_INPUT_SAMPLE_RATE,
                    "channels": AUDIO_INPUT_CHANNELS,
                    "frame_samples": AUDIO_INPUT_FRAME_SAMPLES,
                },
            ),
            _PendingKind.AUDIO,
        )

    def send_audio_input(
        self,
        stream_id: str,
        *,
        seq: int,
        pcm: bytes,
        trace_id: Optional[str] = None,
    ) -> concurrent.futures.Future:
        return self._request(
            ProtocolMessage(
                type="audio.input.chunk",
                id=_message_id(),
                session_id=self._session_id,
                stream_id=stream_id,
                seq=seq,
                trace_id=trace_id,
                content_type=AUDIO_INPUT_CONTENT_TYPE,
                timestamp_ns=_now_ns(),
                payload_count=1,
            ),
            _PendingKind.AUDIO,
            payloads=(pcm,),
        )

    def commit_audio_input(
        self,
        stream_id: str,
        *,
        trace_id: Optional[str] = None,
    ) -> concurrent.futures.Future:
        return self._request(
            ProtocolMessage(
                type="audio.input.commit",
                id=_message_id(),
                session_id=self._session_id,
                stream_id=stream_id,
                trace_id=trace_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
            _PendingKind.AUDIO,
        )

    def cancel_audio_input(
        self,
        stream_id: str,
        *,
        trace_id: Optional[str] = None,
    ) -> concurrent.futures.Future:
        return self._request(
            ProtocolMessage(
                type="audio.input.cancel",
                id=_message_id(),
                session_id=self._session_id,
                stream_id=stream_id,
                trace_id=trace_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            ),
            _PendingKind.AUDIO,
        )

    def submit(self, command: RuntimeCommand) -> concurrent.futures.Future:
        state = self.state
        if state is ZaraClientState.STARTING:
            return self._enqueue_handshake_command(command)
        if state is not ZaraClientState.READY:
            raise ClientNotReady("client handshake is not ready")
        if isinstance(
            command,
            (
                ImportUploadBegin,
                ImportUploadChunk,
                ImportUploadCommit,
                ImportUploadCancel,
                ImportRun,
                ImportForget,
            ),
        ):
            message, payloads = _client_import_message(command, self._session_id)
            return self._request(message, _PendingKind.COMMAND, payloads=payloads)
        if isinstance(command, SubmitTurn):
            body = {"text": command.text, "context_ids": list(command.context_ids)}
            if command.regenerate_of_turn is not None:
                body["regenerate_of_turn"] = command.regenerate_of_turn
            message = ProtocolMessage(
                type="turn.submit",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, (AcquireTextContext, RevokeTextContext)):
            acquire = isinstance(command, AcquireTextContext)
            message = ProtocolMessage(
                type="context.text.acquire" if acquire else "context.text.revoke",
                id=command.request_id, session_id=self._session_id,
                conversation_id=command.conversation_id, timestamp_ns=_now_ns(), payload_count=0,
                body=({"text": command.text, "display_name": command.display_name,
                       "sensitivity": command.sensitivity.value} if acquire
                      else {"context_id": command.context_id}),
            )
            encode_message(message, limits=self._limits)
        elif isinstance(command, CancelTurn):
            message = ProtocolMessage(
                type="turn.cancel",
                id=command.request_id,
                session_id=self._session_id,
                turn_id=command.turn_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            )
        elif isinstance(command, ApproveTool):
            message = ProtocolMessage(
                type="tool.approve",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"tool_run_id": command.tool_run_id},
            )
        elif isinstance(command, RejectTool):
            message = ProtocolMessage(
                type="tool.reject",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"tool_run_id": command.tool_run_id, "reason": command.reason},
            )
        elif isinstance(command, AllowToolAlways):
            body = {"tool_name": command.tool_name}
            if command.tool_run_id:
                body["tool_run_id"] = command.tool_run_id
            message = ProtocolMessage(
                type="approval.always",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, ClearToolAlways):
            message = ProtocolMessage(
                type="approval.always.clear",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"tool_name": command.tool_name},
            )
        elif isinstance(command, SetChatApprovalPolicy):
            message = ProtocolMessage(
                type="approval.policy",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"policy": command.policy},
            )
        elif isinstance(command, FetchChatApprovalPolicy):
            message = ProtocolMessage(
                type="approval.policy",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={},
            )
        elif isinstance(command, FetchApprovalInputs):
            message = ProtocolMessage(
                type="approval.inputs",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"tool_run_id": command.tool_run_id},
            )
        elif isinstance(command, FetchFileAccess):
            message = ProtocolMessage(
                type="file.access",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={},
            )
        elif isinstance(command, SetFileAccess):
            body = {"mode": command.mode}
            message = ProtocolMessage(
                type="file.access",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, RunPrologQuery):
            message = ProtocolMessage(
                type="prolog.query",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={
                    "goal": command.goal,
                    "max_solutions": command.max_solutions,
                },
            )
        elif isinstance(command, SelectProvider):
            body: dict[str, object] = {"provider": command.provider}
            if command.model is not None:
                body["model"] = command.model
            message = ProtocolMessage(
                type="provider.select",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, RequestProviderCatalog):
            message = ProtocolMessage(
                type="provider.catalog",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            )
        elif isinstance(command, PinConversation):
            body: dict[str, object] = {"provider": command.provider}
            if command.model is not None:
                body["model"] = command.model
            message = ProtocolMessage(
                type="conversation.pin",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, RequestConversationPin):
            message = ProtocolMessage(
                type="conversation.pin.fetch",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            )
        elif isinstance(command, SetConversationSkills):
            body = {}
            if command.skills is not None:
                body["skills"] = list(command.skills)
            message = ProtocolMessage(
                type="conversation.skills",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, RequestSkillCatalog):
            message = ProtocolMessage(
                type="skill.catalog",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            )
        elif isinstance(command, RequestPluginCatalog):
            body = {}
            if command.health is not None:
                body["health"] = command.health.value
            message = ProtocolMessage(
                type="plugin.catalog",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, ListPeerChats):
            body = {}
            if command.device_id is not None:
                body["device_id"] = command.device_id
            message = ProtocolMessage(
                type="chats.list",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body=body,
            )
        elif isinstance(command, ReadPeerChat):
            message = ProtocolMessage(
                type="chats.read",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"conversation_id": command.conversation_id},
            )
        elif isinstance(command, (FetchContextUsage, CompactContext)):
            message = ProtocolMessage(
                type="context.usage" if isinstance(command, FetchContextUsage) else "context.compact",
                id=command.request_id,
                session_id=self._session_id,
                conversation_id=command.conversation_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
            )
        elif isinstance(command, SetContextAutoCompact):
            message = ProtocolMessage(
                type="context.compaction",
                id=command.request_id,
                session_id=self._session_id,
                timestamp_ns=_now_ns(),
                payload_count=0,
                body={"auto_compact": command.enabled},
            )
        else:
            raise TypeError(
                "ZmqZaraClient does not support this runtime command in ZARA/1 v1"
            )
        return self._request(message, _PendingKind.COMMAND)

    def _enqueue_handshake_command(
        self,
        command: RuntimeCommand,
    ) -> concurrent.futures.Future:
        future = concurrent.futures.Future()
        with self._handshake_lock:
            if self.state is not ZaraClientState.STARTING:
                return self.submit(command)
            if len(self._handshake_queue) >= self._config.pending_request_limit:
                raise ClientBackpressureError("client handshake queue is full")
            self._handshake_queue.append((command, future))
        return future

    def _flush_handshake_queue(self) -> None:
        with self._handshake_lock:
            queued = self._handshake_queue
            self._handshake_queue = []
        for command, future in queued:
            self._settle_handshake_command(command, future)

    def _settle_handshake_command(
        self,
        command: RuntimeCommand,
        future: concurrent.futures.Future,
    ) -> None:
        try:
            request_future = self.submit(command)
        except Exception as error:
            future.set_exception(error)
            return

        def relay(done: concurrent.futures.Future) -> None:
            if future.done():
                return
            error = done.exception()
            if error is not None:
                future.set_exception(error)
            else:
                future.set_result(done.result())

        request_future.add_done_callback(relay)

    def _fail_handshake_queue(self, error: BaseException) -> None:
        with self._handshake_lock:
            queued = self._handshake_queue
            self._handshake_queue = []
        for _, future in queued:
            if not future.done():
                future.set_exception(error)

    def subscribe(self, *, maxsize: int = 0) -> bridge.RuntimeEventSubscription:
        subscription = self._bus.subscribe(maxsize=maxsize)
        self._subscriptions.add(subscription)
        return subscription

    def shutdown(self, reason: str = "client shutdown") -> concurrent.futures.Future:
        future = concurrent.futures.Future()
        self._stop.set()
        with self._state_lock:
            if self._state in {ZaraClientState.NEW, ZaraClientState.STOPPED}:
                self._state = ZaraClientState.STOPPED
            else:
                self._state = ZaraClientState.STOPPING
        future.set_result(reason)
        return future

    def reconnect(self) -> concurrent.futures.Future:
        conversation_id = self._conversation_id
        self.shutdown(reason="client reconnect")
        thread = self._thread
        if thread is not None:
            thread.join(self._config.request_timeout)
            if thread.is_alive():
                raise TimeoutError("client owner thread did not stop for reconnect")
        for subscription in tuple(self._subscriptions):
            if not subscription.closed:
                subscription.drain()
        self._session_id = None
        self._audio_output_format = None
        with self._state_lock:
            self._state = ZaraClientState.STOPPED
        started = self.start()
        if conversation_id is None:
            return started

        resumed = concurrent.futures.Future()

        def started_done(done: concurrent.futures.Future) -> None:
            try:
                done.result()
                opened = self.open_conversation(conversation_id)
            except BaseException as error:
                resumed.set_exception(error)
                return

            def opened_done(opened_done_future: concurrent.futures.Future) -> None:
                try:
                    opened_done_future.result()
                except BaseException as error:
                    resumed.set_exception(error)
                else:
                    resumed.set_result(True)

            opened.add_done_callback(opened_done)

        started.add_done_callback(started_done)
        return resumed

    def _fail_pending(self, error: BaseException) -> None:
        with self._pending_lock:
            pending = tuple(self._pending.values())
            self._pending.clear()
        for item in pending:
            if not item.future.done():
                item.future.set_exception(error)

    def close(self, timeout: Optional[float] = None) -> None:
        self.shutdown()
        thread = self._thread
        if thread is not None:
            thread.join(self._config.request_timeout if timeout is None else max(0.0, timeout))
            if thread.is_alive():
                raise TimeoutError("client owner thread did not stop")
        with self._state_lock:
            self._state = ZaraClientState.STOPPED
        if self._owns_context and not self._context.closed:
            self._context.term()


__all__ = [
    "ClientBackpressureError",
    "ClientDisconnected",
    "ClientNotReady",
    "DeviceActionHandle",
    "ProtocolRemoteError",
    "TransportConfig",
    "RUNTIME_REQUEST_TYPES",
    "ZaraZmqGateway",
    "ZmqZaraClient",
    "apply_socket_options",
]
