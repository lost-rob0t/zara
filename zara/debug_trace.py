"""Structured chat-path debug trace (#516).

Appends closed-vocabulary trace events to a Prolog fact file plus a JSONL
mirror when an app runs in debug mode. Turn lifecycle, LLM legs, tool
calls, wire frames, route drops, queue drops, and client disconnects are
recordable. The vocabulary never carries transcript text, prompts,
credentials, or audio bytes: field keys are allowlisted per event, every
string value must match a no-whitespace shape, and anything else is
rejected loudly at the emit boundary before any file I/O.

Growth is bounded by a pre-append size check with single-generation
rotation (``name`` -> ``name.1``); rotating discards the previous
generation, so the oldest events are lost under sustained load — the
file-level analogue of the runtime's drop-oldest overload policy. Each
event line is one ``os.write`` on an ``O_APPEND`` descriptor, so a crash
loses whole events but never tears a line. Disabled (the default) means
zero filesystem writes.
"""

from __future__ import annotations

import json
import logging
import os
import re
import threading
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Callable, Mapping, Optional

logger = logging.getLogger(__name__)

SCHEMA_VERSION = 1
DEFAULT_MAX_BYTES = 4 * 1024 * 1024

TRACE_EVENTS = (
    "turn_started",
    "turn_completed",
    "turn_failed",
    "turn_cancelled",
    "llm_request",
    "llm_retry",
    "llm_response",
    "llm_failed",
    "tool_queued",
    "tool_started",
    "tool_completed",
    "tool_failed",
    "wire_frame_sent",
    "wire_frame_received",
    "route_dropped",
    "client_connected",
    "client_disconnected",
    "event_queue_dropped",
)

EVENT_FIELD_KEYS = {
    "turn_started": {"backend"},
    "turn_completed": {"duration_ms", "steps"},
    "turn_failed": {"reason_kind", "duration_ms"},
    "turn_cancelled": {"reason_kind"},
    "llm_request": {"provider", "request_index"},
    "llm_retry": {"provider", "request_index", "attempt", "retry_index", "delay_ms", "error_kind"},
    "llm_response": {"provider", "request_index", "duration_ms", "output_chars"},
    "llm_failed": {"provider", "request_index", "error_kind"},
    "tool_queued": {"tool_run_id", "tool_name"},
    "tool_started": {"tool_run_id", "tool_name"},
    "tool_completed": {"tool_run_id", "tool_name", "success", "duration_ms"},
    "tool_failed": {"tool_run_id", "tool_name", "error_kind"},
    "wire_frame_sent": {"frame_type", "seq", "body_bytes"},
    "wire_frame_received": {"frame_type", "seq", "body_bytes"},
    "route_dropped": {"active_turns", "principal_id"},
    "client_connected": {"principal_id", "session_id"},
    "client_disconnected": {"principal_id", "session_id", "reason_kind"},
    "event_queue_dropped": {
        "queue_maxsize",
        "dropped_total",
        "evicted_event",
        "evicted_sequence",
        "principal_id",
    },
}

_MAX_STRING_LENGTH = 256
_SAFE_STRING = re.compile(r"^[A-Za-z0-9_.:@/+~-]{0,256}$")
_SAFE_METADATA_TYPES = (str, int, float, bool, type(None))


class DebugTraceError(ValueError):
    """An event was rejected at the emit boundary."""


def _utc_now() -> str:
    return datetime.now(timezone.utc).isoformat(timespec="milliseconds")


def _prolog_atom(value: str) -> str:
    escaped = (
        value.replace("\\", "\\\\")
        .replace("'", "\\'")
        .replace("\n", "\\n")
        .replace("\r", "\\r")
        .replace("\t", "\\t")
    )
    return f"'{escaped}'"


def _prolog_value(value: Any) -> str:
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        if value != value or value in (float("inf"), float("-inf")):
            raise DebugTraceError("debug trace values must be finite numbers")
        return repr(value)
    return _prolog_atom(value)


def _sanitize_string(value: str, key: str) -> str:
    if len(value) > _MAX_STRING_LENGTH:
        raise DebugTraceError(
            f"debug trace string value for {key} exceeds {_MAX_STRING_LENGTH} characters"
        )
    if not _SAFE_STRING.match(value):
        raise DebugTraceError(
            f"debug trace string value for {key} must be a short identifier-like token"
        )
    return value


def _sanitize_value(key: str, value: Any) -> Any:
    if not isinstance(value, _SAFE_METADATA_TYPES):
        raise DebugTraceError(f"debug trace value for {key} must be scalar")
    if isinstance(value, str):
        return _sanitize_string(value, key)
    if isinstance(value, float) and (value != value or value in (float("inf"), float("-inf"))):
        raise DebugTraceError(f"debug trace value for {key} must be finite")
    return value


def _sanitize_fields(event: str, fields: Mapping[str, Any]) -> dict[str, Any]:
    allowed = EVENT_FIELD_KEYS[event]
    safe: dict[str, Any] = {}
    for key, value in fields.items():
        if not isinstance(key, str) or key not in allowed:
            raise DebugTraceError(
                f"debug trace field is not allowed for {event}: {key!r}"
            )
        safe[key] = _sanitize_value(key, value)
    return safe


class DebugTraceSink:
    """Append debug trace events to a Prolog fact file and a JSONL mirror."""

    def __init__(
        self,
        facts_path: Path,
        mirror_path: Path,
        max_bytes: int = DEFAULT_MAX_BYTES,
        now: Callable[[], str] = _utc_now,
    ):
        if max_bytes < 1:
            raise ValueError("max_bytes must be positive")
        self.facts_path = Path(facts_path)
        self.mirror_path = Path(mirror_path)
        self.max_bytes = int(max_bytes)
        self._now = now
        self._lock = threading.Lock()

    def emit(
        self,
        event: str,
        trace_id: Optional[str] = None,
        turn_id: str = "",
        **fields: Any,
    ) -> None:
        record = self.build_record(event, trace_id, turn_id, fields)
        fact_line = self.render_fact(event, record)
        mirror_line = json.dumps(record, sort_keys=True)
        with self._lock:
            self._append_line(self.facts_path, fact_line)
            self._append_line(self.mirror_path, mirror_line)

    def build_record(
        self,
        event: str,
        trace_id: Optional[str],
        turn_id: str,
        fields: Mapping[str, Any],
    ) -> dict[str, Any]:
        if event not in TRACE_EVENTS:
            raise DebugTraceError(f"Unknown debug trace event: {event}")
        record: dict[str, Any] = {
            "schema_version": SCHEMA_VERSION,
            "event": event,
            "trace_id": _sanitize_value("trace_id", trace_id or ""),
            "turn_id": _sanitize_value("turn_id", turn_id),
            "at": self._now(),
        }
        record.update(_sanitize_fields(event, fields))
        return record

    def render_fact(self, event: str, record: Mapping[str, Any]) -> str:
        pairs = [
            f"{key}({_prolog_value(value)})"
            for key, value in record.items()
            if key not in {"schema_version", "event"}
        ]
        return f"debug_trace({event}, [{', '.join(pairs)}])."

    def _append_line(self, path: Path, line: str) -> None:
        self._rotate_if_full(path)
        path.parent.mkdir(parents=True, exist_ok=True)
        payload = (line + "\n").encode("utf-8")
        descriptor = os.open(path, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o600)
        try:
            os.write(descriptor, payload)
        finally:
            os.close(descriptor)

    def _rotate_if_full(self, path: Path) -> None:
        try:
            size = path.stat().st_size
        except OSError:
            return
        if size < self.max_bytes:
            return
        backup = path.with_name(path.name + ".1")
        os.replace(path, backup)


def trace_paths(debug_config: Mapping[str, Any]) -> tuple[Path, Path]:
    """Resolve (facts, mirror) paths from a ``get_debug_config()`` mapping."""
    configured = str(debug_config.get("trace_path", "") or "")
    if configured:
        base = Path(os.path.expandvars(os.path.expanduser(configured)))
    else:
        state_home = os.getenv("XDG_STATE_HOME")
        if state_home:
            root = Path(state_home)
        else:
            root = Path.home() / ".local" / "state"
        base = root / "zarathushtra" / "debug_trace"
    return base.with_suffix(".pl"), base.with_suffix(".jsonl")


def sink_from_config(config: Any) -> Optional[DebugTraceSink]:
    """Build the sink for a ZaraConfig, or None when the debug gate is off."""
    debug = config.get_debug_config()
    if not debug.get("enabled", False):
        return None
    facts, mirror = trace_paths(debug)
    return DebugTraceSink(facts, mirror, max_bytes=int(debug.get("max_bytes", DEFAULT_MAX_BYTES)))


_SINK: Optional[DebugTraceSink] = None


def configure_sink(sink: Optional[DebugTraceSink]) -> None:
    global _SINK
    _SINK = sink


def reset_debug_trace() -> None:
    configure_sink(None)


def enabled() -> bool:
    """Whether a trace sink is configured; cheap gate for hot-path emitters."""
    return _SINK is not None


def emit(
    event: str,
    trace_id: Optional[str] = None,
    turn_id: str = "",
    **fields: Any,
) -> None:
    """Emit one trace event through the configured sink; no-op when unset."""
    sink = _SINK
    if sink is None:
        return
    sink.emit(event, trace_id=trace_id, turn_id=turn_id, **fields)


def emit_isolated(
    event: str,
    trace_id: Optional[str] = None,
    turn_id: str = "",
    **fields: Any,
) -> None:
    """Emit one trace event, isolating the runtime from tracing failures.

    The boundary contract shared by every emitter: a rejected or failing
    trace must never break the runtime path it observes.
    """
    try:
        emit(event, trace_id=trace_id, turn_id=turn_id, **fields)
    except Exception:
        logger.debug("debug trace emission failed for %s", event, exc_info=True)
