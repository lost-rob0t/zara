"""Chat-path debug trace core (#516 slice 1).

Covers the structured Prolog-fact + JSONL debug trace sink: event
vocabulary, privacy fence, config gate, bounded growth, atomic appends,
and the bridge-level queue-drop reader. No audio imports.
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import textwrap
from pathlib import Path

import pytest

from zara.config import ConfigError, ZaraConfig
from zara.debug_trace import (
    DEFAULT_MAX_BYTES,
    EVENT_FIELD_KEYS,
    TRACE_EVENTS,
    DebugTraceError,
    DebugTraceSink,
    configure_sink,
    emit,
    emit_isolated,
    enabled,
    reset_debug_trace,
    sink_from_config,
    trace_paths,
)
from zara.runtime import bridge, events


@pytest.fixture(autouse=True)
def _isolated_module_sink():
    reset_debug_trace()
    yield
    reset_debug_trace()


def make_config(tmp_path: Path, debug: str = "") -> ZaraConfig:
    config_path = tmp_path / "config.toml"
    config_path.write_text(f"[tts]\nprovider = \"qwen3\"\n\n{debug}")
    return ZaraConfig(str(config_path))


def read_lines(path: Path) -> list[str]:
    return path.read_text(encoding="utf-8").splitlines()


# --- vocabulary -----------------------------------------------------------------


def test_event_vocabulary_covers_chat_path_kinds():
    expected = {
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
    }
    assert expected <= set(TRACE_EVENTS)


# --- (a) sink writes Prolog facts + JSONL mirror ---------------------------------


def test_sink_writes_prolog_facts_and_jsonl_mirror(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    sink = DebugTraceSink(facts, mirror)

    sink.emit("turn_started", trace_id="turn-abc-0001", turn_id="t1", backend="langgraph")
    sink.emit("tool_completed", trace_id="turn-abc-0001", turn_id="t1",
              tool_run_id="run-1", tool_name="add_todo", success=True, duration_ms=12.5)

    fact_lines = read_lines(facts)
    assert len(fact_lines) == 2
    assert fact_lines[0].startswith("debug_trace(turn_started, [")
    assert "trace_id('turn-abc-0001')" in fact_lines[0]
    assert "turn_id('t1')" in fact_lines[0]
    assert "at('" in fact_lines[0]
    assert "backend('langgraph')" in fact_lines[0]
    assert fact_lines[1].startswith("debug_trace(tool_completed, [")
    assert "tool_name('add_todo')" in fact_lines[1]
    assert "success(true)" in fact_lines[1]

    mirror_lines = read_lines(mirror)
    assert len(mirror_lines) == 2
    record = json.loads(mirror_lines[0])
    assert record["schema_version"] == 1
    assert record["event"] == "turn_started"
    assert record["trace_id"] == "turn-abc-0001"
    assert record["turn_id"] == "t1"
    assert record["backend"] == "langgraph"
    assert "at" in record
    assert json.loads(mirror_lines[1])["event"] == "tool_completed"


def test_swipl_consults_generated_fact_file(tmp_path):
    facts = tmp_path / "trace.pl"
    sink = DebugTraceSink(facts, tmp_path / "trace.jsonl")
    sink.emit("turn_failed", trace_id="turn-abc-0002", turn_id="t9",
              reason_kind="max_steps_exceeded", duration_ms=42.0)

    goal = (
        "aggregate_all(count, debug_trace(_, _), N), N == 1, "
        "debug_trace(turn_failed, Fields), "
        "member(trace_id('turn-abc-0002'), Fields), "
        "member(reason_kind(max_steps_exceeded), Fields), halt(0); halt(2)"
    )
    result = subprocess.run(
        ["swipl", "-q", "-s", str(facts), "-g", goal, "-t", "halt"],
        capture_output=True,
        text=True,
        timeout=60,
    )
    assert result.returncode == 0, result.stderr


# --- (b) disabled by default ------------------------------------------------------


def test_disabled_by_default_creates_no_files(tmp_path, monkeypatch):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    config = make_config(tmp_path)
    debug = config.get_debug_config()
    assert debug["enabled"] is False

    assert sink_from_config(config) is None

    facts, mirror = trace_paths(debug)
    emit("turn_started", trace_id="t")
    assert not facts.exists()
    assert not mirror.exists()


def test_sink_from_ungated_config_is_none(tmp_path):
    config = make_config(tmp_path, "[debug]\nenabled = false\n")
    assert sink_from_config(config) is None


# --- (c) config gate enables -------------------------------------------------------


def test_debug_config_gate_enables_trace(tmp_path):
    config = make_config(
        tmp_path,
        "[debug]\nenabled = true\n"
        f'trace_path = "{(tmp_path / "trace").as_posix()}"\n',
    )
    debug = config.get_debug_config()
    assert debug["enabled"] is True
    assert debug["trace_path"] == (tmp_path / "trace").as_posix()

    sink = sink_from_config(config)
    assert sink is not None
    configure_sink(sink)
    emit("client_disconnected", trace_id="turn-abc-0003", session_id="sess-1",
         principal_id="user:local", reason_kind="route_lost")

    facts, mirror = trace_paths(debug)
    assert facts.read_text(encoding="utf-8").startswith("debug_trace(client_disconnected, [")
    record = json.loads(mirror.read_text(encoding="utf-8").splitlines()[0])
    assert record["session_id"] == "sess-1"
    assert record["reason_kind"] == "route_lost"


def test_trace_paths_fall_back_to_xdg_state_home(tmp_path, monkeypatch):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    facts, mirror = trace_paths({"trace_path": ""})
    assert facts == tmp_path / "zarathushtra" / "debug_trace.pl"
    assert mirror == tmp_path / "zarathushtra" / "debug_trace.jsonl"


def test_debug_config_fails_loud_on_invalid_values(tmp_path):
    config_path = tmp_path / "config.toml"
    for bad in ('enabled = "yes"', "max_bytes = 0", "max_bytes = 512",
                'trace_path = 12', "enabled = true\nmax_bytes = 1.5"):
        config_path.write_text(f"[debug]\n{bad}\n")
        with pytest.raises(ConfigError, match="debug"):
            ZaraConfig(str(config_path))


# --- (d) size cap / rotation --------------------------------------------------------


def test_size_cap_rotates_with_single_generation(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    sink = DebugTraceSink(facts, mirror, max_bytes=256)

    for index in range(6):
        sink.emit("llm_request", trace_id=f"turn-rot-{index:04d}", provider="ollama",
                  request_index=index)

    assert facts.exists()
    backup = tmp_path / "trace.pl.1"
    assert backup.exists()
    active_lines = read_lines(facts)
    backup_lines = read_lines(backup)
    assert len(active_lines) + len(backup_lines) == 4
    assert [line for line in active_lines if "turn-rot-0004" in line] != []
    assert [line for line in active_lines if "turn-rot-0005" in line] != []
    assert [line for line in backup_lines if "turn-rot-0002" in line] != []
    assert [line for line in backup_lines if "turn-rot-0003" in line] != []
    assert "turn-rot-0000" not in facts.read_text(encoding="utf-8")
    assert "turn-rot-0000" not in backup.read_text(encoding="utf-8")
    assert "turn-rot-0001" not in facts.read_text(encoding="utf-8")
    assert not (tmp_path / "trace.pl.2").exists()

    mirror_backup = tmp_path / "trace.jsonl.1"
    assert mirror_backup.exists()
    mirrored = [json.loads(line) for line in read_lines(mirror)]
    mirrored_backup = [json.loads(line) for line in read_lines(mirror_backup)]
    assert len(mirrored) + len(mirrored_backup) == 4
    assert {record["trace_id"] for record in mirrored} == {
        "turn-rot-0004", "turn-rot-0005",
    }


# --- (e) privacy boundary ------------------------------------------------------------


@pytest.mark.parametrize(
    "event,fields",
    [
        ("turn_started", {"text": "hello there transcript"}),
        ("turn_started", {"prompt": "you are an assistant"}),
        ("llm_request", {"messages": ["hi"]}),
        ("llm_response", {"content": "assistant reply text"}),
        ("tool_started", {"api_key": "sk-secret"}),
        ("turn_completed", {"reason_kind": "has spaces"}),
        ("turn_failed", {"reason": "free form failure prose"}),
    ],
)
def test_privacy_fence_rejects_payloads_before_any_write(tmp_path, event, fields):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    sink = DebugTraceSink(facts, mirror)

    with pytest.raises(DebugTraceError):
        sink.emit(event, trace_id="turn-abc-0004", **fields)

    assert not facts.exists()
    assert not mirror.exists()


def test_unknown_event_and_unknown_field_rejected(tmp_path):
    sink = DebugTraceSink(tmp_path / "trace.pl", tmp_path / "trace.jsonl")
    with pytest.raises(DebugTraceError, match="Unknown debug trace event"):
        sink.emit("totally_made_up", trace_id="t")
    with pytest.raises(DebugTraceError, match="not allowed"):
        sink.emit("turn_started", trace_id="t", wat=1)


def test_non_scalar_and_oversized_values_rejected(tmp_path):
    sink = DebugTraceSink(tmp_path / "trace.pl", tmp_path / "trace.jsonl")
    with pytest.raises(DebugTraceError):
        sink.emit("turn_started", trace_id="t", backend={"langgraph": True})
    with pytest.raises(DebugTraceError):
        sink.emit("turn_started", trace_id="t", backend="a" * 257)
    with pytest.raises(DebugTraceError):
        sink.emit("turn_started", trace_id=["not", "a", "string"])
    with pytest.raises(DebugTraceError):
        sink.emit("llm_response", trace_id="t", duration_ms=float("nan"))


def test_module_emit_is_noop_without_sink():
    assert emit("turn_started", trace_id="t") is None


# --- (f) atomic appends ---------------------------------------------------------------


def test_each_event_is_one_atomic_append_syscall(tmp_path, monkeypatch):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    sink = DebugTraceSink(facts, mirror)

    written: list[bytes] = []
    real_write = os.write

    def counting_write(fd, data):
        written.append(bytes(data))
        return real_write(fd, data)

    monkeypatch.setattr("zara.debug_trace.os.write", counting_write)

    sink.emit("turn_started", trace_id="turn-abc-0005", turn_id="t1", backend="langgraph")
    sink.emit("turn_completed", trace_id="turn-abc-0005", turn_id="t1", duration_ms=3.0)

    assert len(written) == 4  # one fact line + one mirror line per event
    for payload in written:
        assert payload.endswith(b"\n")
        assert payload.count(b"\n") == 1


def test_append_survives_simulated_mid_write_crash(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    base = (tmp_path / "trace").as_posix()
    script = textwrap.dedent(
        f"""
        import os, sys
        sys.path.insert(0, {str(Path(__file__).resolve().parents[1])!r})
        from zara.debug_trace import DebugTraceSink
        sink = DebugTraceSink({facts.as_posix()!r}, {mirror.as_posix()!r})
        sink.emit("turn_started", trace_id="turn-crash-0001", turn_id="t1",
                  backend="langgraph")
        sink.emit("turn_completed", trace_id="turn-crash-0001", turn_id="t1",
                  duration_ms=1.0)
        os._exit(1)
        """
    )
    result = subprocess.run(
        [sys.executable, "-c", script],
        capture_output=True,
        text=True,
        timeout=60,
    )
    assert result.returncode == 1

    fact_lines = read_lines(facts)
    assert len(fact_lines) == 2
    assert all(line.endswith(").") for line in fact_lines)
    mirror_lines = read_lines(mirror)
    assert len(mirror_lines) == 2
    assert json.loads(mirror_lines[1])["trace_id"] == "turn-crash-0001"


# --- bridge-level queue drop reader ----------------------------------------------------


def test_bridge_subscription_overflow_emits_queue_drop_fact(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    configure_sink(DebugTraceSink(facts, mirror))

    bus = bridge.RuntimeEventBus()
    bus.subscribe(maxsize=1)
    bus.publish(events.AgentStarted(label="one"))
    bus.publish(events.AgentStarted(label="two"))

    fact_text = facts.read_text(encoding="utf-8")
    assert "debug_trace(event_queue_dropped, [" in fact_text
    assert "dropped_total(1)" in fact_text
    assert "queue_maxsize(1)" in fact_text
    record = json.loads(mirror.read_text(encoding="utf-8").splitlines()[0])
    assert record["event"] == "event_queue_dropped"
    assert record["dropped_total"] == 1
    assert record["evicted_event"] == "AgentStarted"


def test_bridge_overflow_is_silent_when_trace_disabled(tmp_path):
    bus = bridge.RuntimeEventBus()
    bus.subscribe(maxsize=1)
    bus.publish(events.AgentStarted(label="one"))
    bus.publish(events.AgentStarted(label="two"))
    assert not (tmp_path / "trace.pl").exists()


def test_default_max_bytes_is_bounded():
    assert 1024 <= DEFAULT_MAX_BYTES <= 64 * 1024 * 1024


# --- slice 2: llm_retry vocabulary + emit isolation ---------------------------------


def test_llm_retry_vocabulary_carries_retry_index_and_delay_ms(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    sink = DebugTraceSink(facts, mirror)

    sink.emit(
        "llm_retry",
        trace_id="turn-abc-0006",
        turn_id="t1",
        provider="ChatOllama",
        request_index=0,
        retry_index=1,
        delay_ms=500.0,
        error_kind="RateLimitError",
    )

    record = json.loads(mirror.read_text(encoding="utf-8").splitlines()[0])
    assert record["retry_index"] == 1
    assert record["delay_ms"] == 500.0
    assert record["error_kind"] == "RateLimitError"
    assert {"retry_index", "delay_ms"} <= EVENT_FIELD_KEYS["llm_retry"]


def test_emit_isolated_swallows_fence_rejections_without_writes(tmp_path):
    facts = tmp_path / "trace.pl"
    mirror = tmp_path / "trace.jsonl"
    configure_sink(DebugTraceSink(facts, mirror))

    emit_isolated("turn_started", trace_id="t", text="free prose must never land")
    emit_isolated("not_a_real_event", trace_id="t")
    emit_isolated("turn_started", trace_id="t", backend={"dict": 1})

    assert not facts.exists()
    assert not mirror.exists()


def test_emit_isolated_writes_valid_events(tmp_path):
    facts = tmp_path / "trace.pl"
    configure_sink(DebugTraceSink(facts, tmp_path / "trace.jsonl"))

    emit_isolated("route_dropped", trace_id="t", active_turns=2, principal_id="user:local")

    assert facts.exists()
    assert "debug_trace(route_dropped, [" in facts.read_text(encoding="utf-8")


def test_enabled_reflects_sink_presence(tmp_path):
    assert enabled() is False
    configure_sink(DebugTraceSink(tmp_path / "trace.pl", tmp_path / "trace.jsonl"))
    assert enabled() is True
    reset_debug_trace()
    assert enabled() is False
