"""Voice transcript log hygiene for wake/dictation debug logs (Forgejo #488).

Raw voice transcripts used to be appended to /tmp/zara_wakeword.log and
/tmp/zara_dictation.log with the process umask — the most sensitive content
in the least protected location, outside every encryption-at-rest boundary.

Contract pinned here:

* debug-log sinks resolve under $XDG_STATE_HOME/zarathushtra/ (fallback
  ~/.local/state/zarathushtra/), never /tmp, with 0600 files in a 0700
  directory (same conventions as zara.security_state);
* file logging is gated off by default and writes nothing while off;
* transcript-bearing log lines carry length markers, never content: wake
  never persists transcript text even with debug on (marker-only, per the
  structured-latency rule); dictate may persist text only behind the
  explicit ZARA_DICTATION_DEBUG_LOG gate, into the protected 0600 file —
  stdout stays transcript-free in every mode (the desktop launcher
  redirects subprocess stdout into the sink file, so any text printed
  there would leak to /tmp again);
* the ZARA_DICTATION_LOGFILE env override still works, and the default
  resolves to the protected state directory — both the Python helper and
  the Prolog launcher agree on that sink.

Migration note: legacy /tmp logs are transient and vanish on reboot; delete
them manually if they should disappear before the next restart.
"""

import asyncio
import pathlib
import stat
from concurrent.futures import Future
from types import SimpleNamespace

import pytest

import zara.dictate as dictate
import zara.wake as wake
from zara.wake import WakeWordListener

SECRET_TRANSCRIPT = "vault code four seven two"
WAKE_SINK_NAME = "zara_wakeword.log"
DICTATE_SINK_NAME = "zara_dictation.log"

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent


def state_log_dir(tmp_path):
    return tmp_path / "zarathushtra"


def debug_wake_listener():
    listener = WakeWordListener.__new__(WakeWordListener)
    listener.debug_log_enabled = True
    return listener


def clear_stop_environment(monkeypatch):
    monkeypatch.delenv("ZARA_STOP_PHRASE", raising=False)
    monkeypatch.delenv("ZARA_STOP_PHRASES", raising=False)


def test_wake_sink_resolves_under_xdg_state_home(monkeypatch, tmp_path):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))

    sink = wake.debug_logfile()

    assert sink == state_log_dir(tmp_path) / WAKE_SINK_NAME
    assert "/tmp/zara_wakeword.log" not in str(sink)


def test_wake_sink_falls_back_to_local_state_home(monkeypatch, tmp_path):
    monkeypatch.delenv("XDG_STATE_HOME", raising=False)
    monkeypatch.setenv("HOME", str(tmp_path))

    expected = tmp_path / ".local" / "state" / "zarathushtra" / WAKE_SINK_NAME

    assert wake.debug_logfile() == expected


def test_wake_debug_gate_defaults_off(monkeypatch):
    monkeypatch.delenv(wake.VOICE_DEBUG_LOG_ENV, raising=False)

    assert wake.debug_log_enabled({}) is False
    assert wake.debug_log_enabled(None) is False


def test_wake_debug_gate_honors_config_or_env(monkeypatch):
    monkeypatch.delenv(wake.VOICE_DEBUG_LOG_ENV, raising=False)

    assert wake.debug_log_enabled({"debug_log": True}) is True
    assert wake.debug_log_enabled({"debug_log": False}) is False

    monkeypatch.setenv(wake.VOICE_DEBUG_LOG_ENV, "1")
    assert wake.debug_log_enabled({"debug_log": False}) is True


def test_wake_debug_log_is_0600_file_in_0700_dir(monkeypatch, tmp_path):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    listener = debug_wake_listener()

    listener.log("status line")

    log_dir = state_log_dir(tmp_path)
    sink = log_dir / WAKE_SINK_NAME
    assert sink.exists()
    assert stat.S_IMODE(sink.stat().st_mode) == 0o600
    assert stat.S_IMODE(log_dir.stat().st_mode) == 0o700
    assert "status line" in sink.read_text()


def test_wake_debug_off_writes_no_log_file(monkeypatch, tmp_path):
    monkeypatch.delenv(wake.VOICE_DEBUG_LOG_ENV, raising=False)
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    listener = WakeWordListener.__new__(WakeWordListener)

    listener._on_transcript_partial(SimpleNamespace(text=SECRET_TRANSCRIPT))
    listener.log("status line")

    assert not (state_log_dir(tmp_path) / WAKE_SINK_NAME).exists()


def test_wake_partial_transcript_logs_marker_without_text(monkeypatch, tmp_path):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    listener = debug_wake_listener()

    listener._on_transcript_partial(SimpleNamespace(text=SECRET_TRANSCRIPT))

    content = (state_log_dir(tmp_path) / WAKE_SINK_NAME).read_text()
    assert f"partial transcript chars={len(SECRET_TRANSCRIPT)}" in content
    assert SECRET_TRANSCRIPT not in content


def test_wake_passive_transcript_logs_marker_without_text(monkeypatch, tmp_path):
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))
    listener = debug_wake_listener()

    async def fake_collect(timeout):
        return object()

    async def fake_transcribe(chunk, wake_mode=True):
        return SECRET_TRANSCRIPT

    listener._new_latency_trace = lambda consume_cold: None
    listener.first_speech_timeout = 5.0
    listener.collect_audio_until_silence = fake_collect
    listener.transcribe_async = fake_transcribe
    listener._wake_command = lambda text: None

    asyncio.run(listener.passive_mode_async())

    content = (state_log_dir(tmp_path) / WAKE_SINK_NAME).read_text()
    assert f"passive transcript received chars={len(SECRET_TRANSCRIPT)}" in content
    assert SECRET_TRANSCRIPT not in content


def test_dictate_sink_resolves_under_xdg_state_home(monkeypatch, tmp_path):
    monkeypatch.delenv("ZARA_DICTATION_LOGFILE", raising=False)
    monkeypatch.setenv("XDG_STATE_HOME", str(tmp_path))

    assert dictate.default_logfile() == str(state_log_dir(tmp_path) / DICTATE_SINK_NAME)


def test_dictate_sink_falls_back_to_local_state_home(monkeypatch, tmp_path):
    monkeypatch.delenv("ZARA_DICTATION_LOGFILE", raising=False)
    monkeypatch.delenv("XDG_STATE_HOME", raising=False)
    monkeypatch.setenv("HOME", str(tmp_path))

    expected = str(tmp_path / ".local" / "state" / "zarathushtra" / DICTATE_SINK_NAME)

    assert dictate.default_logfile() == expected


def test_dictate_logfile_env_override_still_honored(monkeypatch, tmp_path):
    override = tmp_path / "custom" / "dictation-debug.log"
    monkeypatch.setenv("ZARA_DICTATION_LOGFILE", str(override))

    assert dictate.default_logfile() == str(override)


def test_dictate_module_logfile_matches_default_resolution():
    assert dictate.LOGFILE == dictate.default_logfile()


def test_dictate_debug_gate_defaults_off(monkeypatch):
    monkeypatch.delenv(dictate.DICTATION_DEBUG_LOG_ENV, raising=False)

    assert dictate.debug_log_enabled() is False

    monkeypatch.setenv(dictate.DICTATION_DEBUG_LOG_ENV, "1")
    assert dictate.debug_log_enabled() is True


def test_dictate_debug_log_is_0600_file_in_0700_dir(monkeypatch, tmp_path):
    monkeypatch.setenv(dictate.DICTATION_DEBUG_LOG_ENV, "1")
    monkeypatch.setattr(dictate, "LOGFILE", str(tmp_path / "logs" / DICTATE_SINK_NAME))

    dictate.log("status line")

    log_dir = tmp_path / "logs"
    sink = log_dir / DICTATE_SINK_NAME
    assert sink.exists()
    assert stat.S_IMODE(sink.stat().st_mode) == 0o600
    assert stat.S_IMODE(log_dir.stat().st_mode) == 0o700
    assert "status line" in sink.read_text()


def test_dictate_debug_off_writes_no_log_file(monkeypatch, tmp_path):
    monkeypatch.delenv(dictate.DICTATION_DEBUG_LOG_ENV, raising=False)
    monkeypatch.setattr(dictate, "LOGFILE", str(tmp_path / DICTATE_SINK_NAME))

    dictate.log("status line")

    assert not (tmp_path / DICTATE_SINK_NAME).exists()


def test_transcript_event_redaction_by_default(monkeypatch, capsys):
    monkeypatch.delenv(dictate.DICTATION_DEBUG_LOG_ENV, raising=False)

    dictate._log_transcript_event("filtered hallucination", SECRET_TRANSCRIPT)

    output = capsys.readouterr().out
    assert f"filtered hallucination: chars={len(SECRET_TRANSCRIPT)}" in output
    assert SECRET_TRANSCRIPT not in output


def test_dictate_commit_redacts_transcript_by_default(monkeypatch, tmp_path, capsys):
    clear_stop_environment(monkeypatch)
    monkeypatch.delenv(dictate.DICTATION_DEBUG_LOG_ENV, raising=False)
    monkeypatch.setattr(dictate, "LOGFILE", str(tmp_path / DICTATE_SINK_NAME))
    stop_future = Future()
    stop_future.set_result("end dictation")
    typed_future = Future()
    typed_future.set_result("hello world typed")
    pending = {0: typed_future, 1: stop_future}
    typed = []
    run_stop_event = dictate.Event()

    next_sequence = dictate._commit_ready_transcriptions(
        pending,
        0,
        list(dictate.DEFAULT_STOP_PHRASES),
        run_stop_event,
        typing_sink=typed.append,
    )

    assert next_sequence == 2
    assert run_stop_event.is_set()
    assert typed == ["hello world typed "]
    output = capsys.readouterr().out
    assert "stop phrase heard: chars=13" in output
    assert "typed: chars=17" in output
    assert "end dictation" not in output
    assert "hello world typed" not in output
    assert not (tmp_path / DICTATE_SINK_NAME).exists()


def test_dictate_debug_on_logs_transcript_text_to_protected_file(
    monkeypatch, tmp_path
):
    clear_stop_environment(monkeypatch)
    monkeypatch.setenv(dictate.DICTATION_DEBUG_LOG_ENV, "1")
    monkeypatch.setattr(dictate, "LOGFILE", str(tmp_path / DICTATE_SINK_NAME))
    typed_future = Future()
    typed_future.set_result("hello world typed")
    pending = {0: typed_future}
    run_stop_event = dictate.Event()

    dictate._commit_ready_transcriptions(
        pending,
        0,
        list(dictate.DEFAULT_STOP_PHRASES),
        run_stop_event,
        typing_sink=lambda text: None,
    )

    sink = tmp_path / DICTATE_SINK_NAME
    content = sink.read_text()
    assert "typed: 'hello world typed'" in content
    assert stat.S_IMODE(sink.stat().st_mode) == 0o600


def test_no_tmp_transcript_log_defaults_remain_in_source():
    wake_source = (REPO_ROOT / "zara" / "wake.py").read_text()
    dictate_source = (REPO_ROOT / "zara" / "dictate.py").read_text()

    assert "/tmp/zara_wakeword.log" not in wake_source
    assert "/tmp/zara_dictation.log" not in dictate_source


def test_dictate_debug_on_stdout_is_marker_only(monkeypatch, tmp_path, capsys):
    monkeypatch.setenv(dictate.DICTATION_DEBUG_LOG_ENV, "1")
    monkeypatch.setattr(dictate, "LOGFILE", str(tmp_path / DICTATE_SINK_NAME))

    dictate._log_transcript_event("typed", SECRET_TRANSCRIPT)

    output = capsys.readouterr().out
    assert f"typed: chars={len(SECRET_TRANSCRIPT)}" in output
    assert SECRET_TRANSCRIPT not in output


def test_dictation_launcher_default_sink_not_in_tmp_source():
    launcher_source = (REPO_ROOT / "modules" / "dictate.pl").read_text()

    assert "/tmp/zara_dictation.log" not in launcher_source
