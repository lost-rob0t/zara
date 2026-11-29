"""Real-Prolog resolution of coding-session voice intents."""

import subprocess

import pytest

from zara.prolog_engine import PrologEngine

from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]


@pytest.fixture(scope="module")
def engine():
    engine = PrologEngine(REPO_ROOT / "main.pl")
    assert engine.query_once("kb_intents:set_coding_intents_enabled(true)") is not None
    yield engine


def resolve(engine, text):
    result = engine.resolve_intent(text, state="passive")
    return result


def test_code_with_project_starts_session(engine):
    result = resolve(engine, "code zarathushtra")
    assert result.kind == "python"
    assert result.name == "start_code_session"
    assert result.args == ["zarathushtra"]


def test_code_with_preposition_passes_tokens_through(engine):
    result = resolve(engine, "code in zarathushtra")
    assert result.kind == "python"
    assert result.name == "start_code_session"
    assert result.args == ["in", "zarathushtra"]


def test_bare_code_asks_for_project(engine):
    result = resolve(engine, "code")
    assert result.kind == "python"
    assert result.name == "start_code_session"
    assert result.args == []


def test_develop_maps_to_start(engine):
    result = resolve(engine, "develop zarathushtra")
    assert result.kind == "python"
    assert result.name == "start_code_session"
    assert result.args == ["zarathushtra"]


def test_close_project_stops_session(engine):
    result = resolve(engine, "close zarathushtra")
    assert result.kind == "python"
    assert result.name == "stop_code_session"
    assert result.args == ["zarathushtra"]


def test_bare_close_asks_for_project(engine):
    result = resolve(engine, "close")
    assert result.kind == "python"
    assert result.name == "stop_code_session"
    assert result.args == []


def test_coding_sessions_lists(engine):
    result = resolve(engine, "coding sessions")
    assert result.kind == "python"
    assert result.name == "list_code_sessions"
    assert result.args == []


def test_code_sessions_lists(engine):
    result = resolve(engine, "code sessions")
    assert result.kind == "python"
    assert result.name == "list_code_sessions"


def test_terminal_token_selects_tmux_mode(engine):
    result = resolve(engine, "code zarathushtra terminal")
    assert result.kind == "python"
    assert result.name == "start_code_session"
    assert result.args == ["zarathushtra", "terminal"]


def test_disabled_surface_falls_through_to_other_intents(engine):
    try:
        assert engine.query_once("kb_intents:set_coding_intents_enabled(false)") is not None
        result = resolve(engine, "code zarathushtra")
        assert result is None or result.kind != "python"
        # Timer resolution still works with coding intents disabled.
        timer = resolve(engine, "timer 5 minutes")
        assert timer.kind == "prolog"
        assert timer.name == "timer"
    finally:
        assert engine.query_once("kb_intents:set_coding_intents_enabled(true)") is not None


def test_coding_surface_toggles_as_one_family(engine):
    goal = (
        "kb_intents:set_coding_intents_enabled(false),"
        "\\+ kb_intents:verb_intent(code, python(start_code_session), _),"
        "kb_intents:set_coding_intents_enabled(true),"
        "kb_intents:verb_intent(code, python(start_code_session), rest)"
    )
    assert engine.query_once(goal) is not None
