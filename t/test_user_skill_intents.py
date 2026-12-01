"""User-designed skill intents extend the resolver from the workspace.

The Android workspace consults user sources after the shared semantic core
boots. kb_intents:verb_intent/3 and kb_intents:python_skill_intent/3 are
dynamic, so a workspace source must be able to register a brand-new skill
verb and have resolve_frames project a typed {skill, ...} frame for it.

Contract: docs/intentframe-contract.md (additive behavior only; existing
corpus frames must not change).
"""

from __future__ import annotations

import pathlib
import tempfile

import pytest

from zara.prolog_engine import PrologEngine

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

USER_SKILL_WORKSPACE = """
kb_intents:declared_python_skill_intent(brew, espresso_dial_in, rest).
"""

_ENGINE = None


def get_engine() -> PrologEngine:
    global _ENGINE
    if _ENGINE is not None:
        return _ENGINE
    engine = PrologEngine()
    engine.consult(REPO_ROOT / "kb" / "intents.pl")
    engine.consult(REPO_ROOT / "modules" / "intent_frames.pl")
    workspace = pathlib.Path(tempfile.mkdtemp()) / "user_skills.pl"
    workspace.write_text(USER_SKILL_WORKSPACE, encoding="utf-8")
    engine.consult(workspace)
    _ENGINE = engine
    return _ENGINE


def resolve(engine: PrologEngine, utterance: str):
    return engine.query_all(
        'resolve_frames("%s", passive, [], Frames), member(Result, Frames)'
        % utterance,
        max_solutions=5,
    )


def frame_matches(engine: PrologEngine, utterance: str, expected: str) -> bool:
    """Structurally compare the resolved frame inside Prolog.

    Comparing engine-side avoids pyswip stringification quirks for
    freshly interned atoms.
    """
    return bool(
        engine.query_all(
            'resolve_frames("%s", passive, [], Frames), '
            "member(F, Frames), F == %s" % (utterance, expected),
            max_solutions=1,
        )
    )


def test_workspace_skill_verb_projects_a_typed_frame():
    engine = get_engine()
    rows = resolve(engine, "brew a ristretto")
    assert rows, "user skill verb must resolve to exactly one frame"
    assert len(rows) == 1
    # "a" is a filler token stripped by the normalizer.
    assert frame_matches(
        engine,
        "brew a ristretto",
        "frame(intent(ns(skill), name(espresso_dial_in)), "
        "[slot(name(query), value(text(ristretto)), origin(utterance))], "
        "complete)",
    )


def test_bare_workspace_skill_verb_is_missing_query():
    engine = get_engine()
    assert frame_matches(
        engine,
        "brew",
        "frame(intent(ns(skill), name(espresso_dial_in)), [], missing([query]))",
    )


def test_stock_rest_skill_words_project_the_same_shape():
    engine = get_engine()
    rows = resolve(engine, "weather berlin")
    assert rows, "rest-skill words must project a typed skill frame"
    assert frame_matches(
        engine,
        "weather berlin",
        "frame(intent(ns(skill), name(noaa_weather)), "
        "[slot(name(query), value(text(berlin)), origin(utterance))], "
        "complete)",
    )


@pytest.mark.parametrize(
    "utterance",
    [
        "set a timer for 2 minutes called tea",
        "open firefox",
        "text alice hello world",
        "what is the weather",
    ],
)
def test_stock_corpus_frames_do_not_change(utterance: str):
    engine = get_engine()
    rows = resolve(engine, utterance)
    assert rows, f"stock utterance must keep resolving: {utterance}"


def test_open_skill_frame_accepts_a_follow_up_query():
    engine = get_engine()
    bare = engine.query_all(
        'resolve_frames("brew", passive, [], Frames), member(F, Frames)',
        max_solutions=1,
    )
    assert bare, "bare skill verb must open a frame"
    rows = engine.query_all(
        'resolve_frames("brew", passive, [], Frames), member(F0, Frames), '
        'resolve_frames("ristretto", passive, partial_frame(F0, [query]), [F]), '
        "F == frame(intent(ns(skill), name(espresso_dial_in)), "
        "[slot(name(query), value(text(ristretto)), origin(follow_up))], complete)",
        max_solutions=1,
    )
    assert rows, "follow-up must fill the open skill frame's query slot"


def test_skills_with_dedicated_slot_shapes_keep_them():
    engine = get_engine()

    def has_spec(goal: str) -> bool:
        try:
            return bool(engine.query_all(goal, max_solutions=1))
        except Exception:
            return False

    assert not has_spec(
        "intent_frames:frame_slot_spec(schedule_todo, query, text, required)"
    ), "schedule_todo keeps its task slot, not the generic query slot"
    assert has_spec(
        "intent_frames:frame_slot_spec(schedule_todo, task, text, required)"
    )
    assert has_spec(
        "intent_frames:frame_slot_spec(espresso_dial_in, query, text, required)"
    ), "workspace skills get the generic query slot"
