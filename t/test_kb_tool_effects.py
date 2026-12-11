"""KB-owned tool effect classification (slices 29) and the query classifier."""

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path

import pytest

from zara.prolog_engine import PrologEngine, _prolog_string

REPO_ROOT = Path(__file__).resolve().parent.parent


def engine() -> PrologEngine:
    return PrologEngine(REPO_ROOT / "main.pl")


def classifies(goal_text: str) -> bool:
    result = engine().query_once(
        f"command_loop:query_touches_effects({_prolog_string(goal_text)})"
    )
    return result is not None


def test_kb_declares_a_valid_effect_registry():
    rows = engine().query_all("kb_tool_effects:tool_effect(Tool, Class, Kinds)")
    assert rows, "the KB effect registry must not be empty"
    for row in rows:
        assert row["Class"] in {"read", "write", "effect"}
        for kind in row["Kinds"]:
            assert kind in {"process", "durable_state", "network"}


def test_sidecar_todo_and_command_surfaces_are_classified():
    expected = {
        "read_file": "read",
        "code_tasks": "effect",
        "code_task_cancel": "effect",
        "list_todos": "read",
        "add_todo": "write",
        "complete_todo": "write",
        "edit_todo": "effect",
        "export_todos": "effect",
        "open_org_todos": "effect",
        "greet": "read",
        "open": "effect",
        "search": "effect",
        "timer": "effect",
        "ask": "effect",
    }
    for tool, tool_class in expected.items():
        row = engine().query_once(f"kb_tool_effects:tool_effect({tool}, Class, _)")
        assert row is not None, f"{tool} is missing from the effect registry"
        assert row["Class"] == tool_class, tool


def test_effect_kinds_are_queryable_per_tool():
    rows = engine().query_all(
        "kb_tool_effects:tool_effect_kind(open, Kind)"
    )
    kinds = {row["Kind"] for row in rows}
    assert "process" in kinds


def test_effecting_tool_helper_distinguishes_reads():
    assert engine().query_once("kb_tool_effects:effecting_tool(open)") is not None
    assert engine().query_once("kb_tool_effects:effecting_tool(read_file)") is None


def test_classifier_flags_effect_reaching_goals():
    assert classifies('command_loop:handle_command("open firefox")')
    assert classifies('handle_command("open firefox")')
    assert classifies("commands:execute(open, [firefox])")
    assert classifies("execute(open, [firefox])")
    assert classifies("command_loop:execute_intent(open, [firefox])")
    assert classifies("call(command_loop:handle_command(\"open firefox\"))")
    assert classifies(
        "( kb_intents:verb_intent(open, I, A)"
        " -> command_loop:handle_command(\"open firefox\")"
        " ; true )"
    )


def test_classifier_passes_read_goals():
    assert not classifies("kb_intents:verb_intent(open, Intent, Args)")
    assert not classifies(
        "findall(V-I-A, kb_intents:verb_intent(V, I, A), List)"
    )
    assert not classifies("kb_device_providers:app_mapping(firefox, Cmd)")
    assert not classifies("kb_todo_context:infer_context([buy, milk], Tag, C, K)")
    assert not classifies("format(\"~w\", [hello])")
    assert not classifies("kb_file_skills:file_skill(read, Tool, Class)")


def test_classifier_fails_closed_to_read_on_unparsable_text():
    assert not classifies("this is not valid prolog ))) ((")


def test_classifier_reads_goals_with_trailing_period():
    assert classifies('command_loop:handle_command("open firefox").')
    assert not classifies("kb_intents:verb_intent(open, I, A).")


def test_effect_predicate_registry_has_the_core_surface():
    rows = engine().query_all("kb_tool_effects:effect_predicate(Name/Arity)")
    indicators = {(row["Name"], row["Arity"]) for row in rows}
    for required in {
        ("handle_command", 1),
        ("execute", 2),
        ("command_handler", 2),
        ("process_create", 3),
        ("launch_process", 2),
    }:
        assert required in indicators


@pytest.mark.parametrize(
    "tool,kind",
    [
        ("open", "process"),
        ("search", "network"),
        ("timer", "durable_state"),
        ("add_todo", "durable_state"),
        ("code_tasks", "process"),
    ],
)
def test_parametrized_effect_kinds(tool, kind):
    assert (
        engine().query_once(f"kb_tool_effects:tool_effect_kind({tool}, {kind})")
        is not None
    )
