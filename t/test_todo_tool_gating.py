"""Destructive todo tools carry the canonical approval marker (slice 31)."""

from zara.agent.tools.registry import ToolRegistry
from zara.agent.tools.todo_tools import build_todo_tools

DESTRUCTIVE = {"edit_todo", "export_todos", "open_org_todos", "delete_todo"}
BENIGN_MUTATIONS = {"add_todo", "complete_todo", "reopen_todo", "schedule_todo"}
READS = {"list_todos", "search_todos", "todo_brief"}


def _tool_metadata(name):
    for tool_def in build_todo_tools():
        if tool_def.name == name:
            return getattr(tool_def, "metadata", None) or {}
    raise AssertionError(f"{name} missing from build_todo_tools()")


def test_destructive_todo_tools_require_approval():
    for name in DESTRUCTIVE:
        assert _tool_metadata(name).get("zara_requires_approval") is True, name


def test_benign_todo_mutations_stay_ungated():
    for name in BENIGN_MUTATIONS:
        assert "zara_requires_approval" not in _tool_metadata(name), name


def test_todo_reads_stay_ungated():
    for name in READS:
        assert "zara_requires_approval" not in _tool_metadata(name), name


def test_registry_gates_destructive_todo_tools():
    registry = ToolRegistry()
    for tool_def in build_todo_tools():
        registry.register_tool(tool_def)
    for name in DESTRUCTIVE:
        assert registry.requires_approval(name, "chat-1") is True, name
    for name in BENIGN_MUTATIONS | READS:
        assert registry.requires_approval(name, "chat-1") is False, name


def test_todo_effect_flags_exist_in_the_kb():
    import os

    os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
    from pathlib import Path

    from zara.prolog_engine import PrologEngine

    engine = PrologEngine(Path(__file__).resolve().parent.parent / "main.pl")
    for name in DESTRUCTIVE | BENIGN_MUTATIONS:
        row = engine.query_once(f"kb_tool_effects:tool_effect({name}, Class, _)")
        assert row is not None, f"{name} missing from the KB effect registry"
        assert row["Class"] in {"write", "effect"}
