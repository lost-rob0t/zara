"""Delete verb for the human todo toolkit (issue #680)."""

from __future__ import annotations

import pytest

from zara.agent.tools.registry import TODO_TOOL_NAMES
from zara.agent.tools.todo_tools import build_todo_tools
from zara.database import DatabaseManager
from zara.org_todos import OrgTodoStore
from zara.python_skills import TODO_SKILLS, PythonSkillRegistry
from zara.todo_storage import TodoStore

AGENDA = """#+title: Zara
#+todo: TODO(t) STRT(s!) WAIT(w@/!) HOLD(h@/!) IDEA(i) LOOP(l!) | DONE(d!) KILL(k@/!)

* Current Work
Project prose must survive rewrites.

** STRT [#A] Build Org watch face :wearos:todo:
:PROPERTIES:
:ID:       5021ae0b-6b2f-4dc2-92c9-cc79b8ed1ed6
:OWNER:    user
:END:
SCHEDULED: <2026-09-17 Thu 18:00>
Keep this note.

** TODO Unrelated task :safe:
:PROPERTIES:
:ID:       9f34af61-9d7d-4b9a-9686-93d616c70e45
:OWNER:    user
:END:
Do not rewrite this block.

** TODO Duplicate capture
:PROPERTIES:
:ID:       31f14b8f-0000-0000-0000-000000000001
:END:

** TODO Duplicate capture
:PROPERTIES:
:ID:       3cf1c8ce-0000-0000-0000-000000000002
:END:
"""


def _write_agenda(root):
    root.mkdir(parents=True)
    path = root / "zara.org"
    path.write_text(AGENDA, encoding="utf-8")
    return path


@pytest.fixture
def store(tmp_path):
    database = DatabaseManager(tmp_path / "todos.db")
    todo_store = TodoStore(database)
    yield todo_store
    database.close()


def test_sqlite_delete_removes_row_and_children(store):
    todo_id = store.add_todo(
        "Buy milk",
        "TODO",
        tags=["errand"],
        scheduled_at="2026-09-20T19:30:00",
    )
    assert store.get_todo(todo_id) is not None

    store.delete_todo(todo_id)

    assert store.get_todo(todo_id) is None
    assert store.list_todos(include_done=True) == []
    assert store.tags_for(todo_id) == []
    assert store.list_occurrences() == []
    with pytest.raises(ValueError, match="not found"):
        store.delete_todo(todo_id)


def test_sqlite_delete_unknown_id_raises(store):
    with pytest.raises(ValueError, match="not found"):
        store.delete_todo(9999)


def test_sqlite_delete_works_after_completion(store):
    todo_id = store.add_todo("Ship it", "TODO")
    store.update_todo(todo_id, status="DONE")

    store.delete_todo(todo_id)

    assert store.get_todo(todo_id) is None
    assert store.list_todos(include_done=True) == []


def test_org_delete_round_trips_by_full_id(tmp_path):
    agenda = tmp_path / "agenda"
    path = _write_agenda(agenda)
    store = OrgTodoStore(agenda)
    todo_id = "31f14b8f-0000-0000-0000-000000000001"

    store.delete_todo(todo_id)

    assert store.get_todo(todo_id) is None
    remaining = {todo.id for todo in store.list_todos(include_done=True)}
    assert remaining == {
        "5021ae0b-6b2f-4dc2-92c9-cc79b8ed1ed6",
        "9f34af61-9d7d-4b9a-9686-93d616c70e45",
        "3cf1c8ce-0000-0000-0000-000000000002",
    }
    text = path.read_text(encoding="utf-8")
    assert "31f14b8f" not in text
    assert "Project prose must survive rewrites." in text
    assert "Do not rewrite this block." in text
    assert ":OWNER:    user" in text
    assert "Keep this note." in text


def test_org_delete_round_trips_by_unique_prefix(tmp_path):
    agenda = tmp_path / "agenda"
    path = _write_agenda(agenda)
    store = OrgTodoStore(agenda)

    store.delete_todo("3cf1c8ce")

    assert store.get_todo("3cf1c8ce-0000-0000-0000-000000000002") is None
    assert "3cf1c8ce" not in path.read_text(encoding="utf-8")
    assert store.get_todo("31f14b8f-0000-0000-0000-000000000001") is not None


def test_org_delete_unknown_id_raises(tmp_path):
    _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    with pytest.raises(ValueError, match="not found"):
        store.delete_todo("deadbeef00")


def test_org_delete_ambiguous_prefix_raises(tmp_path):
    _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    with pytest.raises(ValueError, match="not found"):
        store.delete_todo("3")


def test_skill_delete_reports_deletion(tmp_path, monkeypatch):
    store = OrgTodoStore(tmp_path / "agenda")
    todo_id = store.add_todo("Misfiled capture", "TODO")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import delete_todo

    assert delete_todo([todo_id]) == "Todo deleted."
    assert delete_todo([todo_id]) == "Todo not found."
    assert delete_todo([]) == "Provide todo id."
    assert delete_todo(["does-not-exist"]) == "Todo not found."


def test_skill_registry_routes_delete_todo(tmp_path, monkeypatch):
    from zara import todo_skills

    store = OrgTodoStore(tmp_path / "agenda")
    todo_id = store.add_todo("Misfiled capture", "TODO")
    monkeypatch.setattr(todo_skills, "_todo_store", lambda: store)

    assert "delete_todo" in TODO_SKILLS
    registry = PythonSkillRegistry()
    assert registry.execute("delete_todo", [todo_id]) == "Todo deleted."


def test_delete_todo_tool_is_registered_and_approval_gated():
    tools = {tool_def.name: tool_def for tool_def in build_todo_tools()}
    assert "delete_todo" in tools
    assert tools["delete_todo"].metadata.get("zara_requires_approval") is True
    assert "delete_todo" in TODO_TOOL_NAMES
