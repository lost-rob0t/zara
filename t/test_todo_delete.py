"""Delete verb for the human todo toolkit (issue #680)."""

from __future__ import annotations

import pytest

from zara.agent.tools.registry import TODO_TOOL_NAMES
from zara.agent.tools.todo_tools import build_todo_tools
from zara.database import DatabaseManager
from zara.org_todos import AmbiguousTodoId, OrgTodoStore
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
    with pytest.raises(AmbiguousTodoId) as raised:
        store.delete_todo("3")
    assert raised.value.needle == "3"
    assert raised.value.candidates == [
        "31f14b8f-0000-0000-0000-000000000001",
        "3cf1c8ce-0000-0000-0000-000000000002",
    ]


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


LONE_AGENDA = """#+title: Zara
#+todo: TODO(t) STRT(s!) WAIT(w@/!) HOLD(h@/!) IDEA(i) LOOP(l!) | DONE(d!) KILL(k@/!)

** TODO Lone task
:PROPERTIES:
:ID:       abcd1234-0000-0000-0000-000000000009
:END:
Do not lose this block.
"""


def _write_lone_agenda(root):
    root.mkdir(parents=True)
    path = root / "zara.org"
    path.write_text(LONE_AGENDA, encoding="utf-8")
    return path


@pytest.mark.parametrize("empty_id", ["#", "##", "# ", "  #  ", ""])
def test_org_store_rejects_empty_ids_before_any_mutation(tmp_path, empty_id):
    path = _write_lone_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    before = path.read_bytes()

    with pytest.raises(ValueError, match="empty"):
        store.update_todo(empty_id, status="DONE")
    with pytest.raises(ValueError, match="empty"):
        store.delete_todo(empty_id)
    assert store.get_todo(empty_id) is None
    assert store.tags_for(empty_id) == []

    assert path.read_bytes() == before
    assert len(store.list_todos(include_done=True)) == 1


@pytest.mark.parametrize("empty_id", ["#", "##", "# "])
def test_sqlite_store_rejects_empty_ids(store, empty_id):
    todo_id = store.add_todo("Only todo", "TODO")

    assert store.get_todo(empty_id) is None
    with pytest.raises(ValueError, match="empty"):
        store.update_todo(empty_id, status="DONE")
    with pytest.raises(ValueError, match="empty"):
        store.delete_todo(empty_id)

    assert [row.id for row in store.list_todos(include_done=True)] == [todo_id]
    assert store.get_todo(todo_id).status == "TODO"


@pytest.mark.parametrize(
    "empty_id",
    ["#", "##", "# ", ""],
)
def test_org_skills_reject_empty_ids_without_mutation(tmp_path, monkeypatch, empty_id):
    path = _write_lone_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import complete_todo, delete_todo, edit_todo, reopen_todo

    before = path.read_bytes()
    assert delete_todo([empty_id]) == "Invalid todo id."
    assert edit_todo([empty_id, "rewritten"]) == "Invalid todo id."
    assert complete_todo([empty_id]) == "Invalid todo id."
    assert reopen_todo([empty_id]) == "Invalid todo id."

    assert path.read_bytes() == before
    assert len(store.list_todos(include_done=True)) == 1


@pytest.mark.parametrize("empty_id", ["#", "##", "# ", ""])
def test_sqlite_skills_reject_empty_ids_without_mutation(tmp_path, monkeypatch, empty_id):
    database = DatabaseManager(tmp_path / "todos.db")
    store = TodoStore(database)
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import complete_todo, delete_todo, edit_todo, reopen_todo

    todo_id = store.add_todo("Only todo", "TODO")
    try:
        assert delete_todo([empty_id]) == "Invalid todo id."
        assert edit_todo([empty_id, "rewritten"]) == "Invalid todo id."
        assert complete_todo([empty_id]) == "Invalid todo id."
        assert reopen_todo([empty_id]) == "Invalid todo id."

        surviving = store.list_todos(include_done=True)
        assert [row.id for row in surviving] == [todo_id]
        assert surviving[0].status == "TODO"
        assert surviving[0].title == "Only todo"
    finally:
        database.close()


def test_org_skill_delete_ambiguous_prefix_lists_candidates(tmp_path, monkeypatch):
    path = _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import delete_todo

    before = path.read_bytes()
    assert delete_todo(["3"]) == (
        "Ambiguous todo id '3' matches multiple todos: "
        "#31f14b8f, #3cf1c8ce."
    )
    assert path.read_bytes() == before
    assert len(store.list_todos(include_done=True)) == 4


def test_org_skill_complete_ambiguous_prefix_lists_candidates(tmp_path, monkeypatch):
    _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import complete_todo, reopen_todo

    before = [(row.id, row.status) for row in store.list_todos(include_done=True)]
    assert complete_todo(["3"]) == (
        "Ambiguous todo id '3' matches multiple todos: "
        "#31f14b8f, #3cf1c8ce."
    )
    assert reopen_todo(["3"]) == (
        "Ambiguous todo id '3' matches multiple todos: "
        "#31f14b8f, #3cf1c8ce."
    )
    after = [(row.id, row.status) for row in store.list_todos(include_done=True)]
    assert after == before


def test_org_skill_edit_ambiguous_prefix_lists_candidates(tmp_path, monkeypatch):
    _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import edit_todo

    assert edit_todo(["3", "rewritten"]) == (
        "Ambiguous todo id '3' matches multiple todos: "
        "#31f14b8f, #3cf1c8ce."
    )
    assert all(row.title != "rewritten" for row in store.list_todos(include_done=True))


def test_org_skill_schedule_and_open_reject_empty_ids(tmp_path, monkeypatch):
    path = _write_lone_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import open_org_todos, schedule_todo

    before = path.read_bytes()
    assert schedule_todo(["##", "2026-12-20 10:00"]) == "Invalid todo id."
    assert open_org_todos(["##"]) == "Org editor target: " + str(store.root)

    assert path.read_bytes() == before
    assert len(store.list_todos(include_done=True)) == 1


def test_skill_delete_unique_prefix_still_resolves(tmp_path, monkeypatch):
    _write_agenda(tmp_path / "agenda")
    store = OrgTodoStore(tmp_path / "agenda")
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import delete_todo

    assert delete_todo(["3cf1c8ce"]) == "Todo deleted."
    assert store.get_todo("3cf1c8ce-0000-0000-0000-000000000002") is None
    assert store.get_todo("31f14b8f-0000-0000-0000-000000000001") is not None


def test_sqlite_skill_unknown_textual_id_reports_invalid(tmp_path, monkeypatch):
    database = DatabaseManager(tmp_path / "todos.db")
    store = TodoStore(database)
    monkeypatch.setattr("zara.todo_skills._todo_store", lambda: store)
    from zara.todo_skills import delete_todo

    todo_id = store.add_todo("Survivor", "TODO")
    try:
        assert delete_todo(["does-not-exist"]) == "Invalid todo id."
        assert store.get_todo(todo_id) is not None
    finally:
        database.close()
