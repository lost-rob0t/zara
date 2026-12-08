"""Voice skills and agent tools for coding sessions."""

import asyncio
from types import SimpleNamespace
from unittest.mock import patch

import pytest

from zara.coding.sessions import CodingAgentError
from zara.coding.skills import (
    configure_manager,
    list_code_sessions,
    start_code_session,
    stop_code_session,
)
from zara.python_skills import CODE_SESSION_SKILLS, PythonSkillRegistry, python_skills


class FakeManager:
    def __init__(self):
        self.started = []
        self.sent = []
        self.stopped_projects = []
        self.stopped_ids = []
        self.sessions = [
            {
                "session_id": "session-aaaaaaaa",
                "harness": "opencode",
                "project": "/tmp/proj",
                "mode": "headless",
                "state": "ready",
                "turns": 2,
            }
        ]

    async def start(self, project, harness=None, tmux=False):
        self.started.append((project, harness, tmux))
        return SimpleNamespace(
            session_id="session-1234abcd",
            harness="opencode",
            project="/tmp/proj",
            mode="tmux" if tmux else "headless",
            tmux_name="session-1234abcd" if tmux else None,
            state="ready",
        )

    async def send(self, session_id, prompt):
        self.sent.append((session_id, prompt))
        return "did the work"

    async def read(self, session_id, lines=80):
        return "pane text"

    async def stop(self, session_id):
        self.stopped_ids.append(session_id)

    async def stop_project(self, project):
        self.stopped_projects.append(project)
        return ["session-aaaaaaaa"]

    def list_sessions(self):
        return self.sessions


@pytest.fixture(autouse=True)
def configured_manager():
    manager = FakeManager()
    configure_manager(manager)
    yield manager
    configure_manager(None)


def test_stop_code_session_reports_no_session_failures(configured_manager):
    configured_manager.fail = CodingAgentError("no active coding session for 'proj'")

    async def failing_stop(project):
        raise configured_manager.fail

    configured_manager.stop_project = failing_stop
    assert "no active coding session" in stop_code_session(["proj"])


def test_skill_without_manager_raises_useful_error():
    configure_manager(None)
    with pytest.raises(RuntimeError, match="not configured"):
        list_code_sessions([])


def test_skill_inside_event_loop_directs_to_agent_tools():
    configure_manager(FakeManager())

    async def call_skill_in_loop():
        return start_code_session(["proj"])

    with pytest.raises(RuntimeError, match="agent tools"):
        asyncio.run(call_skill_in_loop())


def test_coding_skills_form_one_gated_surface():
    registry = PythonSkillRegistry()
    registry.set_coding_enabled(False)
    assert CODE_SESSION_SKILLS.isdisjoint(registry.list_skills())
    with pytest.raises(NotImplementedError, match="disabled"):
        registry.execute("start_code_session", ["proj"])


def test_start_code_session_parses_project_and_terminal_selector(configured_manager):
    assert "session-1234abcd" in start_code_session(["zarathushtra"])
    assert configured_manager.started == [("zarathushtra", None, False)]

    start_code_session(["in", "zarathushtra", "terminal"])
    assert configured_manager.started[-1] == ("zarathushtra", None, True)


def test_start_code_session_without_project_asks(configured_manager):
    assert "which project" in start_code_session([]).lower()
    assert configured_manager.started == []


def test_start_code_session_reports_failures_as_responses(configured_manager):
    configured_manager.fail = CodingAgentError("unknown project 'nowhere'")

    async def failing_start(project, harness=None, tmux=False):
        raise configured_manager.fail

    configured_manager.start = failing_start
    assert "unknown project" in start_code_session(["nowhere"])


def test_stop_code_session_stops_whole_project(configured_manager):
    assert "session-aaaaaaaa" in stop_code_session(["zarathushtra"])
    assert configured_manager.stopped_projects == ["zarathushtra"]


def test_stop_code_session_without_project_asks(configured_manager):
    assert "which project" in stop_code_session([]).lower()
    assert configured_manager.stopped_projects == []


def test_list_code_sessions_formats_rows(configured_manager):
    report = list_code_sessions([])
    assert "session-aaaaaaaa" in report
    assert "opencode" in report


def test_list_code_sessions_without_sessions(configured_manager):
    configured_manager.sessions = []
    assert "no coding sessions" in list_code_sessions([]).lower()


def build_tools(manager):
    from zara.agent.tools.builtin_tools import build_code_session_tools

    return {tool.name: tool for tool in build_code_session_tools(manager)}


def test_code_session_tools_are_exposed():
    tools = build_tools(FakeManager())
    assert set(tools) == {
        "code_session_start",
        "code_session_send",
        "code_session_read",
        "code_session_list",
        "code_session_stop",
    }


def test_code_session_start_tool_drives_manager():
    manager = FakeManager()
    start = build_tools(manager)["code_session_start"]

    result = asyncio.run(
        start.ainvoke({"project": "proj", "harness": "claude", "tmux": True})
    )

    assert manager.started == [("proj", "claude", True)]
    assert "session-1234abcd" in result


def test_code_session_send_and_read_tools():
    manager = FakeManager()
    tools = build_tools(manager)
    sent = asyncio.run(tools["code_session_send"].ainvoke(
        {"session_id": "session-1234abcd", "prompt": "run tests"}
    ))
    assert manager.sent == [("session-1234abcd", "run tests")]
    assert "did the work" in sent

    read = asyncio.run(tools["code_session_read"].ainvoke(
        {"session_id": "session-1234abcd"}
    ))
    assert read == "pane text"


def test_code_session_tool_errors_return_text_not_raise():
    manager = FakeManager()

    async def failing_send(session_id, prompt):
        raise CodingAgentError("harness exploded")

    manager.send = failing_send
    send = build_tools(manager)["code_session_send"]

    result = asyncio.run(send.ainvoke(
        {"session_id": "session-1", "prompt": "hi"}
    ))
    assert "harness exploded" in result


def test_code_session_list_and_stop_tools():
    manager = FakeManager()
    tools = build_tools(manager)
    listed = asyncio.run(tools["code_session_list"].ainvoke({}))
    assert "session-aaaaaaaa" in listed
    stopped = asyncio.run(
        tools["code_session_stop"].ainvoke({"session_id": "session-aaaaaaaa"})
    )
    assert manager.stopped_ids == ["session-aaaaaaaa"]
    assert "session-aaaaaaaa" in stopped


class FakeConfig:
    def __init__(self, *, coding=False, with_getter=None):
        self.coding = coding
        self._with_getter = with_getter

    def get_section(self, name):
        if name == "tool_approval":
            return {}
        if name == "coding_agents":
            return {"enabled": self.coding}
        if name == "skills":
            # These tests own the todo/coding goal contracts; the skill
            # surface has its own goal contract in t/test_skill_wiring.py.
            return {"prolog_enabled": False}
        return {}

    def get_tool_config(self):
        return {}

    def get_experts_config(self):
        return {"enabled": False, "extra_roots": []}

    def get_coding_agents_config(self):
        if self._with_getter is not None:
            return self._with_getter
        return {
            "enabled": self.coding,
            "default_harness": "opencode",
            "max_sessions": 4,
            "command_timeout_seconds": 1200.0,
            "max_output_chars": 20000,
            "projects": {},
            "harnesses": {},
        }


class FakeProlog:
    def __init__(self):
        self.goals = []

    def query_once(self, goal):
        self.goals.append(goal)
        return {}


def fake_builtin_tools(*_args, code_session_manager=None, **_kwargs):
    tools = [SimpleNamespace(name="calculator")]
    if code_session_manager is not None:
        tools.append(SimpleNamespace(name="code_session_start"))
    return tools


def test_tool_registry_disables_coding_surface(tmp_path):
    from zara.agent.tools.registry import ToolRegistry, CODE_SESSION_TOOL_NAMES

    prolog = FakeProlog()
    registry = ToolRegistry(prolog_engine=prolog, config=FakeConfig(coding=False))
    try:
        with patch(
            "zara.agent.tools.builtin_tools.get_builtin_tools",
            side_effect=fake_builtin_tools,
        ):
            registry.load_builtin_tools()

        assert registry.list_tools() == ["calculator"]
        assert prolog.goals == [
            "kb_intents:set_todo_intents_enabled(true)",
            "kb_intents:set_coding_intents_enabled(false)",
        ]
        assert CODE_SESSION_SKILLS.isdisjoint(python_skills.list_skills())
    finally:
        python_skills.set_coding_enabled(True)


def test_tool_registry_enables_coding_surface_with_manager(tmp_path):
    from zara.agent.tools.registry import ToolRegistry, CODE_SESSION_TOOL_NAMES

    prolog = FakeProlog()
    config = FakeConfig(coding=True)
    registry = ToolRegistry(prolog_engine=prolog, config=config)
    try:
        captured = {}

        def capturing_builtin(*_args, code_session_manager=None, **_kwargs):
            captured["manager"] = code_session_manager
            return fake_builtin_tools(code_session_manager=code_session_manager)

        with patch(
            "zara.agent.tools.builtin_tools.get_builtin_tools",
            side_effect=capturing_builtin,
        ):
            registry.load_builtin_tools()

        assert captured["manager"] is not None
        assert set(registry.list_tools()) == {
            "calculator",
            "code_session_start",
        }
        assert prolog.goals == [
            "kb_intents:set_todo_intents_enabled(true)",
            "kb_intents:set_coding_intents_enabled(true)",
        ]
        assert CODE_SESSION_SKILLS.issubset(set(python_skills.list_skills()))
    finally:
        python_skills.set_coding_enabled(True)
        configure_manager(None)


def test_invalid_coding_enabled_setting_is_rejected():
    from zara.agent.tools.registry import ToolRegistry

    registry = ToolRegistry(config=FakeConfig(coding="false"))
    with patch(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        side_effect=fake_builtin_tools,
    ), pytest.raises(ValueError, match="coding_agents.enabled"):
        registry.load_builtin_tools()
