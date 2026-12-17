"""
Python skills registry for Zara.

These skills are invoked when Prolog resolves an intent to python(Name).
"""

from typing import Any, Callable, Dict, List

from .coding.skills import (
    list_code_sessions,
    start_code_session,
    stop_code_session,
)
from .memory_skills import remember_fact
from .noaa import get_noaa_weather
from .todo_skills import (
    capture_todo,
    complete_todo,
    edit_todo,
    export_todos,
    list_todos,
    open_org_todos,
    reopen_todo,
    schedule_todo,
    search_todos,
    todo_brief,
)


TODO_SKILLS = frozenset(
    {
        "capture_todo",
        "complete_todo",
        "list_todos",
        "reopen_todo",
        "edit_todo",
        "search_todos",
        "schedule_todo",
        "export_todos",
        "open_org_todos",
        "todo_brief",
    }
)


CODE_SESSION_SKILLS = frozenset(
    {
        "start_code_session",
        "stop_code_session",
        "list_code_sessions",
    }
)


def say_hello(args: List[Any]) -> str:
    name = args[0] if args else "there"
    return f"Hello, {name}!"


def set_game_mode(args: List[Any]) -> str:
    from .voice_profile import set_voice_mode

    return set_voice_mode("game")


def set_normal_mode(args: List[Any]) -> str:
    from .voice_profile import set_voice_mode

    return set_voice_mode("normal")


def noaa_weather(args: List[Any]) -> str:
    payload = [
        arg for arg in args if arg is not None and str(arg).strip()
    ]
    if len(payload) > 2:
        raise ValueError(
            "noaa_weather takes a location or day, not narrative text"
        )
    return get_noaa_weather()


class PythonSkillRegistry:
    def __init__(self) -> None:
        self._skills: Dict[str, Callable[[List[Any]], str]] = {
            "say_hello": say_hello,
            "noaa_weather": noaa_weather,
            "set_game_mode": set_game_mode,
            "set_normal_mode": set_normal_mode,
            "remember_fact": remember_fact,
            "capture_todo": capture_todo,
            "complete_todo": complete_todo,
            "list_todos": list_todos,
            "reopen_todo": reopen_todo,
            "edit_todo": edit_todo,
            "search_todos": search_todos,
            "schedule_todo": schedule_todo,
            "export_todos": export_todos,
            "open_org_todos": open_org_todos,
            "todo_brief": todo_brief,
            "start_code_session": start_code_session,
            "stop_code_session": stop_code_session,
            "list_code_sessions": list_code_sessions,
        }
        self._todo_enabled = True
        self._coding_enabled = False

    def register(self, name: str, func: Callable[[List[Any]], str]) -> None:
        self._skills[name] = func

    def set_todo_enabled(self, enabled: bool) -> None:
        self._todo_enabled = bool(enabled)

    def set_coding_enabled(self, enabled: bool) -> None:
        self._coding_enabled = bool(enabled)

    def execute(self, skill_name: str, args: List[Any]) -> str:
        if not self._todo_enabled and skill_name in TODO_SKILLS:
            raise NotImplementedError(
                f"Python skill '{skill_name}' is disabled by todo.enabled=false"
            )
        if not self._coding_enabled and skill_name in CODE_SESSION_SKILLS:
            raise NotImplementedError(
                f"Python skill '{skill_name}' is disabled by coding_agents.enabled=false"
            )
        func = self._skills.get(skill_name)
        if func is None:
            raise NotImplementedError(f"Python skill '{skill_name}' is not implemented")
        return func(args)

    def list_skills(self) -> List[str]:
        return sorted(
            name
            for name in self._skills
            if (self._todo_enabled or name not in TODO_SKILLS)
            and (self._coding_enabled or name not in CODE_SESSION_SKILLS)
        )


python_skills = PythonSkillRegistry()
