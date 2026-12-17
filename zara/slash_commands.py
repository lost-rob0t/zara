"""Canonical slash-command pipeline over the Prolog registry (#648).

Commands are declared in the user's Prolog config (``slash_command/3`` in
``kb_config``) and resolved by ``modules/slash_commands.pl``; this module is
the thin Python boundary every surface shares. It never parses or expands
commands itself — all registration, argument substitution, and built-in
dispatch logic lives in Prolog, read through :class:`PrologEngine`.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Mapping, Optional

from .prolog_engine import PrologEngine


def prolog_string_literal(text: str) -> str:
    """Render one double-quoted Prolog string literal with escapes."""

    escaped = text.replace("\\", "\\\\").replace('"', '\\"')
    return f'"{escaped}"'


@dataclass(frozen=True)
class SlashCommand:
    """One registry entry as surfaced to command menus."""

    name: str
    description: str
    kind: str
    takes_args: bool


@dataclass(frozen=True)
class SlashDecision:
    """One resolution result from the Prolog registry.

    kind selects the payload meaning:
        insert  - text is the expanded composition, detail is manual|auto
        invoke  - text is the goal to execute, detail is ''
        builtin - text is the built-in name, detail is its argument text
        unknown - text is the command name, detail names the alternatives
        error   - text is the reason, detail is ''
    """

    kind: str
    text: str
    detail: str = ""


def _as_text(value: Any) -> str:
    if isinstance(value, bytes):
        return value.decode("utf-8", errors="replace")
    if isinstance(value, str):
        return value
    if value is None:
        return ""
    return str(value)


def decision_from_solution(solution: Optional[Mapping[str, Any]]) -> Optional[SlashDecision]:
    """Decode one flat ``resolve_slash_decision`` solution binding."""

    if not solution:
        return None
    kind = _as_text(solution.get("Kind")).strip().lower()
    if not kind:
        return None
    return SlashDecision(
        kind=kind,
        text=_as_text(solution.get("A")),
        detail=_as_text(solution.get("B")),
    )


def command_from_solution(solution: Mapping[str, Any]) -> Optional[SlashCommand]:
    """Decode one ``slash_command_summary`` binding into a menu entry."""

    name = _as_text(solution.get("N")).strip()
    if not name:
        return None
    takes = _as_text(solution.get("A")).strip().lower() == "true"
    return SlashCommand(
        name=name,
        description=_as_text(solution.get("D")),
        kind=_as_text(solution.get("K")).strip().lower(),
        takes_args=takes,
    )


def invoke_gate_from_solutions(solutions) -> bool:
    """Shared fail-closed invoke-gate decision (#648/#652).

    True means the goal requires approval. The ONLY pure verdict is a
    successful classification that returns zero solutions (the Prolog goal
    failed); a missing or failed classification, a malformed receipt, or
    any solution at all gates the goal.
    """

    if solutions is None:
        return True
    return bool(tuple(solutions))


class SlashCommandService:
    """Registry reads and gated invocation through one Prolog engine."""

    def __init__(self, engine) -> None:
        self.engine = engine

    def resolve_goal(self, text: str) -> str:
        return (
            "slash_commands:resolve_slash_decision("
            f"{prolog_string_literal(text)}, Kind, A, B)"
        )

    def _query_once(self, goal: str) -> Optional[Mapping[str, Any]]:
        query = getattr(self.engine, "query_once", None)
        if not callable(query):
            return None
        return query(goal)

    def resolve(self, text: str) -> SlashDecision:
        solution = self._query_once(self.resolve_goal(text))
        decision = decision_from_solution(solution)
        if decision is not None:
            return decision
        return SlashDecision(kind="error", text="empty_command", detail="")

    def commands(self, limit: int = 64) -> list[SlashCommand]:
        query = getattr(self.engine, "query_all", None)
        if not callable(query):
            return []
        solutions = query(
            "slash_commands:slash_command_summary(N, D, K, A)",
            max_solutions=max(1, int(limit)),
        )
        commands: list[SlashCommand] = []
        for solution in solutions:
            command = command_from_solution(solution)
            if command is not None:
                commands.append(command)
        commands.sort(key=lambda command: command.name)
        return commands

    def invoke_requires_approval(self, goal_text: str) -> bool:
        """Classify one invoke goal with the canonical Prolog effect gate.

        The classification lives in Prolog (``command_loop:query_touches_effects/1``
        over ``kb/tool_effects.pl``); a classification failure fails closed so a
        state-changing goal can never slip through ungated.
        """

        query = getattr(self.engine, "query_once", None)
        if not callable(query):
            return True
        try:
            result = query(
                "command_loop:query_touches_effects("
                f"{prolog_string_literal(goal_text)})"
            )
        except Exception:
            return invoke_gate_from_solutions(None)
        return invoke_gate_from_solutions([result] if result is not None else [])

    def execute_invoke(self, goal_text: str) -> Optional[Mapping[str, Any]]:
        return self._query_once(goal_text)


__all__ = [
    "SlashCommand",
    "SlashCommandService",
    "SlashDecision",
    "command_from_solution",
    "decision_from_solution",
    "invoke_gate_from_solutions",
    "prolog_string_literal",
]
