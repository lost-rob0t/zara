"""Voice-facing coding session skills.

These handlers are registered in the Python skill registry and resolved
through ``coding_python_skill_intent/3`` in ``kb/intents.pl``. They bridge
the sync skill registry to the async :class:`CodingSessionManager` and are
meant to run on worker threads (never inside a running event loop; the agent
tools cover that path).
"""

from __future__ import annotations

import asyncio
from typing import Any, List, Optional

from .sessions import CodingAgentError, CodingSessionManager

_manager: Optional[CodingSessionManager] = None

_PREPOSITIONS = frozenset({"in", "at", "on", "to", "for", "with"})
_TERMINAL_WORDS = frozenset({"terminal", "tmux", "interactive", "tui"})


def configure_manager(manager: Optional[CodingSessionManager]) -> None:
    """Bind the manager used by voice skills (done at tool-registry load)."""

    global _manager
    _manager = manager


def _require_manager() -> CodingSessionManager:
    if _manager is None:
        raise RuntimeError(
            "coding sessions are not configured; enable coding_agents in config"
        )
    return _manager


def _run(coro: Any) -> Any:
    try:
        asyncio.get_running_loop()
    except RuntimeError:
        return asyncio.run(coro)
    raise RuntimeError(
        "coding session skills cannot run inside an event loop; use the agent tools"
    )


def _parse_project(args: List[Any]):
    """Return (project, terminal) from voice tokens, or (None, terminal)."""

    tokens = [str(token) for token in args]
    terminal = bool(tokens) and tokens[-1] in _TERMINAL_WORDS
    if terminal:
        tokens = tokens[:-1]
    if tokens and tokens[0] in _PREPOSITIONS:
        tokens = tokens[1:]
    project = tokens[0] if tokens else None
    return project, terminal


def start_code_session(args: List[Any]) -> str:
    manager = _require_manager()
    project, terminal = _parse_project(args)
    if not project:
        return "Which project should I start a coding session in?"
    try:
        session = _run(manager.start(project=project, tmux=terminal))
    except CodingAgentError as error:
        return str(error)
    if terminal:
        return (
            f"Started {session.harness} session {session.session_id} in {project}. "
            f"Attach with: tmux attach -t {session.tmux_name}"
        )
    return (
        f"Started {session.harness} session {session.session_id} in {project}. "
        "Tell me what to work on."
    )


def stop_code_session(args: List[Any]) -> str:
    manager = _require_manager()
    project, _ = _parse_project(args)
    if not project:
        return "Which project's coding session should I stop?"
    try:
        stopped = _run(manager.stop_project(project))
    except CodingAgentError as error:
        return str(error)
    return f"Stopped {len(stopped)} coding session(s) in {project}: {', '.join(stopped)}"


def list_code_sessions(args: List[Any]) -> str:
    manager = _require_manager()
    sessions = manager.list_sessions()
    if not sessions:
        return "No coding sessions."
    lines = [
        "- {session_id} [{state}] {harness} in {project} ({mode}, {turns} turns)".format(
            **session
        )
        for session in sessions
    ]
    return "Coding sessions:\n" + "\n".join(lines)
