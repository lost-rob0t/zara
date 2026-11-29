"""Coding session management.

`CodingSessionManager` tracks coding-agent sessions started by voice or agent
tools. Two modes:

- ``headless``: Zara owns every turn. Each :meth:`send` runs one bounded
  harness invocation (new or resumed) in the project directory and captures
  bounded output. No long-lived child process is kept between turns.
- ``tmux``: the harness runs interactively inside a detached tmux session so
  the human can attach; Zara types prompts and reads panes through tmux.

Everything is fail-closed: unknown projects, harnesses, and sessions raise
:class:`CodingAgentError`, output is bounded by config, and commands run
without a shell.
"""

from __future__ import annotations

import asyncio
import enum
import logging
import uuid
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Awaitable, Callable, Dict, List, Mapping, Optional, Tuple

from .harnesses import (
    HarnessSpec,
    build_headless_argv,
    build_interactive_argv,
    resolve_harness,
)

logger = logging.getLogger(__name__)

TMUX_TIMEOUT_SECONDS = 10.0
DEFAULT_READ_LINES = 80
DEFAULT_MAX_OUTPUT_CHARS = 20000
DEFAULT_MAX_SESSIONS = 4
DEFAULT_COMMAND_TIMEOUT_SECONDS = 1200.0
DEFAULT_HARNESS = "opencode"

Executor = Callable[[List[str], Optional[str], float], Awaitable[Tuple[int, str, str]]]


class CodingAgentError(Exception):
    """Raised when a coding session request cannot be satisfied."""


class CodingSessionState(enum.Enum):
    STARTING = "starting"
    READY = "ready"
    STOPPED = "stopped"
    FAILED = "failed"


CODING_SESSION_TERMINAL_STATES = frozenset(
    {CodingSessionState.STOPPED, CodingSessionState.FAILED}
)


@dataclass
class CodingSession:
    """One tracked coding-agent session."""

    session_id: str
    harness_session_id: str
    harness: str
    project: str
    mode: str
    state: CodingSessionState
    tmux_name: Optional[str] = None
    last_output: Optional[str] = None
    turns: int = 0
    error: Optional[str] = None


def _bounded(text: str, limit: int) -> str:
    return text[: max(limit, 0)]


async def _run_subprocess(
    argv: List[str], cwd: Optional[str], timeout: float
) -> Tuple[int, str, str]:
    process = await asyncio.create_subprocess_exec(
        *argv,
        cwd=cwd,
        stdin=asyncio.subprocess.DEVNULL,
        stdout=asyncio.subprocess.PIPE,
        stderr=asyncio.subprocess.PIPE,
    )
    stdout, stderr = await asyncio.wait_for(process.communicate(), timeout)
    return (
        process.returncode or 0,
        stdout.decode(errors="replace"),
        stderr.decode(errors="replace"),
    )


class CodingSessionManager:
    """Owns coding sessions and drives harnesses without a shell."""

    def __init__(self, config: Mapping[str, Any], executor: Optional[Executor] = None):
        self._default_harness = str(
            config.get("default_harness", DEFAULT_HARNESS) or DEFAULT_HARNESS
        )
        self._max_sessions = int(
            config.get("max_sessions", DEFAULT_MAX_SESSIONS) or DEFAULT_MAX_SESSIONS
        )
        self._command_timeout = float(
            config.get(
                "command_timeout_seconds", DEFAULT_COMMAND_TIMEOUT_SECONDS
            )
        )
        self._max_output_chars = int(
            config.get("max_output_chars", DEFAULT_MAX_OUTPUT_CHARS)
        )
        self._projects: Dict[str, str] = {
            str(alias): str(path)
            for alias, path in dict(config.get("projects", {})).items()
        }
        self._harnesses: Dict[str, Mapping[str, Any]] = dict(
            config.get("harnesses", {})
        )
        self._executor: Executor = executor or _run_subprocess
        self._sessions: Dict[str, CodingSession] = {}
        self._lock = asyncio.Lock()

    def _spec(self, harness: Optional[str]) -> HarnessSpec:
        name = harness or self._default_harness
        try:
            return resolve_harness(name, self._harnesses)
        except ValueError as error:
            raise CodingAgentError(str(error)) from error

    def _resolve_project(self, token: str) -> str:
        raw = self._projects.get(token, token)
        path = Path(raw).expanduser()
        if not path.is_absolute():
            raise CodingAgentError(f"unknown project '{token}'")
        if not path.is_dir():
            raise CodingAgentError(f"project directory '{path}' does not exist")
        return str(path)

    def _get_session(self, session_id: str) -> CodingSession:
        session = self._sessions.get(session_id)
        if session is None:
            raise CodingAgentError(f"unknown session '{session_id}'")
        return session

    async def start(
        self,
        project: str,
        harness: Optional[str] = None,
        tmux: bool = False,
    ) -> CodingSession:
        spec = self._spec(harness)
        project_path = self._resolve_project(project)
        session_id = f"session-{uuid.uuid4().hex[:8]}"
        harness_session_id = str(uuid.uuid4())
        mode = "tmux" if tmux else "headless"
        session = CodingSession(
            session_id=session_id,
            harness_session_id=harness_session_id,
            harness=spec.name,
            project=project_path,
            mode=mode,
            state=CodingSessionState.STARTING,
            tmux_name=session_id if tmux else None,
        )
        async with self._lock:
            active = [
                existing
                for existing in self._sessions.values()
                if existing.state not in CODING_SESSION_TERMINAL_STATES
            ]
            if len(active) >= self._max_sessions:
                raise CodingAgentError(
                    f"coding session limit ({self._max_sessions}) reached; "
                    "stop a session first"
                )
            self._sessions[session_id] = session
        if tmux:
            await self._launch_tmux(session, spec)
        else:
            session.state = CodingSessionState.READY
        logger.info(
            "[CodeSession] started %s harness=%s project=%s mode=%s",
            session_id,
            spec.name,
            project_path,
            mode,
        )
        return session

    async def _launch_tmux(self, session: CodingSession, spec: HarnessSpec) -> None:
        argv = [
            "tmux",
            "new-session",
            "-d",
            "-s",
            session.tmux_name,
            "-c",
            session.project,
            *build_interactive_argv(spec),
        ]
        try:
            returncode, _, stderr = await self._executor(
                argv, None, TMUX_TIMEOUT_SECONDS
            )
        except (TimeoutError, asyncio.TimeoutError) as error:
            session.state = CodingSessionState.FAILED
            session.error = f"tmux launch timed out: {error}"
            return
        if returncode != 0:
            session.state = CodingSessionState.FAILED
            session.error = _bounded(
                f"tmux launch failed: {stderr.strip()}", self._max_output_chars
            )
            return
        session.state = CodingSessionState.READY

    async def send(self, session_id: str, prompt: str) -> str:
        session = self._get_session(session_id)
        if session.state in CODING_SESSION_TERMINAL_STATES:
            raise CodingAgentError(
                f"session '{session_id}' is {session.state.value}"
            )
        spec = self._spec(session.harness)
        if session.mode == "tmux":
            await self._tmux_send(session, prompt)
            session.turns += 1
            return (
                f"Typed prompt into tmux session {session.tmux_name}; "
                "use read to capture the pane."
            )
        if not spec.supports_headless():
            raise CodingAgentError(
                f"harness '{spec.name}' has no headless mode; start it with tmux"
            )
        resume = session.turns > 0
        argv = build_headless_argv(
            spec, prompt, session.harness_session_id, resume=resume
        )
        try:
            returncode, stdout, stderr = await self._executor(
                argv, session.project, self._command_timeout
            )
        except (TimeoutError, asyncio.TimeoutError):
            raise CodingAgentError(
                f"harness '{spec.name}' timed out after "
                f"{self._command_timeout:g}s"
            ) from None
        if returncode != 0:
            detail = _bounded(stderr.strip() or stdout.strip(), self._max_output_chars)
            raise CodingAgentError(
                f"harness '{spec.name}' exited with {returncode}: {detail}"
            )
        session.last_output = _bounded(stdout, self._max_output_chars)
        session.turns += 1
        return session.last_output

    async def _tmux_send(self, session: CodingSession, prompt: str) -> None:
        target = session.tmux_name
        literal = ["tmux", "send-keys", "-l", "-t", target, prompt]
        enter = ["tmux", "send-keys", "-t", target, "Enter"]
        for argv in (literal, enter):
            await self._tmux_exec(session, argv)

    async def _tmux_exec(self, session: CodingSession, argv: List[str]) -> Tuple[int, str, str]:
        try:
            returncode, stdout, stderr = await self._executor(
                argv, None, TMUX_TIMEOUT_SECONDS
            )
        except (TimeoutError, asyncio.TimeoutError) as error:
            raise CodingAgentError(f"tmux command timed out: {error}") from error
        if returncode != 0:
            raise CodingAgentError(
                f"tmux command failed: {_bounded(stderr.strip(), self._max_output_chars)}"
            )
        return returncode, stdout, stderr

    async def read(self, session_id: str, lines: int = DEFAULT_READ_LINES) -> str:
        session = self._get_session(session_id)
        if session.mode == "tmux":
            capture = [
                "tmux",
                "capture-pane",
                "-p",
                "-t",
                session.tmux_name,
                "-S",
                f"-{max(int(lines), 1)}",
            ]
            _, stdout, _ = await self._tmux_exec(session, capture)
            return _bounded(stdout, self._max_output_chars)
        if session.last_output is None:
            raise CodingAgentError(
                f"session '{session_id}' has no output yet; send a prompt first"
            )
        return session.last_output

    async def stop(self, session_id: str) -> None:
        session = self._get_session(session_id)
        if session.state is CodingSessionState.STOPPED:
            raise CodingAgentError(f"session '{session_id}' is already stopped")
        if session.mode == "tmux" and session.state is CodingSessionState.READY:
            kill = ["tmux", "kill-session", "-t", session.tmux_name]
            try:
                returncode, _, stderr = await self._executor(
                    kill, None, TMUX_TIMEOUT_SECONDS
                )
            except (TimeoutError, asyncio.TimeoutError) as error:
                raise CodingAgentError(f"tmux kill timed out: {error}") from error
            if returncode != 0:
                session.error = _bounded(
                    f"tmux kill-session failed: {stderr.strip()}",
                    self._max_output_chars,
                )
        session.state = CodingSessionState.STOPPED
        logger.info("[CodeSession] stopped %s", session_id)

    async def stop_project(self, project: str) -> List[str]:
        """Stop every active session for one project; returns stopped ids."""

        project_path = self._resolve_project(project)
        async with self._lock:
            targets = [
                session
                for session in self._sessions.values()
                if session.project == project_path
                and session.state not in CODING_SESSION_TERMINAL_STATES
            ]
        if not targets:
            raise CodingAgentError(
                f"no active coding session for project '{project}'"
            )
        stopped = []
        for session in targets:
            await self.stop(session.session_id)
            stopped.append(session.session_id)
        return stopped

    def list_sessions(self) -> List[Dict[str, Any]]:
        return [
            {
                "session_id": session.session_id,
                "harness": session.harness,
                "project": session.project,
                "mode": session.mode,
                "state": session.state.value,
                "turns": session.turns,
            }
            for session in sorted(
                self._sessions.values(), key=lambda item: item.session_id
            )
        ]
