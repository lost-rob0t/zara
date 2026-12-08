"""Coding session tools bound to a CodingSessionManager."""

from typing import List, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field


class CodeSessionStartArgs(BaseModel):
    project: str = Field(
        ...,
        description=(
            "Project alias from [coding_agents.projects] config or an absolute "
            "directory path."
        ),
    )
    harness: Optional[str] = Field(
        None,
        description=(
            "Harness name: opencode, claude, or a configured custom harness. "
            "Defaults to coding_agents.default_harness."
        ),
    )
    tmux: bool = Field(
        False,
        description=(
            "Launch the harness interactively in a detached tmux session for the "
            "human to attach, instead of managed headless turns."
        ),
    )


class CodeSessionSendArgs(BaseModel):
    session_id: str = Field(..., description="Coding session id, e.g. session-1a2b3c4d.")
    prompt: str = Field(..., description="Prompt to send to the coding agent.")


class CodeSessionReadArgs(BaseModel):
    session_id: str = Field(..., description="Coding session id, e.g. session-1a2b3c4d.")
    lines: int = Field(80, ge=1, le=2000, description="Pane lines to capture for tmux sessions.")


class CodeSessionIdArgs(BaseModel):
    session_id: str = Field(..., description="Coding session id, e.g. session-1a2b3c4d.")


def _code_session_error(error: Exception) -> str:
    from ...coding.sessions import CodingAgentError

    if isinstance(error, CodingAgentError):
        return str(error)
    return f"Coding session tool failed: {error}"


def build_code_session_tools(code_session_manager) -> List[StructuredTool]:
    """Build the harness-agnostic coding session tools for one manager."""

    @tool("code_session_start", args_schema=CodeSessionStartArgs)
    async def code_session_start(
        project: str, harness: Optional[str] = None, tmux: bool = False
    ) -> str:
        """Start a managed coding agent session in a project directory."""

        try:
            session = await code_session_manager.start(
                project=project, harness=harness, tmux=tmux
            )
        except Exception as error:
            return _code_session_error(error)
        if session.mode == "tmux":
            return (
                f"Started {session.harness} session {session.session_id} in "
                f"{session.project} inside tmux ({session.tmux_name}); the human "
                "can attach, and you can read the pane with code_session_read."
            )
        return (
            f"Started {session.harness} session {session.session_id} in "
            f"{session.project}. Send prompts with code_session_send and read "
            "replies with code_session_read."
        )

    @tool("code_session_send", args_schema=CodeSessionSendArgs)
    async def code_session_send(session_id: str, prompt: str) -> str:
        """Send one prompt to a managed coding session and return its output."""

        try:
            output = await code_session_manager.send(session_id, prompt)
        except Exception as error:
            return _code_session_error(error)
        return output or "(harness returned no output)"

    @tool("code_session_read", args_schema=CodeSessionReadArgs)
    async def code_session_read(session_id: str, lines: int = 80) -> str:
        """Read the latest output of a coding session."""

        try:
            output = await code_session_manager.read(session_id, lines=lines)
        except Exception as error:
            return _code_session_error(error)
        return output or "(no output)"

    @tool("code_session_list", args_schema=None)
    async def code_session_list() -> str:
        """List coding sessions and their states."""

        sessions = code_session_manager.list_sessions()
        if not sessions:
            return "No coding sessions."
        lines = [
            "- {session_id} [{state}] {harness} in {project} ({mode}, {turns} turns)".format(
                **session
            )
            for session in sessions
        ]
        return "Coding sessions:\n" + "\n".join(lines)

    @tool("code_session_stop", args_schema=CodeSessionIdArgs)
    async def code_session_stop(session_id: str) -> str:
        """Stop one coding session."""

        try:
            await code_session_manager.stop(session_id)
        except Exception as error:
            return _code_session_error(error)
        return f"Session {session_id} stopped."

    return [
        code_session_start,
        code_session_send,
        code_session_read,
        code_session_list,
        code_session_stop,
    ]
