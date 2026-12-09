"""Agent chat tools: durable subagent chats modeled on ChatGPT dots.

Zara's chat system mirrors the ChatGPT dots model (launched Sept 2026): the
operator talks to Zara in one long-lived parent thread, and Zara (or the
operator) spawns many concurrent subagent chats from it. Each spawned chat is
a persistent named thread with an ongoing responsibility, replies when
messaged, keeps its transcript between turns, and exposes an activity view.

Tool surface:

- ``chat_spawn``: create a subagent chat with a name and responsibility.
- ``chat_send``: message a chat; the subagent replies back in the same thread.
- ``chat_act``: one tool with an action vocabulary for the activity view:
  steer (change direction), context (inject material), interrupt (cancel the
  in-flight turn), pause, resume, and stop.
- ``chat_read``: read a chat's transcript (bounded).
- ``chat_status``: inspect one chat's state.
- ``chat_list``: list every spawned chat (activity view).

The tools drive a hub behind a duck-typed seam (:class:`ChatHub`). Hub
implementations own the durable threads and MUST surface subagent chats to
the operator's UIs: chat ids are openable as normal conversations over the
ZARA/1 protocol (conversation.open), turns are published on the daemon
publish/subscribe channel for streaming, and the parent thread renders a
compact sub-chat thread view from hub-published chat metadata. Hub tools share
Zara's existing tool-approval policy; there is no second approval channel. The
state-changing tools (chat_spawn, chat_send, chat_act) carry
``zara_requires_approval`` metadata so they sit behind the existing approval
boundary when the hub wiring lands; the read-only views (chat_read,
chat_status, chat_list) do not.

Planned follow-on milestones (marked in .prolog/kb/agent_chats.pl and
wiki/agent-chat-tools.org): the concrete hub, the parent-thread sub-chat view,
and Zara's own single persistent primary chat.
"""

from __future__ import annotations

from typing import Any, Dict, List, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

CHAT_TOOL_NAMES = frozenset(
    {
        "chat_spawn",
        "chat_send",
        "chat_act",
        "chat_read",
        "chat_status",
        "chat_list",
    }
)

CHAT_NAME_MAX_CHARS = 80
CHAT_RESPONSIBILITY_MAX_CHARS = 4000
CHAT_MESSAGE_MAX_CHARS = 20000

CHAT_ACTIONS = frozenset(
    {"steer", "context", "interrupt", "pause", "resume", "stop"}
)
CHAT_ACTIONS_REQUIRING_VALUE = frozenset({"steer", "context"})


class ChatHubError(Exception):
    """Raised when a chat hub cannot satisfy a request."""


class ChatSpawnArgs(BaseModel):
    name: str = Field(
        ...,
        description="Short stable name for the new chat, e.g. 'research'.",
    )
    responsibility: str = Field(
        ...,
        description=(
            "Ongoing responsibility for this chat, not a one-off task: what it "
            "tracks or owns, how it should work, and what needs approval."
        ),
    )


class ChatSendArgs(BaseModel):
    chat_id: str = Field(..., description="Chat id, e.g. chat-1a2b3c4d.")
    message: str = Field(..., description="Message to send to the chat.")


class ChatActArgs(BaseModel):
    chat_id: str = Field(..., description="Chat id, e.g. chat-1a2b3c4d.")
    action: str = Field(
        ...,
        description=(
            "One of: steer (change direction), context (inject material), "
            "interrupt (cancel the in-flight turn), pause, resume, stop."
        ),
    )
    value: Optional[str] = Field(
        None,
        description="Required for steer and context; ignored by the other actions.",
    )


class ChatReadArgs(BaseModel):
    chat_id: str = Field(..., description="Chat id, e.g. chat-1a2b3c4d.")
    lines: int = Field(
        80, ge=1, le=2000, description="Maximum transcript lines to return."
    )


class ChatIdArgs(BaseModel):
    chat_id: str = Field(..., description="Chat id, e.g. chat-1a2b3c4d.")


def _short(text: str, limit: int = 120) -> str:
    clean = " ".join(str(text).split())
    if len(clean) <= limit:
        return clean
    return clean[: limit - 1] + "…"


def _chat_error(error: Exception) -> str:
    if isinstance(error, ChatHubError):
        return str(error)
    return f"Chat tool failed: {error}"


def _format_status(row: Dict[str, Any]) -> str:
    lines = [
        f"Chat {row.get('chat_id', '?')}: {row.get('status', 'unknown')}",
        f"Name: {row.get('name', '?')}",
        f"Responsibility: {_short(str(row.get('responsibility', '')), 160)}",
    ]
    if "turns" in row:
        lines.append(f"Turns: {row['turns']}")
    return "\n".join(lines)


def build_chat_tools(hub) -> List[StructuredTool]:
    """Build the agent chat tools for one bound chat hub."""

    if hub is None:
        return []

    @tool("chat_spawn", args_schema=ChatSpawnArgs)
    async def chat_spawn(name: str, responsibility: str) -> str:
        """Spawn a persistent named subagent chat with an ongoing responsibility."""

        clean_name = name.strip()
        if not clean_name:
            return "Provide a name for the new chat."
        if len(clean_name) > CHAT_NAME_MAX_CHARS:
            return f"Invalid name: chat names are limited to {CHAT_NAME_MAX_CHARS} characters."
        clean_responsibility = responsibility.strip()
        if not clean_responsibility:
            return "Provide an ongoing responsibility for the new chat."
        if len(clean_responsibility) > CHAT_RESPONSIBILITY_MAX_CHARS:
            return (
                f"Invalid responsibility: responsibilities are limited to "
                f"{CHAT_RESPONSIBILITY_MAX_CHARS} characters."
            )
        try:
            created = await hub.spawn(
                name=clean_name, responsibility=clean_responsibility
            )
        except Exception as error:
            return _chat_error(error)
        chat_id = created.get("chat_id", "?") if isinstance(created, dict) else "?"
        return (
            f"Spawned chat {chat_id} ({clean_name}). Responsibility: "
            f"{_short(clean_responsibility, 160)} Use chat_send to message it, "
            "chat_act to steer, add context, or stop it, and chat_list for the "
            "activity view."
        )

    @tool("chat_send", args_schema=ChatSendArgs)
    async def chat_send(chat_id: str, message: str) -> str:
        """Message a chat and return the subagent's reply from the same thread."""

        if not message.strip():
            return "Provide a message to send."
        if len(message) > CHAT_MESSAGE_MAX_CHARS:
            return (
                f"Invalid message: messages are limited to "
                f"{CHAT_MESSAGE_MAX_CHARS} characters."
            )
        try:
            reply = await hub.send(chat_id, message)
        except Exception as error:
            return _chat_error(error)
        return reply or "(no reply)"

    @tool("chat_act", args_schema=ChatActArgs)
    async def chat_act(chat_id: str, action: str, value: Optional[str] = None) -> str:
        """Act on a chat: steer, add context, interrupt, pause, resume, or stop it."""

        clean_action = action.strip().lower()
        if clean_action not in CHAT_ACTIONS:
            return (
                f"Unknown action '{action}'. Valid actions: "
                f"{', '.join(sorted(CHAT_ACTIONS))}."
            )
        clean_value = (value or "").strip() or None
        if clean_action in CHAT_ACTIONS_REQUIRING_VALUE and not clean_value:
            return f"Action '{clean_action}' requires a value."
        try:
            outcome = await hub.act(chat_id, clean_action, value=clean_value)
        except Exception as error:
            return _chat_error(error)
        return outcome or f"Chat {chat_id} {clean_action} acknowledged."

    @tool("chat_read", args_schema=ChatReadArgs)
    async def chat_read(chat_id: str, lines: int = 80) -> str:
        """Read a bounded slice of a chat's transcript."""

        try:
            transcript = await hub.read(chat_id, lines=int(lines))
        except Exception as error:
            return _chat_error(error)
        return transcript or "(no transcript)"

    @tool("chat_status", args_schema=ChatIdArgs)
    async def chat_status(chat_id: str) -> str:
        """Report one chat's state, responsibility, and progress."""

        try:
            row = await hub.status(chat_id)
        except Exception as error:
            return _chat_error(error)
        return _format_status(row) if isinstance(row, dict) else str(row)

    @tool("chat_list", args_schema=None)
    async def chat_list() -> str:
        """List every spawned chat: the activity view across subagent chats."""

        rows = await hub.list_chats()
        if not rows:
            return "No chats."
        lines = [
            f"- {row.get('chat_id', '?')} [{row.get('status', '?')}] "
            f"{row.get('name', '?')}: {_short(str(row.get('responsibility', '')), 80)} "
            f"({row.get('turns', 0)} turns)"
            for row in rows
            if isinstance(row, dict)
        ]
        if not lines:
            return "No chats."
        return "Chats:\n" + "\n".join(lines)

    chat_spawn.metadata = {"zara_requires_approval": True}
    chat_send.metadata = {"zara_requires_approval": True}
    chat_act.metadata = {"zara_requires_approval": True}

    return [chat_spawn, chat_send, chat_act, chat_read, chat_status, chat_list]
