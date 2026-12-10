"""Shared fork path for desktop chat surfaces."""

from __future__ import annotations

from typing import Optional

from ..conversation.service import ConversationUpdate


def fork_conversation_here(window, message_id: str) -> Optional[ConversationUpdate]:
    """Fork the current conversation at one message and bind the fork.

    The service copies the chat prefix into a new conversation and leaves
    the original untouched and selected; only after the fork exists does
    this helper move the surface onto it, so a rejected fork never
    disturbs the current view. Both chat surfaces behave identically:
    FullChatWindow loads and refreshes its history sidebar, QuickCopilotWindow
    rebinds its projected state.
    """
    conversations = window.conversations
    try:
        forked = conversations.fork_conversation(
            window.current_conversation_id, message_id
        )
    except ValueError:
        return None
    new_id = forked.conversation.id
    loader = getattr(window, "load_conversation", None)
    if loader is not None:
        loader(new_id)
        window.refresh_history()
    else:
        window.bind_conversation(new_id)
    update = ConversationUpdate(
        conversation_id=new_id,
        metadata_changed=True,
        full_reload=True,
    )
    window.conversation_changed.emit(update)
    return update
