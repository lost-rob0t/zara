"""Shared regenerate/replay path for desktop chat surfaces."""

from __future__ import annotations

from typing import Optional

from ..conversation.models import MessageRole
from ..conversation.service import ConversationUpdate
from zara.runtime.commands import SubmitTurn


def replay_latest_user_turn(
    window,
) -> Optional[tuple[SubmitTurn, ConversationUpdate]]:
    """Replay the latest user turn as a regenerate.

    The existing user row is re-bound instead of inserting a duplicate, and
    the submitted command carries the turn id being replayed so the runtime
    truncates its context back to that point instead of appending a second
    copy. Returns the submitted command and update, or None when the replay
    is a no-op (outstanding request, active turn, or no user message).
    """
    conversations = window.conversations
    conversation_id = window.current_conversation_id
    if conversations.has_pending_request(conversation_id):
        return None
    state = conversations.get_state(conversation_id)
    if state.active_turn_id:
        # Regenerate replays a finished turn; mid-generation input belongs to
        # steering, never to a replay.
        return None
    last_user = state.latest_message(role=MessageRole.USER)
    if last_user is None:
        return None
    command = SubmitTurn(
        text=last_user.content,
        conversation_id=conversation_id,
        regenerate_of_turn=last_user.turn_id,
    )
    _, update = conversations.resubmit_user_message(
        conversation_id,
        last_user.id,
        request_id=command.request_id,
    )
    window.bridge.submit(command)
    window.conversation_changed.emit(update)
    return command, update
