"""Shared conversation state and durable storage for Zara Desktop."""

from typing import Optional

from zara.database import DatabaseManager
from zara.server import PrincipalContext

from .migrations import repair_conversation_schema
from .models import (
    ApprovalRequest,
    ConversationRecord,
    ConversationState,
    MessageRecord,
    MessageRole,
    MessageStatus,
    SteeringEntry,
)
from .store import ConversationStore as _ConversationStore
from .symbolic_projection import SymbolicConversationProjection


class ConversationStore(_ConversationStore):
    """Conversation store with compatibility repair over the canonical store."""

    def __init__(
        self,
        db: Optional[DatabaseManager] = None,
        *,
        principal: Optional[PrincipalContext] = None,
    ) -> None:
        repair_conversation_schema(db)
        super().__init__(db, principal=principal)


from .service import ConversationService, ConversationUpdate  # noqa: E402

__all__ = [
    "ApprovalRequest",
    "ConversationRecord",
    "ConversationService",
    "ConversationState",
    "ConversationStore",
    "ConversationUpdate",
    "MessageRecord",
    "MessageRole",
    "MessageStatus",
    "SteeringEntry",
    "SymbolicConversationProjection",
]
