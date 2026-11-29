package ai.zara.app.ui

import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.conversations.ConversationStatus
import ai.zara.app.conversations.ConversationTurn

/**
 * Keyed projection of the conversation into list items. The chat surface
 * renders these in a virtualized bottom-anchored list.
 */
sealed interface ChatListItem {
    val key: String

    data class Turn(
        val turnIndex: Int,
        val turn: ConversationTurn,
        val isLastTurn: Boolean,
        val showFailure: Boolean,
    ) : ChatListItem {
        override val key: String = "turn-$turnIndex"
    }

    /** "Assistant is typing" tail for the running turn. */
    data class Typing(val turnIndex: Int) : ChatListItem {
        override val key: String = "typing"
    }
}

fun chatListItems(conversation: ConversationRecord?): List<ChatListItem> {
    if (conversation == null || conversation.turns.isEmpty()) return emptyList()
    val items = mutableListOf<ChatListItem>()
    conversation.turns.forEachIndexed { index, turn ->
        val lastFailed = turn.success == false &&
            index == conversation.turns.lastIndex &&
            conversation.status == ConversationStatus.Failed
        items += ChatListItem.Turn(
            turnIndex = index,
            turn = turn,
            isLastTurn = index == conversation.turns.lastIndex,
            showFailure = lastFailed,
        )
        if (turn.success == null && conversation.status == ConversationStatus.Running) {
            items += ChatListItem.Typing(turnIndex = index)
        }
    }
    return items
}
