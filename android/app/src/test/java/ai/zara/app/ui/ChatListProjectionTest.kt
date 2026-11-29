package ai.zara.app.ui

import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.conversations.ConversationStatus
import ai.zara.app.conversations.ConversationTurn
import ai.zara.app.conversations.TurnActivityBlock
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class ChatListProjectionTest {

    private fun record(
        turns: List<ConversationTurn>,
        status: ConversationStatus = when {
            turns.any { it.success == null } -> ConversationStatus.Running
            else -> ConversationStatus.Success
        },
    ) = ConversationRecord(
        id = "conv-1",
        turns = turns,
        status = status,
        createdAtEpochMs = 1,
        updatedAtEpochMs = 2,
    )

    @Test fun `empty conversation projects nothing for the message list`() {
        assertTrue(chatListItems(null).isEmpty())
        assertTrue(chatListItems(record(emptyList())).isEmpty())
    }

    @Test fun `every turn gets a stable key and the running tail gets a typing item`() {
        val turns = listOf(
            ConversationTurn(userText = "one", assistantText = "reply", success = true),
            ConversationTurn(userText = "two"),
        )
        val items = chatListItems(record(turns))

        assertEquals(listOf("turn-0", "turn-1", "typing"), items.map { it.key })
        val typing = items.last() as ChatListItem.Typing
        assertEquals(1, typing.turnIndex)
    }

    @Test fun `completed conversations have no typing item`() {
        val turns = listOf(
            ConversationTurn(userText = "one", assistantText = "reply", success = true),
        )
        val items = chatListItems(record(turns))
        assertEquals(listOf("turn-0"), items.map { it.key })
    }

    @Test fun `activity rides on the turn item`() {
        val activity = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running)),
        )
        val items = chatListItems(
            record(listOf(ConversationTurn(userText = "q", assistantText = "partial", activity = activity))),
        )
        assertEquals(activity, (items.first() as ChatListItem.Turn).turn.activity)
    }
}
