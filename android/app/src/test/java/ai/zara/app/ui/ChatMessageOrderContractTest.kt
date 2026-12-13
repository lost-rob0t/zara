package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Chat transcript ordering contract: each turn's content is wrapped in an
 * explicit Column so the user bubble always renders above the assistant reply
 * (or failure card) regardless of the LazyColumn's reverseLayout, which
 * otherwise reverses the stacking of direct item children and visually
 * inverts the turn.
 */
class ChatMessageOrderContractTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()

    private val turnBranch = zaraApp.substringAfter("is ChatListItem.Turn -> {")
        .substringBefore("is ChatListItem.Typing -> {")
    private val typingBranch = zaraApp.substringAfter("is ChatListItem.Typing -> {")
        .substringBefore("AssistantPendingMessage")

    @Test fun `chat turn wraps its content in an explicit column`() {
        assertTrue(
            "Chat turn content must be wrapped in an explicit fillMaxWidth Column",
            turnBranch.contains("Column(modifier = Modifier.fillMaxWidth())"),
        )
    }

    @Test fun `user message is emitted before the assistant reply inside the column`() {
        val column = turnBranch.substringAfter("Column(modifier = Modifier.fillMaxWidth())")
        val user = column.indexOf("UserMessage(")
        val assistant = column.indexOf("AssistantMessage(")
        assertTrue("UserMessage missing from the chat turn column", user >= 0)
        assertTrue("AssistantMessage missing from the chat turn column", assistant >= 0)
        assertTrue(
            "UserMessage must be emitted before AssistantMessage inside the chat turn column",
            user < assistant,
        )
    }

    @Test fun `typing item wraps its content in an explicit column`() {
        assertTrue(
            "Chat typing content must be wrapped in an explicit fillMaxWidth Column",
            typingBranch.contains("Column(modifier = Modifier.fillMaxWidth())"),
        )
    }
}
