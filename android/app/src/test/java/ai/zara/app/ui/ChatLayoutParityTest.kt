package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for the #444/#443/#445 chat layout
 * and UX batch (mirrors `t/test_copilot_layout.py`, `t/test_reply_actions.py`,
 * and the rage log `rage/444-443-445-446-layout-ux.org`):
 *
 * - #444: assistant output is a full-width column with no bubble Surface
 *   wrapper and no inner vertical scroll; user messages keep their bubble;
 *   code blocks may scroll horizontally only.
 * - #443: every code block carries a working clipboard affordance with
 *   contentDescription "Copy code", wired to MainActivity's clipboard
 *   callback.
 * - #445: user turns expose a fork affordance (contentDescription
 *   "Fork conversation") wired to ConversationStore.forkConversation, which
 *   copies the turn prefix into a new record and selects it, leaving the
 *   original untouched.
 */
class ChatLayoutParityTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val orgMarkup = File("src/main/java/ai/zara/app/ui/OrgMarkup.kt").readText()
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val conversationStore =
        File("src/main/java/ai/zara/app/conversations/ConversationStore.kt").readText()

    private val assistantMessage = zaraApp.substringAfter("private fun AssistantMessage(")
        .substringBefore("private fun ActivityBlocks(")

    private val userMessage = zaraApp.substringAfter("private fun UserMessage(")
        .substringBefore("private fun AssistantMessage(")

    private val chatSurface = zaraApp.substringAfter("private fun ChatSurface(")
        .substringBefore("private fun ProjectBreadcrumb(")

    // -- #444: full-width assistant column, bubble only for user messages --

    @Test fun `assistant message is a full-width column without a bubble surface`() {
        assertTrue(assistantMessage.contains("Modifier.fillMaxWidth()"))
        assertFalse(
            "Assistant output must not render inside a bubble Surface (desktop #444 mirror)",
            assistantMessage.contains("Surface("),
        )
    }

    @Test fun `user message keeps its bubble surface`() {
        assertTrue(userMessage.contains("Surface("))
        assertTrue(userMessage.contains("Arrangement.End"))
    }

    @Test fun `message bodies never scroll vertically`() {
        assertFalse(assistantMessage.contains("verticalScroll"))
        assertFalse(userMessage.contains("verticalScroll"))
        val document = orgMarkup.substringAfter("fun OrgDocument(")
            .substringBefore("private fun OrgHeading(")
        assertFalse(document.contains("verticalScroll"))
    }

    @Test fun `code blocks scroll horizontally only`() {
        assertTrue(orgMarkup.contains("horizontalScroll(rememberScrollState())"))
    }

    @Test fun `org renderer wiring from the 441 slice is still present`() {
        assertTrue(assistantMessage.contains("parseOrgDocument(text)"))
        assertTrue(assistantMessage.contains("OrgDocument("))
    }

    // -- #443: working clipboard icon on every code block --

    @Test fun `code blocks carry a copy affordance with content description`() {
        assertTrue(orgMarkup.contains("contentDescription = \"Copy code\""))
        assertTrue(orgMarkup.contains("onCopyCodeSnippet(node.code)"))
    }

    @Test fun `clipboard callback exists on the activity`() {
        assertTrue(mainActivity.contains("private fun copyCodeSnippet(code: String): Boolean"))
        assertTrue(mainActivity.contains("onCopyCodeSnippet = ::copyCodeSnippet"))
        assertTrue(mainActivity.contains("ClipboardManager::class.java"))
    }

    // -- #445: fork affordance branches the conversation on Android too --

    @Test fun `user turns expose a fork affordance`() {
        assertTrue(chatSurface.contains("contentDescription = \"Fork conversation\""))
        assertTrue(chatSurface.contains("onForkTurn"))
    }

    @Test fun `fork rides beside the user bubble on every turn like desktop`() {
        val row = chatSurface.substringAfter("is ChatListItem.Turn ->")
            .substringBefore("is ChatListItem.Activity")
        assertTrue(row.contains("horizontalArrangement = Arrangement.End"))
        assertTrue(row.indexOf("UserMessage(turn.userText)") < row.indexOf("IconButton("))
        val beforeFork = row.substringBefore("IconButton(")
        assertFalse(beforeFork.contains("turn.success"))
    }

    @Test fun `fork affordance is wired from the activity through the app`() {
        assertTrue(zaraApp.contains("onForkConversation"))
        assertTrue(mainActivity.contains("onForkConversation = "))
    }

    @Test fun `conversation store forks the turn prefix and selects the fork`() {
        assertTrue(conversationStore.contains("fun forkConversation(conversationId: String, upToTurnIndex: Int): ConversationState"))
        assertTrue(conversationStore.contains("turns.subList(0, upToTurnIndex + 1)"))
        assertTrue(conversationStore.contains("ConversationStatus.Success"))
        assertTrue(conversationStore.contains("\"Fork: \$"))
    }
}
