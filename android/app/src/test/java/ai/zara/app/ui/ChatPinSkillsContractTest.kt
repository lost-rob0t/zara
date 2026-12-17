package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Per-chat model pin + skill selection parity (milestone
 * settings_providers_pages, slice 6): Android mirrors the desktop
 * Providers/Skills pages by pinning a provider snapshot onto the open chat,
 * showing provider/model/endpoint/key-source for it, and scoping the chat's
 * skill selection with an inherit-default option.
 */
class ChatPinSkillsContractTest {

    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val codec = File("src/main/java/ai/zara/app/runtime/ZaraTextCodec.kt").readText()
    private val actor = File("src/main/java/ai/zara/app/runtime/ZaraTextClientActor.kt").readText()
    private val controller =
        File("src/main/java/ai/zara/app/runtime/AndroidTextSessionController.kt").readText()
    private val session = File("src/main/java/ai/zara/app/AndroidAppSession.kt").readText()

    @Test fun `actor routes pin and skill commands like approval commands`() {
        assertTrue(actor.contains("fun conversationPin("))
        assertTrue(actor.contains("fun conversationPinFetch("))
        assertTrue(actor.contains("fun conversationSkills("))
        assertTrue(actor.contains("fun skillCatalog("))
        assertTrue(actor.contains("ApprovalReceipt.ConversationPin("))
        assertTrue(actor.contains("ApprovalReceipt.ConversationPinSnapshot("))
        assertTrue(actor.contains("ApprovalReceipt.ConversationSkills("))
        assertTrue(actor.contains("ApprovalReceipt.SkillCatalog("))
    }

    @Test fun `controller and session expose the per-chat pin surface`() {
        assertTrue(controller.contains("fun conversationPin("))
        assertTrue(controller.contains("fun conversationPinFetch("))
        assertTrue(controller.contains("fun conversationSkills("))
        assertTrue(controller.contains("fun skillCatalog(): CompletableFuture<ApprovalReceipt>"))
        assertTrue(session.contains("fun conversationPin("))
        assertTrue(session.contains("fun conversationSkills("))
    }

    @Test fun `mainactivity pins the open chat and refreshes its snapshot`() {
        assertTrue(mainActivity.contains("conversationPinState"))
        assertTrue(mainActivity.contains("skillCatalogState"))
        assertTrue(mainActivity.contains("fun refreshConversationPin("))
        assertTrue(mainActivity.contains("fun refreshSkillCatalog("))
        assertTrue(mainActivity.contains("fun onChatModelPinned(provider: String, model: String?)"))
        assertTrue(mainActivity.contains("fun onChatSkillsSelected(skills: List<String>?)"))
        assertTrue(mainActivity.contains("conversationPinState = previous"))
    }

    @Test fun `chat surface shows pin details and both pickers`() {
        assertTrue(zaraApp.contains("testTag(\"zara.composer.chatModel\")"))
        assertTrue(zaraApp.contains("testTag(\"zara.composer.chatSkills\")"))
        assertTrue(zaraApp.contains("Model for this chat"))
        assertTrue(zaraApp.contains("endpoint"))
        assertTrue(zaraApp.contains("key source"))
        assertTrue(zaraApp.contains("Inherit default skills"))
    }
}
