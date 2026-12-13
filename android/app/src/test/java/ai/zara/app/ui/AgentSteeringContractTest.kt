package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for agent steering: messages sent
 * mid-generation queue above the prompt area and start their own turn when
 * the conversation goes idle. Mirrors `t/test_agent_steering.py`.
 */
class AgentSteeringContractTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()

    private val composer = zaraApp.substringAfter("private fun CompactComposer(")
        .substringBefore("private fun UserMessage(")
    private val chatSurface = zaraApp.substringAfter("private fun ChatSurface(")
        .substringBefore("private fun TypingIndicator(")

    @Test fun `queue strip renders directly above the composer`() {
        assertTrue(zaraApp.contains("private fun SteeringQueueStrip("))
        // The strip is invoked in ChatSurface immediately before the composer.
        assertTrue(chatSurface.contains("SteeringQueueStrip("))
        assertTrue(zaraApp.contains("testTag(\"zara.steering.queue\")"))
        assertTrue(zaraApp.contains("testTag(\"zara.steering.chip\")"))
        assertTrue(zaraApp.contains("contentDescription = \"Remove queued message\""))
    }

    @Test fun `typing stays enabled while a reply is generating`() {
        val field = composer.substringAfter("OutlinedTextField(")
            .substringBefore("IconButton(")
        assertTrue(!field.contains("!operationBusy"))
        assertTrue(field.contains("enabled = ready"))
    }

    @Test fun `sending mid-generation enqueues instead of dropping`() {
        assertTrue(composer.contains("testTag(\"zara.steering.enqueue\")"))
        assertTrue(composer.contains("\"Queue message for after this reply\""))
        assertTrue(chatSurface.contains("if (operationBusy) onSteer("))
        assertTrue(chatSurface.contains("onSteer(message, conversation, project)"))
    }

    @Test fun `stop remains available while the queue holds entries`() {
        assertTrue(composer.contains("if (operationBusy) onCancelReply else onSend"))
    }

    @Test fun `mainactivity owns the queue and drains it on turn completion`() {
        assertTrue(mainActivity.contains("val steeringQueue = SteeringQueue()"))
        assertTrue(mainActivity.contains("steeringQueue.enqueue("))
        assertTrue(mainActivity.contains("steeringQueue.remove("))
    }

    @Test fun `queued message resubmits as the next turn over the same session`() {
        val drain = mainActivity.substringAfter("drainSteeringQueue = { conversationId, conversation, project ->")
            .substringBefore("\n            }")
        // A message submitted mid-turn waits in the queue; when the busy turn
        // finishes, the drained entry starts its own turn through the same
        // submitChatText path (same app session, no reconnect in between).
        assertTrue(drain.contains("steeringQueue.drainFirst(conversationId)"))
        assertTrue(drain.contains("submitChatText(next.text, record, project)"))
    }

    @Test fun `steering entries reach the chat surface as compose state`() {
        assertTrue(zaraApp.contains("steeringEntries: List<SteeringQueue.Entry>"))
        assertTrue(zaraApp.contains("onSteer: (String, ConversationRecord, ProjectContext?) -> Unit"))
        assertTrue(zaraApp.contains("onRemoveSteering: (String) -> Unit"))
        assertTrue(zaraApp.contains("steeringEntries = steeringQueueEntries"))
        assertTrue(zaraApp.contains("onSteer = onSteerText"))
        assertTrue(zaraApp.contains("onRemoveSteering = onRemoveSteering"))
    }

    @Test fun `send now renders after remove with the desktop accessible name`() {
        val strip = zaraApp.substringAfter("private fun SteeringQueueStrip(")
            .substringBefore("private fun CompactComposer(")
        assertTrue(strip.contains("onSendNow: (String) -> Unit"))
        assertTrue(strip.contains("testTag(\"zara.steering.send-now\")"))
        assertTrue(
            strip.indexOf("onRemove(entry.id)") < strip.indexOf("onSendNow(entry.id)")
        )
        assertTrue(
            strip.indexOf("contentDescription = \"Remove queued message\"") <
                strip.indexOf("contentDescription = \"Send now queued message ${'$'}{entry.text}\"")
        )
    }

    @Test fun `send now hoists the entry and coordinates with the active turn`() {
        assertTrue(mainActivity.contains("onSendSteeringNow = { entryId ->"))
        assertTrue(mainActivity.contains("steeringQueue.prioritize(conversationId, entryId)"))
        assertTrue(mainActivity.contains("fun cancelActiveTextReply()"))
        assertTrue(mainActivity.contains("onCancelTextReply = { cancelActiveTextReply() }"))
        assertTrue(mainActivity.contains("cancelActiveTextReply()"))
    }
}
