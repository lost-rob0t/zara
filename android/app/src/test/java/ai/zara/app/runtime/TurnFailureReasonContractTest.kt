package ai.zara.app.runtime

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for the turn failure reason (#589):
 * failure bodies `("turn.completed", {"success": false, "reason": ...})`
 * carry the real failure reason to the failed-turn terminal; reason-less
 * failures keep the legacy `{"success": false}` shape and the generic
 * fallback. Mirrors `t/test_desktop_mobile_parity.py`.
 */
class TurnFailureReasonContractTest {

    private val codec = File("src/main/java/ai/zara/app/runtime/ZaraTextCodec.kt").readText()
    private val actor = File("src/main/java/ai/zara/app/runtime/ZaraTextClientActor.kt").readText()
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()

    private val turnCompleted = codec.substringAfter("\"turn.completed\" -> {")
        .substringBefore("\"assistant.response\" -> {")
    private val turnTerminal = actor.substringAfter("is TextServerMessage.TurnCompleted -> {")
        .substringBefore("is TextServerMessage.AssistantResponse -> {")

    @Test fun `codec accepts the extended failure body with an optional reason`() {
        assertTrue(
            turnCompleted.contains(
                "rejectUnknown(body, setOf(\"success\", \"reason\"), \"turn.completed body\")"
            )
        )
        assertTrue(
            turnCompleted.contains("reason = body[\"reason\"]?.let { requireBoundedText(body, \"reason\") }")
        )
    }

    @Test fun `decoded reason reaches the failed turn terminal as error details`() {
        assertTrue(
            turnTerminal.contains(
                "errorDetails = event.reason?.takeIf { !event.success && it.isNotBlank() }?.let(::truncateToErrorDetailsLimit)"
            )
        )
        assertTrue(mainActivity.contains("result.errorDetails ?: appSession.captureChatError("))
    }

    @Test fun `reason is truncated to the persisted error details byte bound`() {
        val helper = actor.substringAfter("private fun truncateToErrorDetailsLimit(")
            .substringBefore("private fun notifyTurnStream(")
        assertTrue(actor.contains("import ai.zara.app.diagnostics.ChatErrorDetails"))
        assertTrue(helper.contains("if (bytes.size <= ChatErrorDetails.MAX_BYTES) return reason"))
        assertTrue(helper.contains("(bytes[limit].toInt() and 0xC0) == 0x80"))
    }

    @Test fun `reason-less failures keep the legacy body shape and generic fallback`() {
        // Optional parse (no wireRequired): a body with only {"success": false} decodes.
        assertTrue(turnCompleted.contains("body[\"reason\"]?.let"))
        // The generic diagnostic fallback stays intact for null error details.
        assertTrue(
            mainActivity.contains(
                "result?.success == false -> result.errorDetails ?: appSession.captureChatError("
            )
        )
    }
}
