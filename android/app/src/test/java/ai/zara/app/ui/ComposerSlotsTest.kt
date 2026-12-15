package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class ComposerSlotsTest {

    private val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()

    @Test fun `composer is icon-first with dedicated dictation voice tool and send slots`() {
        assertTrue(source.contains("testTag(\"zara.composer.dictate\")"))
        assertTrue(source.contains("testTag(\"zara.composer.tool-mode\")"))
        assertTrue(source.contains("testTag(\"zara.composer.voice-mode\")"))
        assertTrue(source.contains("testTag(\"zara.composer.send\")"))
        assertTrue(source.contains("dictating -> \"Stop dictation\""))
        assertTrue(source.contains("\"Dictation unavailable on this device\""))
        assertTrue(source.contains("contentDescription = \"Open voice mode\""))
        assertTrue(source.contains("if (operationBusy) \"Stop reply\" else \"Send message\""))
    }

    @Test fun `composer buttons use the shared icon set instead of text labels`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ")
        assertTrue(composer.contains("MicIcon"))
        assertTrue(composer.contains("MicOffIcon"))
        assertTrue(composer.contains("VoiceModeIcon"))
        assertTrue(composer.contains("CodeIcon"))
        assertTrue(composer.contains("SendIcon"))
        assertTrue(composer.contains("StopIcon"))
        assertTrue(!composer.contains("TextButton"))
    }

    @Test fun `dictation stays visible but disabled with a reason when unavailable`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ")
        assertTrue(composer.contains("onMicToggle ?: {}"))
        assertTrue(composer.contains("enabled = ready && onMicToggle != null && !dictating"))
    }

    @Test fun `composer is one bordered prompt container with the buttons inside it`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun UserMessage(")
        assertTrue(composer.contains("Surface("))
        assertTrue(composer.contains("BorderStroke(1.dp, tokens.border)"))
        assertTrue(!composer.contains("singleLine = true"))
        assertTrue(composer.contains("maxLines = 4"))
    }

    @Test fun `prompt input owns the composer width`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun UserMessage(")
        val field = composer.substringAfter("OutlinedTextField(")
            .substringBefore("IconButton(")
        assertTrue(field.contains("fillMaxWidth()"))
        assertTrue(!field.contains("Modifier.weight(1f)"))
    }

    @Test fun `mainactivity resizes for the ime instead of panning the prompt away`() {
        val manifest = File("src/main/AndroidManifest.xml").readText()
        val activity = manifest.substringAfter("android:name=\".MainActivity\"")
            .substringBefore("</activity>")
        assertTrue(activity.contains("android:windowSoftInputMode=\"adjustResize\""))
    }

    @Test fun `symbolic tool slot is a real contextual control`() {
        val host = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
        assertTrue(host.contains("ConversationExecutionPolicy.PURE_SYMBOLIC"))
        assertTrue(host.contains("onToggleSymbolicMode = {"))
    }

    @Test fun `dictation ui state tracks the controller so the mic cannot disable itself`() {
        val host = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
        assertTrue(host.contains("onActiveChanged = { dictationActive = it }"))
        assertTrue(!host.contains("dictationActive = true"))
        assertTrue(!host.contains("dictationActive = false"))
    }

    @Test fun `context meter rides the composer row with long-press toggle and compact slot`() {
        assertTrue(source.contains("testTag(\"zara.composer.context-meter\")"))
        assertTrue(source.contains("testTag(\"zara.composer.compact\")"))
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ContextMeterChip(")
        assertTrue(composer.contains("ContextMeterChip("))
        assertTrue(composer.contains("onLongClick = onToggleContextAutoCompact"))
        assertTrue(composer.contains("contextUsage?.compactionSupported == true"))
        val chip = source.substringAfter("private fun ContextMeterChip(")
            .substringBefore("private fun PermissionChip(")
        assertTrue(chip.contains("detectTapGestures("))
        assertTrue(chip.contains("auto-compaction on at"))
        assertTrue(chip.contains("auto-compaction off, long-press to turn on"))
        assertTrue(chip.contains("\"Projection runtime: context usage not tracked, compaction unavailable\""))
    }

    @Test fun `context meter state comes from the runtime snapshot only`() {
        val host = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
        assertTrue(host.contains("appSession.fetchContextUsage(conversationId)"))
        assertTrue(host.contains("appSession.compactContext(conversationId)"))
        assertTrue(host.contains("appSession.setContextAutoCompact(next)"))
        assertTrue(host.contains("private fun applyContextUsageSnapshot(snapshot: ContextUsageSnapshot)"))
        assertTrue(host.contains("snapshot.activeConversationId != conversationId"))
        assertTrue(host.contains("primeContextUsage(selectedRemoteConversationId())"))
    }

    @Test fun `projection runtimes disable the compact control honestly`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ContextMeterChip(")
        assertTrue(
            composer.contains("\"Context compaction unavailable on this projection runtime\""),
        )
    }
}
