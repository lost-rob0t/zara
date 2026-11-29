package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class ComposerSlotsTest {

    private val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()

    @Test fun `composer is icon-first with dedicated dictation voice and send slots`() {
        assertTrue(source.contains("testTag(\"zara.composer.dictate\")"))
        assertTrue(source.contains("testTag(\"zara.composer.voice-mode\")"))
        assertTrue(source.contains("testTag(\"zara.composer.send\")"))
        assertTrue(source.contains("if (dictating) \"Stop dictation\" else \"Dictate message\""))
        assertTrue(source.contains("contentDescription = \"Open voice mode\""))
        assertTrue(source.contains("if (operationBusy) \"Stop reply\" else \"Send message\""))
    }

    @Test fun `composer buttons use the shared icon set instead of text labels`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ")
        assertTrue(composer.contains("MicIcon"))
        assertTrue(composer.contains("WaveformIcon"))
        assertTrue(composer.contains("SendIcon"))
        assertTrue(composer.contains("StopIcon"))
        assertTrue(!composer.contains("TextButton"))
    }

    @Test fun `dictation slot stays hidden until a handler exists`() {
        val composer = source.substringAfter("private fun CompactComposer(")
            .substringBefore("private fun ")
        assertTrue(composer.contains("if (onMicToggle != null)"))
    }
}
