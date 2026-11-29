package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceSurfaceContractTest {

    private val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val session = File("src/main/java/ai/zara/app/MainActivity.kt").readText()

    @Test fun `voice surface is an orb first loop screen`() {
        val surface = source.substringAfter("private fun VoiceSurface(")
            .substringBefore("private fun VoiceLoopState.toOrbState")
        assertTrue(surface.contains("VoiceRendererRegistry.resolve(voiceRendererId)"))
        assertTrue(surface.contains("voiceRenderer.Render("))
        assertTrue(surface.contains("testTag(\"zara.voice.orb\")"))
        assertTrue(surface.contains("testTag(\"zara.voice.hands-free\")"))
        assertTrue(surface.contains("loopTranscript?.takeIf { it.isNotBlank() } ?: \"tap the orb and speak\""))
        assertTrue(!surface.contains("Start talking"))
    }

    @Test fun `orb states come from the voice loop state machine`() {
        val surface = source.substringAfter("private fun VoiceSurface(")
            .substringBefore("private fun VoiceLoopState.toOrbState")
        assertTrue(surface.contains("voiceLoopState.toOrbState()"))
        assertTrue(source.contains("private fun VoiceLoopState.toOrbState(): OrbState = OrbState.valueOf(name)"))
    }

    @Test fun `host drives the loop through pure mappers and barge in`() {
        assertTrue(session.contains("VoiceLoopEvents.fromLocalStatus(status)"))
        assertTrue(session.contains("VoiceLoopEvents.fromStreamTransition("))
        assertTrue(session.contains("VoiceLoopEvents.fromTtsPhase("))
        assertTrue(session.contains("VoiceLoopEvent.UserBargeIn"))
        assertTrue(session.contains("appSession.interruptVoicePlayback()"))
    }
}
