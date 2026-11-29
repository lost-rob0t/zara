package ai.zara.app.assistant

import ai.zara.ui.voice.OrbState
import java.io.File
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceOrbOverlayContractTest {

    @Test fun `overlay orb renders every loop state with distinct palettes`() {
        val palettes = OrbState.entries.map { VoiceOrbPalette.of(it, reducedGlow = false) }
        val pairs = palettes.map { it.ring to it.core }
        assertEquals(OrbState.entries.size, pairs.toSet().size)
        val transcribing = VoiceOrbPalette.of(OrbState.Transcribing, reducedGlow = false)
        assertEquals(
            "transcribing leans violet, not the listening cyan",
            0xFFB56DFF.toInt(),
            transcribing.core,
        )
    }

    @Test fun `reduced glow keeps hierarchy without bloom`() {
        val loud = VoiceOrbPalette.of(OrbState.Speaking, reducedGlow = false)
        val calm = VoiceOrbPalette.of(OrbState.Speaking, reducedGlow = true)
        assertEquals(0f, calm.glowAlpha)
        assertTrue(loud.glowAlpha > 0f)
        assertEquals(loud.ring, calm.ring)
    }

    @Test fun `assistant session renders the orb instead of a text button`() {
        val session = File("src/main/java/ai/zara/app/assistant/ZaraVoiceInteractionSession.kt").readText()
        assertTrue(session.contains("VoiceOrbView(context)"))
        assertTrue(session.contains("\"Hold to talk to Zara\""))
        assertTrue(session.contains("ai.zara.ui.voice.OrbState.Listening"))
        assertTrue(!session.contains("Button(context)"))
    }

    @Test fun `overlay orb drives state from the loop vocabulary`() {
        val session = File("src/main/java/ai/zara/app/assistant/ZaraVoiceInteractionSession.kt").readText()
        assertTrue(session.contains("VoiceLoopEvents.fromLocalStatus(message)"))
        assertTrue(session.contains("OrbState.valueOf(voiceLoop.state.name)"))
    }
}
