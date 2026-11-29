package ai.zara.ui

import ai.zara.ui.theme.themeTokens
import ai.zara.ui.voice.OrbState
import ai.zara.ui.voice.VoiceOrbTheme
import ai.zara.ui.voice.clampAmplitude
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceOrbContractTest {

    private val tokens = themeTokens(
        ai.zara.ui.theme.ZaraTheme.Outrun,
        systemDark = true,
        reducedGlow = false,
    )

    @Test fun `every loop state has its own orb color pair`() {
        val themes = OrbState.entries.map { VoiceOrbTheme.of(it, tokens, reducedGlow = false) }
        val pairs = themes.map { it.ring to it.core }
        assertEquals(
            "every state needs a visually distinct ring/core pair",
            OrbState.entries.size,
            pairs.toSet().size,
        )
        val transcribing = VoiceOrbTheme.of(OrbState.Transcribing, tokens, reducedGlow = false)
        assertEquals(
            "transcribing shifts toward the violet family, away from the listening cyan",
            tokens.focus,
            transcribing.core,
        )
    }

    @Test fun `every state announces itself to accessibility`() {
        val descriptions = OrbState.entries.map { VoiceOrbTheme.of(it, tokens, reducedGlow = false).description }
        assertEquals(OrbState.entries.size, descriptions.toSet().size)
        descriptions.forEach { assertTrue(it.isNotBlank()) }
    }

    @Test fun `reduced glow removes bloom without changing hierarchy`() {
        val loud = VoiceOrbTheme.of(OrbState.Speaking, tokens, reducedGlow = false)
        val calm = VoiceOrbTheme.of(OrbState.Speaking, tokens, reducedGlow = true)
        assertEquals(0f, calm.glowAlpha)
        assertTrue(loud.glowAlpha > 0f)
        assertEquals(loud.ring, calm.ring)
        assertEquals(loud.core, calm.core)
    }

    @Test fun `listening pulses faster than idle and speaking fastest`() {
        val idle = VoiceOrbTheme.of(OrbState.Idle, tokens, reducedGlow = false)
        val listening = VoiceOrbTheme.of(OrbState.Listening, tokens, reducedGlow = false)
        val speaking = VoiceOrbTheme.of(OrbState.Speaking, tokens, reducedGlow = false)
        assertTrue(listening.pulseMillis < idle.pulseMillis)
        assertTrue(speaking.pulseMillis < listening.pulseMillis)
    }

    @Test fun `amplitude is clamped to the unit range`() {
        assertEquals(0f, clampAmplitude(-3f))
        assertEquals(1f, clampAmplitude(5f))
        assertEquals(0.5f, clampAmplitude(0.5f))
    }
}
