package ai.zara.app.voice

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceRendererRegistryTest {

    @Test fun `orb is the default presenter and unknown ids fall back safely`() {
        assertEquals("orb", VoiceRendererRegistry.DEFAULT_RENDERER)
        assertTrue(VoiceRendererRegistry.available.contains("orb"))

        listOf(null, "", "  ", "does-not-exist", "VRM").forEach { id ->
            val renderer = VoiceRendererRegistry.resolve(id)
            assertTrue(renderer === VoiceRendererRegistry.resolve("orb"))
        }
    }

    @Test fun `alternate renderers register and resolve by id`() {
        VoiceRendererRegistry.register("vrm-test") { state, tokens, reducedGlow -> }

        assertTrue(VoiceRendererRegistry.available.contains("vrm-test"))
        assertTrue(VoiceRendererRegistry.resolve("vrm-test") === VoiceRendererRegistry.resolve(" VRM-Test "))
        assertTrue(VoiceRendererRegistry.resolve("vrm-test") !== VoiceRendererRegistry.resolve("orb"))
    }

    @Test fun `registration rejects blank and duplicate ids`() {
        assertThrows(IllegalArgumentException::class.java) {
            VoiceRendererRegistry.register("  ", VoiceRendererRegistry.resolve("orb"))
        }
        assertThrows(IllegalArgumentException::class.java) {
            VoiceRendererRegistry.register("orb", VoiceRendererRegistry.resolve("orb"))
        }
    }
}
