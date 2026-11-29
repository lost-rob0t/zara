package ai.zara.app.voice

import ai.zara.app.runtime.LocalQueryResult
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceRendererConfigTest {

    @Test fun `compound and bare atom terms both resolve`() {
        assertEquals("orb", VoiceRendererConfig.rendererIdFromTerms(listOf("voice_renderer(orb)")))
        assertEquals("vrm", VoiceRendererConfig.rendererIdFromTerms(listOf("voice_renderer(vrm)")))
        assertEquals("vrm", VoiceRendererConfig.rendererIdFromTerms(listOf("vrm")))
    }

    @Test fun `unknown blank and missing config fall back to the orb`() {
        assertNull(VoiceRendererConfig.rendererIdFromTerms(emptyList()))
        assertNull(VoiceRendererConfig.rendererIdFromTerms(listOf("Voice_VR")))
        assertNull(VoiceRendererConfig.rendererIdFromTerms(listOf("voice_renderer(x y)")))
        assertEquals("orb", VoiceRendererConfig.resolve(emptyList()))
        assertEquals("orb", VoiceRendererConfig.resolve(listOf("true")))
        assertEquals("orb", VoiceRendererConfig.resolve(listOf("zzz")))
        assertEquals("orb", VoiceRendererConfig.resolve(LocalQueryResult("q", listOf("zzz"), 1)))
    }

    @Test fun `config query binds Result through effective slash two`() {
        assertTrue(VoiceRendererConfig.CONFIG_QUERY.contains("effective(voice_renderer, Result)"))
    }
}
