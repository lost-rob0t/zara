package ai.zara.app.voice

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceRendererSeamTest {

    @Test fun `voice surface renders through the registry with the orb as fallback`() {
        val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
        assertTrue(source.contains("VoiceRendererRegistry.resolve(voiceRendererId)"))
        assertTrue(source.contains("voiceRenderer.Render("))
        assertTrue(source.contains("onQueryVoiceRenderer()"))
    }

    @Test fun `selection is data driven through the local runtime config`() {
        val host = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
        assertTrue("config query runs against the local runtime", host.contains("VoiceRendererConfig.CONFIG_QUERY"))
        assertTrue("result terms select the renderer", host.contains("VoiceRendererConfig.resolve(result)"))
        assertTrue("default renderer is the orb until config answers", host.contains("voiceRendererId by mutableStateOf(VoiceRendererRegistry.DEFAULT_RENDERER)"))
    }

    @Test fun `vrm extension point is documented without a fake implementation`() {
        val seamDoc = File("../../wiki/android-voice-renderer-seam.org").readText()
        assertTrue(seamDoc.contains("VRM"))
        assertTrue(seamDoc.contains("effective(voice_renderer, Result)"))
        assertTrue(seamDoc.contains("VoiceRendererRegistry.register"))

        val appSources = File("src/main/java/ai/zara/app/voice").walkTopDown()
            .filter { it.isFile }
            .map { it.readText() }
            .joinToString("\n")
        assertTrue(!appSources.contains("class VrmRenderer"))
    }
}
