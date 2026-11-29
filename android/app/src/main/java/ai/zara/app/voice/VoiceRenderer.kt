package ai.zara.app.voice

import ai.zara.ui.theme.ZaraSemanticTokens
import ai.zara.ui.voice.OrbState
import ai.zara.ui.voice.VoiceOrb
import androidx.compose.runtime.Composable

/**
 * One voice-mode renderer: draws the loop surface for the current orb state.
 * The orb is the default presenter; alternate renderers (a VRM avatar model,
 * for example) register under their own id and are selected through Prolog
 * config without touching the voice loop.
 */
fun interface VoiceRenderer {
    @Composable
    fun Render(state: OrbState, tokens: ZaraSemanticTokens, reducedGlow: Boolean)
}

object VoiceRendererRegistry {

    const val DEFAULT_RENDERER: String = "orb"

    private val renderers = LinkedHashMap<String, VoiceRenderer>()

    init {
        register(DEFAULT_RENDERER) { state, tokens, reducedGlow -> VoiceOrb(state, tokens, reducedGlow) }
    }

    val available: Set<String>
        get() = renderers.keys.toSet()

    /**
     * Extension point for alternate voice-mode renderers (VRM avatar, video
     * backdrops, accessibility surfaces). Registration is explicit; unknown
     * ids never crash voice mode — [resolve] falls back to the orb.
     */
    fun register(id: String, renderer: VoiceRenderer) {
        val normalized = id.trim().lowercase()
        require(normalized.isNotEmpty()) { "renderer id is required" }
        require(!renderers.containsKey(normalized)) { "renderer already registered: $normalized" }
        renderers[normalized] = renderer
    }

    fun resolve(id: String?): VoiceRenderer =
        renderers[id?.trim()?.lowercase()] ?: renderers.getValue(DEFAULT_RENDERER)
}
