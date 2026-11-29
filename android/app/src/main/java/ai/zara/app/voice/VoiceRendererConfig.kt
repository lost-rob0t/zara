package ai.zara.app.voice

import ai.zara.app.runtime.LocalQueryResult

/**
 * Selects the active voice-mode renderer through Prolog config:
 *
 * ```prolog
 * config(voice_renderer, orb).
 * effective(Key, Result) :- config(Key, Result), !.
 * ```
 *
 * The surface queries [CONFIG_QUERY]; the first result term is mapped to a
 * registered presenter id. Anything unknown, blank, or from a runtime without
 * the config fact falls back safely to the orb.
 */
object VoiceRendererConfig {

    const val CONFIG_QUERY: String = "?- effective(voice_renderer, Result)."

    private val atom = Regex("[a-z][a-z0-9_]*")
    private val compound = Regex("voice_renderer\\(([a-z][a-z0-9_]*)\\)")

    fun rendererIdFromTerms(terms: List<String>): String? {
        val term = terms.firstOrNull()?.trim() ?: return null
        return compound.matchEntire(term)?.groupValues?.get(1)
            ?: term.takeIf { atom.matchEntire(it) != null }
    }

    fun resolve(terms: List<String>): String {
        val id = rendererIdFromTerms(terms) ?: return VoiceRendererRegistry.DEFAULT_RENDERER
        return if (id in VoiceRendererRegistry.available) id else VoiceRendererRegistry.DEFAULT_RENDERER
    }

    fun resolve(result: LocalQueryResult?): String = resolve(result?.terms.orEmpty())
}
