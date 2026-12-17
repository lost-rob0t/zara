package ai.zara.app.voice

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * #674: Zara TTS playback must never request audio focus. Any audio focus
 * request (AUDIOFOCUS_GAIN_TRANSIENT_MAY_DUCK above all) instructs the system
 * to attenuate every other app's audio for as long as the agent turn's audio
 * region is held, so the user's music ducks for the whole agent turn. Zara
 * speaks over other audio exactly like the desktop does: no focus, no ducking.
 */
class TtsAudioFocusContractTest {
    @Test
    fun `voice package never references audio focus`() {
        val offenders = File("src/main/java/ai/zara/app/voice")
            .walkTopDown()
            .filter { it.isFile && it.extension == "kt" }
            .filter { it.readText().contains(FOCUS_REFERENCE) }
            .map { it.name }
            .toList()

        assertTrue("audio focus references found in $offenders", offenders.isEmpty())
    }

    @Test
    fun `app session never wires audio focus into playback`() {
        val session = File("src/main/java/ai/zara/app/AndroidAppSession.kt").readText()

        assertTrue("playback wiring must stay present", session.contains("VoicePlaybackController("))
        assertTrue("app session must not reference audio focus", !session.contains(FOCUS_REFERENCE))
    }

    private companion object {
        val FOCUS_REFERENCE = Regex("AudioFocus|AUDIOFOCUS_|requestAudioFocus")
    }
}
