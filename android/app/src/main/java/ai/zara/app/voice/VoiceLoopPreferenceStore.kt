package ai.zara.app.voice

import java.io.File

/**
 * Persists the voice loop's hands-free preference so opting out of automatic
 * re-listening survives process recreation. Corruption falls back to the
 * hands-free ON default.
 */
class VoiceLoopPreferenceStore(private val file: File) {

    fun loadHandsFree(): Boolean = runCatching {
        val raw = file.readText().trim()
        require(raw == FORMAT_ON || raw == FORMAT_OFF)
        raw == FORMAT_ON
    }.getOrDefault(DEFAULT_HANDS_FREE)

    fun saveHandsFree(enabled: Boolean) {
        check(file.parentFile?.mkdirs() != false || file.parentFile?.isDirectory == true) {
            "Voice preference directory is unavailable"
        }
        val temporary = File(file.parentFile, "${file.name}.tmp")
        try {
            temporary.writeText(if (enabled) FORMAT_ON else FORMAT_OFF)
            check(temporary.renameTo(file) || run {
                file.delete()
                temporary.renameTo(file)
            }) { "Voice preference could not be saved" }
        } finally {
            temporary.delete()
        }
    }

    companion object {
        const val DEFAULT_HANDS_FREE = true
        private const val FORMAT_ON = "v1:hands-free=on"
        private const val FORMAT_OFF = "v1:hands-free=off"
    }
}
