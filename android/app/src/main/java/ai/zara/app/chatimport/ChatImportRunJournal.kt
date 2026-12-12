package ai.zara.app.chatimport

import java.io.File

/**
 * Interruption journal for real ingest runs (issue #539). A run is recorded
 * before its consented import command is sent and cleared on any terminal
 * result, so process death restores a fail-clean report — never a silent
 * half-indexed state.
 */
class ChatImportRunJournal(private val file: File) {
    data class RunInFlight(val uploadId: String, val source: String)

    fun recordRunStarted(uploadId: String, source: String) {
        file.parentFile?.mkdirs()
        file.writeText("$uploadId\n$source")
    }

    fun recordRunFinished() {
        file.delete()
    }

    fun runInFlight(): RunInFlight? {
        if (!file.exists()) return null
        return try {
            val lines = file.readLines()
            if (lines.size != 2) return null
            val uploadId = lines[0].trim()
            val source = lines[1].trim()
            if (uploadId.isEmpty() || uploadId.length > MAX_FIELD || source.length > MAX_FIELD) {
                null
            } else {
                RunInFlight(uploadId, source)
            }
        } catch (_: Exception) {
            null
        }
    }

    private companion object {
        const val MAX_FIELD = 256
    }
}
