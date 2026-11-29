package ai.zara.app.voice

import ai.zara.app.localai.LocalTtsPhase

/**
 * Pure mapping from existing capture, stream, and TTS signals into voice loop
 * events, so the loop state machine can be driven without new runtime seams.
 */
object VoiceLoopEvents {

    fun fromCapture(active: Boolean): VoiceLoopEvent =
        if (active) VoiceLoopEvent.StartListening else VoiceLoopEvent.StopCapture

    fun fromLocalStatus(status: String?): VoiceLoopEvent? = when {
        status == null -> null
        status.startsWith("Heard: ") -> VoiceLoopEvent.PartialTranscript(status.removePrefix("Heard: "))
        status.startsWith("Listening") -> VoiceLoopEvent.StartListening
        status.startsWith("Transcribing") -> VoiceLoopEvent.StopCapture
        status.startsWith("Thinking") -> VoiceLoopEvent.TurnAccepted
        status.startsWith("Voice cancelled") -> VoiceLoopEvent.Cancel
        status.startsWith("Local voice unavailable") -> VoiceLoopEvent.Error(status)
        status.startsWith("Local voice did not hear") -> VoiceLoopEvent.Error(status)
        else -> null
    }

    fun fromStreamTransition(
        previous: VoiceStreamState?,
        current: VoiceStreamState?,
        failure: String?,
    ): List<VoiceLoopEvent> {
        val events = mutableListOf<VoiceLoopEvent>()
        if (!failure.isNullOrBlank()) events += VoiceLoopEvent.Error(failure)
        if (current == null) return events
        val audioBefore = previous?.audio
        val audioNow = current.audio
        if (audioBefore == null && audioNow != null) events += VoiceLoopEvent.ReplyStarted
        if (audioBefore != null && audioNow == null) events += VoiceLoopEvent.PlaybackFinished
        if (current.transcriptStreamId != null) {
            val text = current.transcriptText.trim()
            if (text.isNotEmpty()) {
                events += if (current.transcriptFinal) {
                    VoiceLoopEvent.FinalTranscript(text)
                } else {
                    VoiceLoopEvent.PartialTranscript(text)
                }
            }
        }
        return events
    }

    fun fromTtsPhase(phase: LocalTtsPhase): VoiceLoopEvent? = when (phase) {
        LocalTtsPhase.SPEAKING -> VoiceLoopEvent.ReplyStarted
        LocalTtsPhase.STOPPED -> VoiceLoopEvent.PlaybackFinished
        LocalTtsPhase.FAILED -> VoiceLoopEvent.Error("tts unavailable")
        LocalTtsPhase.UNAVAILABLE -> VoiceLoopEvent.Error("tts unavailable")
        else -> null
    }
}
