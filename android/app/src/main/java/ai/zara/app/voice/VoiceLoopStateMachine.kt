package ai.zara.app.voice

/** Loop states for the voice mode orb: idle, listening, transcribing, thinking, speaking, error. */
enum class VoiceLoopState {
    Idle,
    Listening,
    Transcribing,
    Thinking,
    Speaking,
    Error,
}

sealed interface VoiceLoopEvent {
    data object StartListening : VoiceLoopEvent
    data object StopCapture : VoiceLoopEvent
    data class PartialTranscript(val text: String) : VoiceLoopEvent
    data class FinalTranscript(val text: String) : VoiceLoopEvent
    data object TurnAccepted : VoiceLoopEvent
    data object ReplyStarted : VoiceLoopEvent
    data object PlaybackFinished : VoiceLoopEvent
    data object UserBargeIn : VoiceLoopEvent
    data object Cancel : VoiceLoopEvent
    data class Error(val reason: String) : VoiceLoopEvent
    data class SetHandsFree(val enabled: Boolean) : VoiceLoopEvent
}

/**
 * Pure state machine behind the voice mode orb. It owns the hands-free loop:
 * after a spoken reply it re-arms listening, and barge-in interrupts playback.
 */
class VoiceLoopStateMachine(handsFree: Boolean = true, seededState: VoiceLoopState = VoiceLoopState.Idle) {

    var state: VoiceLoopState = seededState
        private set

    var handsFree: Boolean = handsFree
        private set

    var partialTranscript: String? = null
        private set

    var lastError: String? = null
        private set

    fun on(event: VoiceLoopEvent): VoiceLoopState {
        when (event) {
            is VoiceLoopEvent.SetHandsFree -> handsFree = event.enabled
            is VoiceLoopEvent.PartialTranscript -> partialTranscript = event.text
            VoiceLoopEvent.StartListening -> startListening()
            VoiceLoopEvent.StopCapture -> if (state == VoiceLoopState.Listening) state = VoiceLoopState.Transcribing
            is VoiceLoopEvent.FinalTranscript -> {
                partialTranscript = event.text
                if (state == VoiceLoopState.Listening) state = VoiceLoopState.Transcribing
            }
            VoiceLoopEvent.TurnAccepted -> if (state == VoiceLoopState.Transcribing) state = VoiceLoopState.Thinking
            VoiceLoopEvent.ReplyStarted -> if (state == VoiceLoopState.Thinking || state == VoiceLoopState.Transcribing) {
                state = VoiceLoopState.Speaking
            }
            VoiceLoopEvent.PlaybackFinished -> if (state == VoiceLoopState.Speaking) {
                state = if (handsFree) VoiceLoopState.Listening else VoiceLoopState.Idle
            }
            VoiceLoopEvent.UserBargeIn -> if (state == VoiceLoopState.Speaking) {
                state = if (handsFree) VoiceLoopState.Listening else VoiceLoopState.Idle
            }
            VoiceLoopEvent.Cancel -> {
                partialTranscript = null
                if (state != VoiceLoopState.Idle) state = VoiceLoopState.Idle
            }
            is VoiceLoopEvent.Error -> {
                lastError = event.reason
                state = VoiceLoopState.Error
            }
        }
        return state
    }

    private fun startListening() {
        if (state == VoiceLoopState.Listening) return
        lastError = null
        partialTranscript = null
        state = VoiceLoopState.Listening
    }
}
