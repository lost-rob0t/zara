package ai.zara.app.voice

interface PcmOutput : AutoCloseable {
    fun start(sampleRate: Int, channels: Int)
    fun write(pcm: ByteArray)
    fun stop()
    override fun close()
}

class VoicePlaybackController(
    private val output: PcmOutput,
    sessionId: String,
) : AutoCloseable {
    private var state = VoiceStreamState.connected(sessionId)
    private var outputActive = false
    private var closed = false

    fun state(): VoiceStreamState = state

    fun accept(event: VoiceStreamEvent) {
        check(!closed) { "voice playback is closed" }
        when (event) {
            is VoiceStreamEvent.SpeechStarted, is VoiceStreamEvent.SpeechEnded -> Unit
            is VoiceStreamEvent.AudioStarted -> {
                val next = reduceVoiceStream(state, event)
                if (outputActive) {
                    val stopFailure = runCatching { stopOutput() }.exceptionOrNull()
                    if (stopFailure != null) {
                        state = clearAudioState()
                        throw stopFailure
                    }
                }
                try {
                    output.start(event.sampleRate, event.channels)
                } catch (error: Throwable) {
                    state = clearAudioState()
                    throw error
                }
                outputActive = true
                state = next
            }
            is VoiceStreamEvent.AudioChunk -> {
                val next = reduceVoiceStream(state, event)
                check(outputActive) { "audio output is not active" }
                try {
                    output.write(event.pcm.copyOf())
                } catch (error: Throwable) {
                    val cleanupError = runCatching { stopOutput() }.exceptionOrNull()
                    state = clearAudioState()
                    if (cleanupError != null) error.addSuppressed(cleanupError)
                    throw error
                }
                state = next
            }
            is VoiceStreamEvent.AudioDone -> {
                val next = reduceVoiceStream(state, event)
                val stopFailure = if (outputActive) {
                    runCatching { stopOutput() }.exceptionOrNull()
                } else {
                    null
                }
                state = next
                if (stopFailure != null) throw stopFailure
            }
            is VoiceStreamEvent.Transcript -> {
                state = reduceVoiceStream(state, event)
            }
        }
    }

    fun interrupt(): ActiveAudioOutput? {
        check(!closed) { "voice playback is closed" }
        val interrupted = state.audio ?: return null
        val stopFailure = if (outputActive) {
            runCatching { stopOutput() }.exceptionOrNull()
        } else {
            null
        }
        state = clearAudioState()
        if (stopFailure != null) throw stopFailure
        return interrupted
    }

    override fun close() {
        if (closed) return
        closed = true
        val stopFailure = if (outputActive) {
            runCatching { stopOutput() }.exceptionOrNull()
        } else {
            null
        }
        val closeFailure = runCatching { output.close() }.exceptionOrNull()
        state = clearAudioState()
        if (stopFailure != null) {
            if (closeFailure != null) stopFailure.addSuppressed(closeFailure)
            throw stopFailure
        }
        if (closeFailure != null) throw closeFailure
    }

    private fun stopOutput() {
        try {
            output.stop()
        } finally {
            outputActive = false
        }
    }

    private fun clearAudioState(): VoiceStreamState = state.copy(
        audio = null,
        lastAudioSequence = null,
        lastAudioChunk = null,
    )
}
