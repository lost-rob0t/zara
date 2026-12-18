package ai.zara.app.voice

import android.media.AudioAttributes
import android.media.AudioFormat
import android.media.AudioTrack

/** One live AudioTrack instance, isolated from framework details. */
interface VoiceTrackHandle {
    fun play()
    fun writeBlocking(pcm: ByteArray, offset: Int, length: Int): Int
    fun stopAndRelease()
}

/** Creates speaker tracks. Implementations own every framework interaction. */
interface VoiceTrackFactory {
    fun minimumBufferBytes(sampleRate: Int): Int
    fun create(sampleRate: Int, bufferSizeBytes: Int): VoiceTrackHandle
}

class AndroidPcmOutput(
    private val trackFactory: VoiceTrackFactory = AndroidAudioTrackFactory(),
) : PcmOutput {
    private var track: VoiceTrackHandle? = null
    private var playing = false

    @Synchronized
    override fun start(sampleRate: Int, channels: Int) {
        check(track == null) { "Android voice output is already active" }
        require(sampleRate > 0) { "sample rate must be positive" }
        require(channels == 1) { "canonical Android Zara output must be mono" }

        val minimumBuffer = trackFactory.minimumBufferBytes(sampleRate)
        val created = trackFactory.create(
            sampleRate,
            underrunBufferBytes(sampleRate, minimumBuffer),
        )
        track = created
        playing = false
    }

    override fun write(pcm: ByteArray) {
        require(pcm.isNotEmpty() && pcm.size % 2 == 0) {
            "PCM output must contain whole s16le samples"
        }
        val active = synchronized(this) {
            val current = track ?: throw IllegalStateException("Android voice output is not active")
            if (!playing) {
                current.play()
                playing = true
            }
            current
        }
        var offset = 0
        while (offset < pcm.size) {
            val written = active.writeBlocking(pcm, offset, pcm.size - offset)
            check(written > 0) { "Android speaker write failed: $written" }
            offset += written
        }
    }

    override fun stop() {
        val active = synchronized(this) {
            val current = track ?: throw IllegalStateException("Android voice output is not active")
            track = null
            current
        }
        active.stopAndRelease()
    }

    override fun close() {
        val active = synchronized(this) {
            val current = track ?: return
            track = null
            current
        }
        active.stopAndRelease()
    }

    private companion object {
        /** 500 ms of mono s16le PCM: sampleRate * 0.5 s * 2 bytes = sampleRate bytes. */
        fun underrunBufferBytes(sampleRate: Int, minimumBuffer: Int): Int =
            maxOf(minimumBuffer, sampleRate)
    }
}

private class AndroidAudioTrackFactory : VoiceTrackFactory {
    override fun minimumBufferBytes(sampleRate: Int): Int {
        val minimum = AudioTrack.getMinBufferSize(
            sampleRate,
            AudioFormat.CHANNEL_OUT_MONO,
            AudioFormat.ENCODING_PCM_16BIT,
        )
        check(minimum > 0) { "Android speaker does not support negotiated Zara PCM" }
        return minimum
    }

    override fun create(sampleRate: Int, bufferSizeBytes: Int): VoiceTrackHandle {
        val created = AudioTrack.Builder()
            .setAudioAttributes(
                AudioAttributes.Builder()
                    .setUsage(AudioAttributes.USAGE_ASSISTANT)
                    .setContentType(AudioAttributes.CONTENT_TYPE_SPEECH)
                    .build()
            )
            .setAudioFormat(
                AudioFormat.Builder()
                    .setEncoding(AudioFormat.ENCODING_PCM_16BIT)
                    .setSampleRate(sampleRate)
                    .setChannelMask(AudioFormat.CHANNEL_OUT_MONO)
                    .build()
            )
            .setTransferMode(AudioTrack.MODE_STREAM)
            .setBufferSizeInBytes(bufferSizeBytes)
            .build()
        check(created.state == AudioTrack.STATE_INITIALIZED) {
            created.release()
            "Android speaker failed to initialize"
        }
        return AndroidAudioTrack(created)
    }
}

private class AndroidAudioTrack(private val track: AudioTrack) : VoiceTrackHandle {
    override fun play() {
        try {
            track.play()
        } catch (error: Throwable) {
            track.release()
            throw error
        }
        check(track.playState == AudioTrack.PLAYSTATE_PLAYING) {
            track.release()
            "Android speaker failed to start"
        }
    }

    override fun writeBlocking(pcm: ByteArray, offset: Int, length: Int): Int =
        track.write(pcm, offset, length, AudioTrack.WRITE_BLOCKING)

    override fun stopAndRelease() {
        try {
            if (track.playState == AudioTrack.PLAYSTATE_PLAYING) track.stop()
            track.flush()
        } finally {
            track.release()
        }
    }
}
