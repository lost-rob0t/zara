package ai.zara.app.voice

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertThrows
import org.junit.Test

/**
 * #674: the Android speaker contract must be underrun-resistant. The daemon
 * streams per-phrase PCM blobs over ZARA/1 with possible stalls at phrase
 * synthesis boundaries, so the AudioTrack needs a >=500 ms jitter margin and
 * must not start playing on an empty buffer (the old contract sized 200 ms and
 * called play() inside start() before any PCM existed — audible crackle).
 */
class AndroidPcmOutputTest {
    @Test
    fun `speaker buffer holds at least half a second of mono s16le pcm`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)

        // 500 ms of mono 16-bit PCM = 24000 samples/s * 0.5 s * 2 bytes = 24000 bytes.
        assertEquals(24_000, factory.created!!.bufferSizeBytes)
    }

    @Test
    fun `speaker buffer never drops below the framework minimum`() {
        val factory = RecordingTrackFactory(minimumBufferBytes = 48_000)
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)

        assertEquals(48_000, factory.created!!.bufferSizeBytes)
    }

    @Test
    fun `speaker stays silent until the first pcm chunk is queued`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        assertEquals("playback started on an empty buffer", 0, factory.created!!.plays)

        output.write(byteArrayOf(1, 0, 2, 0))
        assertEquals(1, factory.created!!.plays)
        assertEquals(4, factory.created!!.bytesWritten)
    }

    @Test
    fun `speaker keeps playing across later chunks without replaying`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        output.write(byteArrayOf(1, 0, 2, 0))
        output.write(byteArrayOf(3, 0, 4, 0, 5, 0))

        assertEquals(1, factory.created!!.plays)
        assertEquals(10, factory.created!!.bytesWritten)
    }

    @Test
    fun `speaker loops on partial blocking writes until the chunk is fully queued`() {
        val factory = RecordingTrackFactory(writeBudget = 3)
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        output.write(byteArrayOf(1, 0, 2, 0, 3, 0, 4, 0))

        assertEquals(8, factory.created!!.bytesWritten)
        assertEquals(listOf(3, 3, 2), factory.created!!.writeSizes)
    }

    @Test
    fun `stop before playback still releases the track`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        output.stop()

        assertEquals(0, factory.created!!.plays)
        assertEquals(1, factory.created!!.releases)
        assertThrows(IllegalStateException::class.java) { output.write(byteArrayOf(1, 0)) }
    }

    @Test
    fun `close releases the track once and tolerates double close`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        output.close()
        output.close()

        assertEquals(1, factory.created!!.releases)
    }

    @Test
    fun `write and stop without start fail loud`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        assertThrows(IllegalStateException::class.java) { output.write(byteArrayOf(1, 0)) }
        assertThrows(IllegalStateException::class.java) { output.stop() }
        assertNull(factory.created)
    }

    @Test
    fun `double start fails loud`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        output.start(24_000, 1)
        assertThrows(IllegalStateException::class.java) { output.start(16_000, 1) }
    }

    @Test
    fun `invalid sample rate or channel count fails loud without creating a track`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)

        assertThrows(IllegalArgumentException::class.java) { output.start(0, 1) }
        assertThrows(IllegalArgumentException::class.java) { output.start(24_000, 2) }
        assertNull(factory.created)
    }

    @Test
    fun `odd or empty pcm fails loud`() {
        val factory = RecordingTrackFactory()
        val output = AndroidPcmOutput(factory)
        output.start(24_000, 1)

        assertThrows(IllegalArgumentException::class.java) { output.write(ByteArray(0)) }
        assertThrows(IllegalArgumentException::class.java) { output.write(byteArrayOf(1)) }
        assertEquals(0, factory.created!!.bytesWritten)
    }

    @Test
    fun `failed track initialization surfaces loud and leaves the output idle`() {
        val factory = RecordingTrackFactory(initializationFails = true)
        val output = AndroidPcmOutput(factory)

        assertThrows(IllegalStateException::class.java) { output.start(24_000, 1) }
        assertThrows(IllegalStateException::class.java) { output.write(byteArrayOf(1, 0)) }
        assertNull(factory.created)
    }

    @Test
    fun `play failure on the first chunk surfaces loud and the output stays releasable`() {
        val factory = RecordingTrackFactory(playFails = true)
        val output = AndroidPcmOutput(factory)
        output.start(24_000, 1)

        assertThrows(IllegalStateException::class.java) { output.write(byteArrayOf(1, 0)) }

        output.stop()
        assertEquals(1, factory.created!!.releases)
    }
}

private class RecordingTrackFactory(
    val minimumBufferBytes: Int = 4_096,
    val writeBudget: Int = Int.MAX_VALUE,
    val initializationFails: Boolean = false,
    val playFails: Boolean = false,
) : VoiceTrackFactory {
    var created: RecordingTrack? = null

    override fun minimumBufferBytes(sampleRate: Int): Int = minimumBufferBytes

    override fun create(sampleRate: Int, bufferSizeBytes: Int): VoiceTrackHandle {
        check(!initializationFails) { "Android speaker failed to initialize" }
        return RecordingTrack(
            bufferSizeBytes = bufferSizeBytes,
            writeBudget = writeBudget,
            playFails = playFails,
            onCreated = { created = it },
        ).also { track -> created = track }
    }
}

private class RecordingTrack(
    val bufferSizeBytes: Int,
    val writeBudget: Int,
    val playFails: Boolean,
    onCreated: (RecordingTrack) -> Unit,
) : VoiceTrackHandle {
    var plays = 0
        private set
    var bytesWritten = 0
        private set
    var releases = 0
        private set
    val writeSizes = mutableListOf<Int>()

    init {
        onCreated(this)
    }

    override fun play() {
        check(!playFails) { "Android speaker failed to start" }
        plays += 1
    }

    override fun writeBlocking(pcm: ByteArray, offset: Int, length: Int): Int {
        val written = minOf(writeBudget, length)
        require(written > 0)
        bytesWritten += written
        writeSizes += written
        return written
    }

    override fun stopAndRelease() {
        releases += 1
    }
}
