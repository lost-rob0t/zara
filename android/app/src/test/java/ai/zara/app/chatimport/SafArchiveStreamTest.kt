package ai.zara.app.chatimport

import java.io.ByteArrayInputStream
import java.io.IOException
import java.io.InputStream
import java.security.MessageDigest
import org.junit.Assert.assertEquals

import org.junit.Assert.assertTrue
import org.junit.Assert.fail
import org.junit.Test

/**
 * Streaming contract for SAF archives (issue #539): a 5.2 GB export is read
 * from the content resolver chunk-by-chunk straight into the wire sink.
 * The whole archive is never buffered, the resolver stream is always closed,
 * cancellation is observed between chunks, and the sink is strictly
 * stop-and-wait (window = 1).
 */
class SafArchiveStreamTest {

    private class RecordingSink(
        private val failOnSeq: Int? = null,
    ) : ChatImportChunkSink {
        val chunks = mutableListOf<ByteArray>()
        val seqs = mutableListOf<Long>()
        var closed = false

        override fun sendChunk(seq: Long, chunk: ByteArray) {
            if (seqs.contains(seq)) fail("stop-and-wait violated: seq $seq sent again before ack")
            if (failOnSeq != null && seq == failOnSeq.toLong()) {
                throw IOException("wire refused chunk $seq")
            }
            chunks += chunk.copyOf()
            seqs += seq
        }
    }

    private class Source(val data: ByteArray, val failAfter: Int = Int.MAX_VALUE) :
        ChatImportArchiveSource {
        var openedCount = 0
        var closedCount = 0

        override fun open(): InputStream {
            openedCount += 1
            return object : InputStream() {
                private val inner = ByteArrayInputStream(data)
                private var reads = 0

                override fun read(): Int = read(ByteArray(1), 0, 1).let { if (it < 0) -1 else it }
                override fun read(buffer: ByteArray, offset: Int, length: Int): Int {
                    reads += 1
                    if (reads > failAfter) throw IOException("resolver vanished mid-stream")
                    return inner.read(buffer, offset, length)
                }

                override fun close() {
                    closedCount += 1
                    inner.close()
                }
            }
        }
    }

    @Test fun `streams exact-size chunks through the sink in order`() {
        val data = ByteArray(ChatImportChunking.PREFERRED_CHUNK_SIZE + 128) { index -> (index % 251).toByte() }
        val source = Source(data)
        val sink = RecordingSink()

        val result = SafArchiveStream.transfer(
            source = source,
            sink = sink,
            chunkSize = ChatImportChunking.PREFERRED_CHUNK_SIZE,
            totalBytes = data.size.toLong(),
            onProgress = { },
            cancelled = { false },
        )

        assertEquals(2, sink.chunks.size)
        assertEquals(ChatImportChunking.PREFERRED_CHUNK_SIZE, sink.chunks[0].size)
        assertEquals(128, sink.chunks[1].size)
        assertEquals(listOf(1L, 2L), sink.seqs)
        assertEquals(data.toList(), sink.chunks.flatMap(ByteArray::toList))
        assertEquals(data.size.toLong(), result.transferredBytes)
        assertEquals(
            MessageDigest.getInstance("SHA-256").digest(data).toList(),
            result.sha256.toList(),
        )
        assertEquals(1, source.closedCount)
    }

    @Test fun `streams one last chunk for an exact multiple`() {
        val data = ByteArray(2048)
        val sink = RecordingSink()
        val result = SafArchiveStream.transfer(
            source = Source(data),
            sink = sink,
            chunkSize = 1024,
            totalBytes = data.size.toLong(),
            onProgress = { },
            cancelled = { false },
        )
        assertEquals(2, sink.chunks.size)
        assertEquals(1024, sink.chunks[0].size)
        assertEquals(1024, sink.chunks[1].size)
        assertEquals(2048L, result.transferredBytes)
    }

    @Test fun `empty archive produces a zero-byte commit digest`() {
        val sink = RecordingSink()
        val result = SafArchiveStream.transfer(
            source = Source(ByteArray(0)),
            sink = sink,
            chunkSize = 512,
            totalBytes = 0,
            onProgress = { },
            cancelled = { false },
        )
        assertEquals(0, sink.chunks.size)
        assertEquals(0L, result.transferredBytes)
        assertEquals(
            MessageDigest.getInstance("SHA-256").digest(ByteArray(0)).toList(),
            result.sha256.toList(),
        )
    }

    @Test fun `cancel stops before the next chunk and still closes the resolver stream`() {
        val data = ByteArray(10 * 1024)
        val sink = RecordingSink()
        val source = Source(data)
        val cancelledAfterChunks = 2

        val result = SafArchiveStream.transfer(
            source = source,
            sink = sink,
            chunkSize = 1024,
            totalBytes = data.size.toLong(),
            onProgress = { },
            cancelled = { sink.chunks.size >= cancelledAfterChunks },
        )

        assertEquals(true, result.cancelled)
        assertEquals(2, sink.chunks.size)
        assertEquals(2048L, result.transferredBytes)
        assertEquals(1, source.closedCount)
    }

    @Test fun `resolver failure mid-stream closes the stream and rethrows`() {
        val source = Source(ByteArray(8 * 1024), failAfter = 1)
        val sink = RecordingSink()
        try {
            SafArchiveStream.transfer(
                source = source,
                sink = sink,
                chunkSize = 1024,
                totalBytes = 8 * 1024L,
                onProgress = { },
                cancelled = { false },
            )
            fail("expected the resolver failure to propagate")
        } catch (expected: IOException) {
            assertEquals(true, expected.message!!.contains("resolver"))
        }
        assertEquals(1, source.closedCount)
        assertTrue(sink.chunks.size <= 2)
    }

    @Test fun `sink failure closes the resolver stream and propagates`() {
        val source = Source(ByteArray(4 * 1024))
        val sink = RecordingSink(failOnSeq = 2)
        try {
            SafArchiveStream.transfer(
                source = source,
                sink = sink,
                chunkSize = 1024,
                totalBytes = 4 * 1024L,
                onProgress = { },
                cancelled = { false },
            )
            fail("expected the sink failure to propagate")
        } catch (expected: IOException) {
            assertTrue(expected.message!!.contains("wire refused"))
        }
        assertEquals(1, source.closedCount)
        assertEquals(1, sink.chunks.size)
    }

    @Test fun `chunk size below the floor is rejected`() {
        try {
            SafArchiveStream.transfer(
                source = Source(ByteArray(16)),
                sink = RecordingSink(),
                chunkSize = 0,
                totalBytes = 16,
                onProgress = { },
                cancelled = { false },
            )
            fail("chunk size must be positive")
        } catch (expected: IllegalArgumentException) {
            assertTrue(expected.message!!.contains("chunk size must be positive"))
        }
    }

    @Test fun `negotiated chunk size respects the server payload frame limit`() {
        assertEquals(
            256 * 1024,
            ChatImportChunking.negotiate(maxPayloadFrameBytes = 256 * 1024),
        )
        assertEquals(
            ChatImportChunking.PREFERRED_CHUNK_SIZE,
            ChatImportChunking.negotiate(maxPayloadFrameBytes = 1024 * 1024),
        )
        assertEquals(
            64 * 1024,
            ChatImportChunking.negotiate(maxPayloadFrameBytes = 64 * 1024),
        )
    }
}
