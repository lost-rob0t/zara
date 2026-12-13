package ai.zara.app.chatimport

import java.io.InputStream
import java.security.MessageDigest

/** Opens the SAF archive stream fresh for each transfer attempt. */
fun interface ChatImportArchiveSource {
    fun open(): InputStream
}

/**
 * Stop-and-wait wire sink (window = 1): the transfer awaits the ack of
 * chunk N (by returning from sendChunk) before reading chunk N+1. This is
 * the flow-control contract that keeps the client's memory ceiling at one
 * chunk regardless of archive size.
 */
fun interface ChatImportChunkSink {
    fun sendChunk(seq: Long, chunk: ByteArray)
}

/** Chunk-size negotiation against the daemon's hello.ok payload-frame limit. */
object ChatImportChunking {
    const val PREFERRED_CHUNK_SIZE = 512 * 1024
    const val MAX_CHUNK_SIZE = 1024 * 1024
    const val MIN_CHUNK_SIZE = 16 * 1024

    fun negotiate(maxPayloadFrameBytes: Int): Int {
        require(maxPayloadFrameBytes > 0) { "payload frame limit must be positive" }
        val byServer = minOf(maxPayloadFrameBytes, MAX_CHUNK_SIZE)
        return maxOf(MIN_CHUNK_SIZE, minOf(PREFERRED_CHUNK_SIZE, byServer))
    }
}

/** Outcome of one archive transfer. */
class ChatImportTransferResult(
    val transferredBytes: Long,
    val sha256: ByteArray,
    val cancelled: Boolean,
)

/**
 * Streams a SAF archive through the content resolver into the wire sink.
 *
 * Invariants (issue #539):
 * - the archive is never fully buffered: exactly one chunk is held in memory;
 * - the sha256 digest is computed incrementally while reading;
 * - cancellation is observed between chunk reads and before every send;
 * - the resolver stream is closed on success, cancellation, and failure;
 * - the sink is strictly stop-and-wait.
 */
object SafArchiveStream {
    fun transfer(
        source: ChatImportArchiveSource,
        sink: ChatImportChunkSink,
        chunkSize: Int,
        totalBytes: Long?,
        onProgress: (sentBytes: Long) -> Unit,
        cancelled: () -> Boolean,
    ): ChatImportTransferResult {
        require(chunkSize > 0) { "chunk size must be positive" }
        val digest = MessageDigest.getInstance("SHA-256")
        val input = source.open()
        try {
            val chunk = ByteArray(chunkSize)
            var transferred = 0L
            var sequence = 0L
            while (true) {
                if (cancelled()) {
                    return ChatImportTransferResult(
                        transferredBytes = transferred,
                        sha256 = digest.digest(),
                        cancelled = true,
                    )
                }
                val filled = fill(input, chunk)
                if (filled < 0) break
                digest.update(chunk, 0, filled)
                sequence += 1
                sink.sendChunk(sequence, chunk.copyOf(filled))
                transferred += filled
                onProgress(transferred)
            }
            return ChatImportTransferResult(
                transferredBytes = transferred,
                sha256 = digest.digest(),
                cancelled = false,
            )
        } finally {
            input.close()
        }
    }

    /** Reads up to [chunk.size] bytes; returns -1 only at a clean end of stream. */
    private fun fill(input: InputStream, chunk: ByteArray): Int {
        var offset = 0
        while (offset < chunk.size) {
            val read = input.read(chunk, offset, chunk.size - offset)
            if (read < 0) break
            offset += read
        }
        return if (offset == 0) -1 else offset
    }
}
