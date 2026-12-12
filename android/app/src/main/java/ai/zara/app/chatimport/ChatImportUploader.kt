package ai.zara.app.chatimport

import ai.zara.app.runtime.ImportReply

/**
 * Blocking transport the uploader drives on the dedicated import connection.
 * Each call round-trips exactly one ZARA/1 import command.
 */
interface ChatImportTransport {
    fun begin(uploadId: String, archiveName: String, sizeBytes: Long): ImportReply.UploadAccepted
    fun sendChunk(uploadId: String, seq: Long, chunk: ByteArray): ImportReply.ChunkAccepted
    fun commit(uploadId: String, sha256: String): ImportReply.UploadCommitted
    fun cancelUpload(uploadId: String)
}

/** Outcome of one SAF archive upload: the transfer plus the commit receipt when not cancelled. */
data class ChatImportUploadOutcome(
    val transfer: ChatImportTransferResult,
    val committed: ImportReply.UploadCommitted?,
)

/**
 * Drives the stop-and-wait SAF upload (issue #539): begin, chunks acked one
 * at a time through [SafArchiveStream] (memory ceiling: one chunk), digest
 * commit. Cancellation abandons the transfer with an explicit wire cancel;
 * any chunk failure aborts without committing. The daemon-side
 * sha256_verified flag is surfaced to the caller for fail-clean handling.
 */
class ChatImportUploader(private val transport: ChatImportTransport) {
    fun upload(
        uploadId: String,
        archiveName: String,
        totalBytes: Long?,
        chunkSize: Int,
        source: ChatImportArchiveSource,
        onProgress: (sentBytes: Long) -> Unit,
        cancelled: () -> Boolean,
    ): ChatImportUploadOutcome {
        val accepted = transport.begin(uploadId, archiveName, totalBytes ?: 0L)
        val effectiveChunkSize = minOf(chunkSize, accepted.chunkSize)
        val sink = ChatImportChunkSink { seq, chunk -> transport.sendChunk(uploadId, seq, chunk) }
        val transfer = SafArchiveStream.transfer(
            source = source,
            sink = sink,
            chunkSize = effectiveChunkSize,
            totalBytes = totalBytes,
            onProgress = onProgress,
            cancelled = cancelled,
        )
        if (transfer.cancelled) {
            transport.cancelUpload(uploadId)
            return ChatImportUploadOutcome(transfer, committed = null)
        }
        val committed = transport.commit(uploadId, transfer.sha256.joinToString("") { "%02x".format(it) })
        return ChatImportUploadOutcome(transfer, committed)
    }
}
