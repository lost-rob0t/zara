package ai.zara.app.chatimport

import ai.zara.app.runtime.ImportReply
import java.io.ByteArrayInputStream
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Assert.fail
import org.junit.Test

/**
 * Sequencing contract for the SAF upload (issue #539): begin, stop-and-wait
 * chunks, digest commit; cancellation abandons the transfer with an explicit
 * wire cancel; failures abort without committing.
 */
class ChatImportUploaderTest {

    private class FakeTransport : ChatImportTransport {
        val calls = mutableListOf<String>()
        var acceptedChunkSize: Int = ChatImportChunking.PREFERRED_CHUNK_SIZE
        var failChunkSeq: Long? = null
        var committedFlag: Boolean = true
        private var sentBytes = 0L

        override fun begin(uploadId: String, archiveName: String, sizeBytes: Long): ImportReply.UploadAccepted {
            calls += "begin($uploadId,$sizeBytes)"
            return ImportReply.UploadAccepted("a1", "r", "s", uploadId, acceptedChunkSize)
        }

        override fun sendChunk(uploadId: String, seq: Long, chunk: ByteArray): ImportReply.ChunkAccepted {
            if (failChunkSeq != null && seq == failChunkSeq) throw java.io.IOException("wire refused chunk $seq")
            sentBytes += chunk.size
            calls += "chunk($seq,${chunk.size})"
            return ImportReply.ChunkAccepted("a", "r", "s", uploadId, seq, chunk.size.toLong())
        }

        override fun commit(uploadId: String, sha256: String): ImportReply.UploadCommitted {
            calls += "commit($sha256)"
            return ImportReply.UploadCommitted("a", "r", "s", uploadId, sentBytes, committedFlag)
        }

        override fun cancelUpload(uploadId: String) {
            calls += "cancel"
        }
    }

    private fun source(data: ByteArray) = ChatImportArchiveSource { ByteArrayInputStream(data) }

    @Test fun `upload sequences begin chunks and commit in order`() {
        val data = ByteArray(3072) { index -> index.toByte() }
        val transport = FakeTransport()
        val uploader = ChatImportUploader(transport)
        val progress = mutableListOf<Long>()

        val outcome = uploader.upload(
            uploadId = "upload-1",
            archiveName = "threads.zip",
            totalBytes = data.size.toLong(),
            chunkSize = 1024,
            source = source(data),
            onProgress = { progress += it },
            cancelled = { false },
        )

        assertEquals(listOf("begin(upload-1,3072)", "chunk(1,1024)", "chunk(2,1024)", "chunk(3,1024)"), transport.calls.dropLast(1))
        assertEquals(true, transport.calls.last().startsWith("commit("))
        assertEquals(3, progress.size)
        assertEquals(3072L, progress.last())
        assertEquals(false, outcome.transfer.cancelled)
        assertEquals(true, outcome.committed != null)
        assertEquals(3072L, outcome.committed!!.receivedBytes)
    }

    @Test fun `commit reports the streaming digest the daemon must verify`() {
        val data = ByteArray(10)
        val transport = FakeTransport()
        val outcome = ChatImportUploader(transport).upload(
            uploadId = "upload-1",
            archiveName = "threads.zip",
            totalBytes = data.size.toLong(),
            chunkSize = 1024,
            source = source(data),
            onProgress = { },
            cancelled = { false },
        )
        val expectedDigest = java.security.MessageDigest.getInstance("SHA-256").digest(data)
            .joinToString("") { "%02x".format(it) }
        assertEquals("commit($expectedDigest)", transport.calls.last())
        assertEquals(true, outcome.committed!!.sha256Verified)
    }

    @Test fun `cancel mid-stream abandons the transfer with a wire cancel`() {
        val data = ByteArray(10 * 1024)
        val transport = FakeTransport()
        val uploader = ChatImportUploader(transport)

        val outcome = uploader.upload(
            uploadId = "upload-1",
            archiveName = "threads.zip",
            totalBytes = data.size.toLong(),
            chunkSize = 1024,
            source = source(data),
            onProgress = { },
            cancelled = { transport.calls.count { it.startsWith("chunk(") } >= 2 },
        )

        assertEquals(true, outcome.transfer.cancelled)
        assertEquals(null, outcome.committed)
        assertEquals("cancel", transport.calls.last())
        assertEquals(2, transport.calls.count { it.startsWith("chunk(") })
    }

    @Test fun `chunk failure aborts without committing`() {
        val data = ByteArray(4 * 1024)
        val transport = FakeTransport().apply { failChunkSeq = 2 }
        try {
            ChatImportUploader(transport).upload(
                uploadId = "upload-1",
                archiveName = "threads.zip",
                totalBytes = data.size.toLong(),
                chunkSize = 1024,
                source = source(data),
                onProgress = { },
                cancelled = { false },
            )
            fail("expected the chunk failure to propagate")
        } catch (expected: java.io.IOException) {
            assertTrue(expected.message!!.contains("wire refused"))
        }
        assertEquals(true, transport.calls.none { it.startsWith("commit(") })
        assertEquals(1, transport.calls.count { it.startsWith("chunk(") })
    }

    @Test fun `committed digest mismatch surfaces as a failed upload`() {
        val data = ByteArray(10)
        val transport = FakeTransport().apply { committedFlag = false }
        val outcome = ChatImportUploader(transport).upload(
            uploadId = "upload-1",
            archiveName = "threads.zip",
            totalBytes = data.size.toLong(),
            chunkSize = 1024,
            source = source(data),
            onProgress = { },
            cancelled = { false },
        )
        assertEquals(false, outcome.committed!!.sha256Verified)
    }

    @Test fun `negotiated chunk size from the accepted reply wins when smaller`() {
        val data = ByteArray(4096)
        val transport = FakeTransport().apply { acceptedChunkSize = 512 }
        val outcome = ChatImportUploader(transport).upload(
            uploadId = "upload-1",
            archiveName = "threads.zip",
            totalBytes = data.size.toLong(),
            chunkSize = ChatImportChunking.PREFERRED_CHUNK_SIZE,
            source = source(data),
            onProgress = { },
            cancelled = { false },
        )
        assertEquals(8, transport.calls.count { it.startsWith("chunk(") })
        assertEquals(4096L, outcome.transfer.transferredBytes)
    }
}
