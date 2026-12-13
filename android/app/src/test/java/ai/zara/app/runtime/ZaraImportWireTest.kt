package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Wire contract tests for the chunked import transport (issue #539). The
 * daemon side of these message types is reported to the orchestrator for
 * coordinated delivery (zara/protocol.py + zara/protocol_runtime.py are
 * outside this slice's file ownership); these tests pin the android codec
 * half of that contract.
 */
class ZaraImportWireTest {

    private fun server(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())

    @Test fun `upload begin carries the archive name and size`() {
        val frames = ZaraImportWire.encodeUploadBegin(
            requestId = "req-1",
            sessionId = "session-1",
            uploadId = "upload-1",
            archiveName = "threads.zip",
            sizeBytes = 5_497_558_138L,
            timestampNs = 1L,
        )
        val envelope = frames[1].decodeToString()
        assertEquals(2, frames.size)
        assertTrue(envelope.contains("\"type\":\"import.upload.begin\""))
        assertTrue(envelope.contains("\"upload_id\":\"upload-1\""))
        assertTrue(envelope.contains("\"name\":\"threads.zip\""))
        assertTrue(envelope.contains("\"size_bytes\":5497558138"))
        assertTrue(envelope.contains("\"session_id\":\"session-1\""))
        assertTrue(envelope.contains("\"payload_count\":0"))
    }

    @Test fun `upload chunk carries a payload frame with stream correlation`() {
        val chunk = ByteArray(64) { index -> index.toByte() }
        val frames = ZaraImportWire.encodeUploadChunk(
            requestId = "req-2",
            sessionId = "session-1",
            uploadId = "upload-1",
            seq = 7L,
            chunk = chunk,
            timestampNs = 2L,
        )
        assertEquals(3, frames.size)
        val envelope = frames[1].decodeToString()
        assertTrue(envelope.contains("\"type\":\"import.upload.chunk\""))
        assertTrue(envelope.contains("\"stream_id\":\"upload-1\""))
        assertTrue(envelope.contains("\"seq\":7"))
        assertTrue(envelope.contains("\"payload_count\":1"))
        assertTrue(envelope.contains("\"content_type\":\"application/octet-stream\""))
        assertTrue(frames[2].contentEquals(chunk))
    }

    @Test fun `upload commit carries the streaming digest`() {
        val frames = ZaraImportWire.encodeUploadCommit(
            requestId = "req-3",
            sessionId = "session-1",
            uploadId = "upload-1",
            sha256 = "a".repeat(64),
            timestampNs = 3L,
        )
        val envelope = frames[1].decodeToString()
        assertTrue(envelope.contains("\"type\":\"import.upload.commit\""))
        assertTrue(envelope.contains("\"sha256\":\"" + "a".repeat(64) + "\""))
    }

    @Test fun `upload cancel carries only the upload id`() {
        val frames = ZaraImportWire.encodeUploadCancel(
            requestId = "req-4",
            sessionId = "session-1",
            uploadId = "upload-1",
            timestampNs = 4L,
        )
        val envelope = frames[1].decodeToString()
        assertTrue(envelope.contains("\"type\":\"import.upload.cancel\""))
        assertTrue(envelope.contains("\"upload_id\":\"upload-1\""))
    }

    @Test fun `run carries both consent flags and the exclusion list`() {
        val frames = ZaraImportWire.encodeRun(
            requestId = "req-5",
            sessionId = "session-1",
            uploadId = "upload-1",
            provider = "auto",
            dryRun = false,
            consent = true,
            excludeConversationIds = listOf("id-1", "id-3"),
            timestampNs = 5L,
        )
        val envelope = frames[1].decodeToString()
        assertTrue(envelope.contains("\"type\":\"import.run\""))
        assertTrue(envelope.contains("\"upload_id\":\"upload-1\""))
        assertTrue(envelope.contains("\"provider\":\"auto\""))
        assertTrue(envelope.contains("\"dry_run\":false"))
        assertTrue(envelope.contains("\"consent\":true"))
        assertTrue(envelope.contains("\"exclude_conversation_ids\":[\"id-1\",\"id-3\"]"))
    }

    @Test fun `forget carries its own consent flag and optional channel`() {
        val frames = ZaraImportWire.encodeForget(
            requestId = "req-6",
            sessionId = "session-1",
            source = "chatgpt",
            channelId = null,
            consent = false,
            timestampNs = 6L,
        )
        val envelope = frames[1].decodeToString()
        assertTrue(envelope.contains("\"type\":\"import.forget\""))
        assertTrue(envelope.contains("\"source\":\"chatgpt\""))
        assertTrue(envelope.contains("\"consent\":false"))
        assertEquals(true, !envelope.contains("channel_id"))

        val scoped = ZaraImportWire.encodeForget(
            requestId = "req-7",
            sessionId = "session-1",
            source = "discord",
            channelId = "chan-9",
            consent = true,
            timestampNs = 7L,
        )
        assertTrue(scoped[1].decodeToString().contains("\"channel_id\":\"chan-9\""))
    }

    @Test fun `accepted reply decodes with the negotiated chunk size`() {
        val reply = ZaraImportWire.decodeReply(
            server(
                "{\"body\":{\"chunk_size\":524288,\"upload_id\":\"upload-1\"},\"id\":\"ack-1\",\"payload_count\":0," +
                    "\"reply_to\":\"req-1\",\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"import.upload.accepted\"}",
            ),
        ) as ImportReply.UploadAccepted
        assertEquals("upload-1", reply.uploadId)
        assertEquals(524288, reply.chunkSize)
        assertEquals("session-1", reply.sessionId)
    }

    @Test fun `chunk accepted reply decodes seq and received bytes`() {
        val reply = ZaraImportWire.decodeReply(
            server(
                "{\"body\":{\"received_bytes\":1048576,\"seq\":2,\"upload_id\":\"upload-1\"},\"id\":\"ack-2\",\"payload_count\":0," +
                    "\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":3,\"type\":\"import.upload.chunk.accepted\"}",
            ),
        ) as ImportReply.ChunkAccepted
        assertEquals(2L, reply.seq)
        assertEquals(1_048_576L, reply.receivedBytes)
    }

    @Test fun `committed reply decodes the digest verification`() {
        val reply = ZaraImportWire.decodeReply(
            server(
                "{\"body\":{\"received_bytes\":5497558138,\"sha256_verified\":true,\"upload_id\":\"upload-1\"},\"id\":\"ack-3\",\"payload_count\":0," +
                    "\"reply_to\":\"req-3\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"type\":\"import.upload.committed\"}",
            ),
        ) as ImportReply.UploadCommitted
        assertEquals(true, reply.sha256Verified)
        assertEquals(5_497_558_138L, reply.receivedBytes)
    }

    @Test fun `run and forget completions carry the plugin result body`() {
        val run = ZaraImportWire.decodeReply(
            server(
                "{\"body\":{\"result\":{\"status\":\"preview\",\"provider\":\"chatgpt\"}},\"id\":\"ack-5\",\"payload_count\":0," +
                    "\"reply_to\":\"req-5\",\"session_id\":\"session-1\",\"timestamp_ns\":6,\"type\":\"import.run.completed\"}",
            ),
        ) as ImportReply.RunCompleted
        assertTrue(run.resultJson.contains("\"status\":\"preview\""))

        val forget = ZaraImportWire.decodeReply(
            server(
                "{\"body\":{\"result\":{\"status\":\"purged\",\"deleted\":13}},\"id\":\"ack-6\",\"payload_count\":0," +
                    "\"reply_to\":\"req-6\",\"session_id\":\"session-1\",\"timestamp_ns\":7,\"type\":\"import.forget.completed\"}",
            ),
        ) as ImportReply.ForgetCompleted
        assertTrue(forget.resultJson.contains("\"status\":\"purged\""))
    }

    @Test fun `unrelated frames do not decode as import replies`() {
        val textMessage = server(
            "{\"body\":{\"success\":true,\"text\":\"hello\"},\"id\":\"done-1\",\"payload_count\":0," +
                "\"reply_to\":\"x\",\"session_id\":\"session-1\",\"timestamp_ns\":5,\"seq\":1,\"turn_id\":\"t\",\"type\":\"assistant.completed\"}",
        )
        assertThrows(ZaraWireException::class.java) { ZaraImportWire.decodeReply(textMessage) }
    }

    @Test fun `replies reject wrong bodies and missing correlation`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraImportWire.decodeReply(
                server(
                    "{\"body\":{\"chunk_size\":1,\"upload_id\":\"upload-1\"},\"id\":\"ack-1\",\"payload_count\":0," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"import.upload.accepted\"}",
                ),
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraImportWire.decodeReply(
                server(
                    "{\"body\":{\"wrong\":true},\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"import.upload.accepted\"}",
                ),
            )
        }
    }

    @Test fun `chunk encoding rejects empty and oversized chunks`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraImportWire.encodeUploadChunk("req", "session-1", "upload-1", 1L, ByteArray(0), 1L)
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraImportWire.encodeUploadChunk("req", "session-1", "upload-1", 1L, ByteArray(ZaraImportWire.MAX_CHUNK_BYTES + 1), 1L)
        }
    }

    @Test fun `run refuses bare-string style single exclusions only via list type`() {
        // The plugin refuses a bare string; the codec takes a Kotlin List<String>
        // so the wire always carries a proper JSON array (requirement 4).
        val frames = ZaraImportWire.encodeRun(
            requestId = "req-8",
            sessionId = "session-1",
            uploadId = "upload-1",
            provider = "auto",
            dryRun = false,
            consent = true,
            excludeConversationIds = listOf("id-1"),
            timestampNs = 8L,
        )
        assertTrue(frames[1].decodeToString().contains("\"exclude_conversation_ids\":[\"id-1\"]"))
    }

    @Test fun `sha256 must be exactly 64 hex characters`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraImportWire.encodeUploadCommit("req", "session-1", "upload-1", "abc", 1L)
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraImportWire.encodeUploadCommit("req", "session-1", "upload-1", "Z".repeat(64), 1L)
        }
    }
}
