package ai.zara.app.runtime

import java.util.ArrayDeque
import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Wire round trips for the chunked chat-import transport on the dedicated
 * import connection (issue #539). The daemon half of the contract is
 * reported for coordinated delivery; until it lands the daemon answers
 * protocol.error, which these tests also pin as the actionable failure.
 */
class ZaraTextClientActorChatImportTest {

    private class ScriptedDealer(responses: List<List<ByteArray>>) : TextDealer {
        private val responses = ArrayDeque(responses)
        val sent = mutableListOf<List<ByteArray>>()
        var closed = false

        override fun send(frames: List<ByteArray>) {
            check(!closed)
            sent += frames.map(ByteArray::copyOf)
        }

        override fun receive(timeoutMillis: Int): List<ByteArray>? =
            if (responses.isEmpty()) null else responses.removeFirst()

        override fun close() {
            closed = true
        }
    }

    private fun server(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())

    private fun hello(sessionId: String, replyTo: String): List<ByteArray> = server(
        "{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1}," +
            "\"id\":\"hello-ok\",\"payload_count\":0,\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}",
    )

    private fun capabilityAck(id: String, replyTo: String, sessionId: String, timestamp: Long): List<ByteArray> = server(
        "{\"body\":{\"capabilities\":[]},\"id\":\"$id\",\"payload_count\":0," +
            "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":$timestamp,\"type\":\"capability.snapshot.ok\"}",
    )

    private fun importReply(type: String, requestId: String, body: String): List<ByteArray> = server(
        "{\"body\":$body,\"id\":\"ack\",\"payload_count\":0,\"reply_to\":\"$requestId\"," +
            "\"session_id\":\"session-1\",\"timestamp_ns\":9,\"type\":\"$type\"}",
    )

    private fun rootCause(error: Throwable): Throwable {
        var current = error
        while (current.cause != null) current = current.cause!!
        return current
    }

    private class ScriptedClient(
        responses: List<List<ByteArray>>,
        ids: List<String>,
    ) {
        val dealer = ScriptedDealer(responses)
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = ids.iterator(),
            timestamps = generateSequence(1L) { it + 1 }.iterator(),
        )

        fun connect() {
            client.connect(ServerProfile.create("tcp://zara.example:7731"), 1).get()
        }
    }

    @Test fun `upload begin round trip decodes the negotiated chunk size`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply("import.upload.accepted", "req-2", "{\"chunk_size\":524288,\"upload_id\":\"upload-1\"}"),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val reply = scripted.client.importUploadBegin(1, "session-1", "upload-1", "threads.zip", 1024L).get()
        assertEquals(524288, reply.chunkSize)
        assertEquals("upload-1", reply.uploadId)
        assertEquals(true, scripted.dealer.sent[2][1].decodeToString().contains("\"type\":\"import.upload.begin\""))
        scripted.client.close()
    }

    @Test fun `upload chunk round trip carries the payload frame`() {
        val chunk = ByteArray(16) { it.toByte() }
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply("import.upload.chunk.accepted", "req-2", "{\"received_bytes\":16,\"seq\":1,\"upload_id\":\"upload-1\"}"),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val reply = scripted.client.importUploadChunk(1, "session-1", "upload-1", 1L, chunk).get()
        assertEquals(1L, reply.seq)
        assertEquals(16L, reply.receivedBytes)
        assertEquals(3, scripted.dealer.sent[2].size)
        assertTrue(scripted.dealer.sent[2][1].decodeToString().contains("\"type\":\"import.upload.chunk\""))
        assertTrue(scripted.dealer.sent[2][2].contentEquals(chunk))
        scripted.client.close()
    }

    @Test fun `run round trip sends the dual consent flags and returns the plugin result`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply("import.run.completed", "req-2", "{\"result\":{\"status\":\"preview\",\"provider\":\"chatgpt\"}}"),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val result = scripted.client.importRun(
            generation = 1,
            sessionId = "session-1",
            uploadId = "upload-1",
            provider = "auto",
            dryRun = false,
            consent = true,
            excludeConversationIds = listOf("id-3"),
        ).get()
        assertTrue(result.contains("\"status\":\"preview\""))
        val envelope = scripted.dealer.sent[2][1].decodeToString()
        assertTrue(envelope.contains("\"dry_run\":false"))
        assertTrue(envelope.contains("\"consent\":true"))
        assertTrue(envelope.contains("\"exclude_conversation_ids\":[\"id-3\"]"))
        scripted.client.close()
    }

    @Test fun `forget round trip returns the plugin result`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply("import.forget.completed", "req-2", "{\"result\":{\"status\":\"purged\",\"deleted\":4}}"),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val result = scripted.client.importForget(1, "session-1", "chatgpt", null, consent = true).get()
        assertTrue(result.contains("\"status\":\"purged\""))
        assertEquals(
            true,
            scripted.dealer.sent[2][1].decodeToString().contains("\"type\":\"import.forget\""),
        )
        scripted.client.close()
    }

    @Test fun `daemon without the import transport surfaces protocol error`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server(
                    "{\"body\":{\"code\":\"invalid_message\",\"message\":\"unknown message type import.upload.begin\",\"retryable\":false}," +
                        "\"id\":\"pe\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\"," +
                        "\"timestamp_ns\":9,\"type\":\"protocol.error\"}",
                ),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val error = assertThrows(Exception::class.java) {
            scripted.client.importUploadBegin(1, "session-1", "upload-1", "threads.zip", 1024L).get()
        }
        assertEquals("invalid_message", (rootCause(error) as ZaraWireException).serverCode)
        scripted.client.close()
    }

    @Test fun `import commands refuse stale sessions`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
            ),
            ids = listOf("req-1", "req-caps"),
        )
        scripted.connect()

        val error = assertThrows(Exception::class.java) {
            scripted.client.importUploadBegin(99, "session-old", "upload-1", "threads.zip", 1024L).get()
        }
        assertEquals(true, rootCause(error) is StaleTextSessionException)
        scripted.client.close()
    }

    @Test fun `cancel round trip abandons the upload server side`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply("import.upload.cancelled", "req-2", "{\"upload_id\":\"upload-1\"}"),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val reply = scripted.client.importUploadCancel(1, "session-1", "upload-1").get()
        assertEquals("upload-1", reply.uploadId)
        scripted.client.close()
    }

    @Test fun `commit round trip carries the streaming digest`() {
        val scripted = ScriptedClient(
            responses = listOf(
                hello("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                importReply(
                    "import.upload.committed",
                    "req-2",
                    "{\"received_bytes\":2048,\"sha256_verified\":true,\"upload_id\":\"upload-1\"}",
                ),
            ),
            ids = listOf("req-1", "req-caps", "req-2"),
        )
        scripted.connect()

        val reply = scripted.client.importUploadCommit(1, "session-1", "upload-1", "a".repeat(64)).get()
        assertEquals(true, reply.sha256Verified)
        assertEquals(2048L, reply.receivedBytes)
        assertEquals(
            true,
            scripted.dealer.sent[2][1].decodeToString().contains("\"sha256\":\"" + "a".repeat(64) + "\""),
        )
        scripted.client.close()
    }
}
