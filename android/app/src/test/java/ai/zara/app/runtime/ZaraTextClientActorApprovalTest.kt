package ai.zara.app.runtime

import ai.zara.app.conversations.TurnActivityBlock
import java.util.ArrayDeque
import java.util.concurrent.TimeUnit
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Behavior layer for the approval authority channel: decisions and policy
 * commands must interleave with an open turn stream (the tool is blocked
 * server-side while the user decides) and complete from the receipts the
 * daemon publishes. Mirrors the desktop RemoteApprovalControl flow.
 */
class ZaraTextClientActorApprovalTest {

    @Test fun `approve decision flows mid-turn and the turn survives it`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        dealer.enqueue(turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"))
        dealer.enqueue(
            toolWaiting(
                id = "wait-1", sessionId = "session-1", conversationId = "conversation-1",
                turnId = "turn-1", seq = 1, toolRunId = "run-1", toolName = "bash",
                prompt = "Approve bash?",
            )
        )
        dealer.enqueue(
            assistantCompleted(
                id = "done-1", sessionId = "session-1", conversationId = "conversation-1",
                turnId = "turn-1", seq = 2, text = "ran it",
            )
        )
        dealer.enqueue(
            turnCompleted(
                id = "turn-done-1", sessionId = "session-1", conversationId = "conversation-1",
                turnId = "turn-1", seq = 3,
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val turnFuture = client.submitText(4, "session-1", "conversation-1", "run it")
        val approvalFuture = client.approveTool(4, "session-1", "run-1")

        val approval = approvalFuture.get(10, TimeUnit.SECONDS)
        assertEquals(true, approval is ApprovalReceipt.Approved)
        val approveFrame = dealer.sent
            .firstOrNull { it[1].decodeToString().contains("\"type\":\"tool.approve\"") }
        assertEquals(true, approveFrame != null)
        val approveJson = checkNotNull(approveFrame)[1].decodeToString()
        assertTrue(approveJson.contains("\"tool_run_id\":\"run-1\""))
        assertTrue(approveJson.contains("\"session_id\":\"session-1\""))

        val result = turnFuture.get(10, TimeUnit.SECONDS)
        assertEquals("ran it", result.text)
        val waiting = result.activity.mapNotNull { it.kind as? TurnActivityBlock.Kind.Command }
            .single { it.toolRunId == "run-1" }
        assertEquals(TurnActivityBlock.CommandState.Waiting, waiting.state)
        assertEquals("Approve bash?", waiting.detail)
        client.close()
    }

    @Test fun `policy fetch completes with a receipt outside a turn`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val future = client.fetchApprovalPolicy(4, "session-1", "conversation-1")
        val receipt = future.get(10, TimeUnit.SECONDS)
        assertEquals(true, receipt is ApprovalReceipt.Policy)
        receipt as ApprovalReceipt.Policy
        assertEquals("conversation-1", receipt.conversationId)
        assertEquals("allow_all", receipt.policy)
        assertEquals(listOf("bash"), receipt.allowedTools)
        val policyFrame = dealer.sent
            .first { it[1].decodeToString().contains("\"type\":\"approval.policy\"") }[1].decodeToString()
        assertTrue(policyFrame.contains("\"body\":{}"))
        assertTrue(policyFrame.contains("\"conversation_id\":\"conversation-1\""))
        client.close()
    }

    @Test fun `file access set surfaces the mode receipt`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val receipt = client.setFileAccess(4, "session-1", "conversation-1", "readonly")
            .get(10, TimeUnit.SECONDS)
        assertEquals(true, receipt is ApprovalReceipt.FileAccess)
        receipt as ApprovalReceipt.FileAccess
        assertEquals("conversation-1", receipt.conversationId)
        assertEquals("readonly", receipt.mode)
        assertEquals(3L, receipt.revision)
        client.close()
    }

    @Test fun `approval inputs fetch returns the bounded preview`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val receipt = client.fetchApprovalInputs(4, "session-1", "run-1")
            .get(10, TimeUnit.SECONDS)
        assertEquals(true, receipt is ApprovalReceipt.Inputs)
        receipt as ApprovalReceipt.Inputs
        assertEquals("bash", receipt.toolName)
        assertEquals("{\"command\":\"ls\"}", receipt.inputs)
        client.close()
    }

    @Test fun `stale session approval commands fail closed`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val error = runCatching {
            client.approveTool(99, "session-1", "run-1").get(10, TimeUnit.SECONDS)
        }.exceptionOrNull()
        assertEquals(true, error != null)
        assertEquals(true, rootCause(checkNotNull(error)) is StaleTextSessionException)
        client.close()
    }

    @Test fun `server rejection surfaces on the decision future`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        dealer.failNext = true
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val error = runCatching {
            client.setApprovalPolicy(4, "session-1", "conversation-1", "allow_all")
                .get(10, TimeUnit.SECONDS)
        }.exceptionOrNull()
        assertEquals(true, error != null)
        val cause = rootCause(checkNotNull(error))
        assertEquals(true, cause is ZaraWireException)
        assertEquals("approval_denied", (cause as ZaraWireException).serverCode)
        client.close()
    }

    @Test fun `always allow carries the conversation scope and tool memory`() {
        val dealer = ApprovalTurnDealer()
        dealer.enqueue(helloOk("hello-ok", "req-1", "session-1"))
        dealer.enqueue(capabilityAck("caps-ok", "req-caps", "session-1"))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()

        val receipt = client.allowToolAlways(4, "session-1", "conversation-1", "bash", "run-1")
            .get(10, TimeUnit.SECONDS)
        assertEquals(true, receipt is ApprovalReceipt.Approved)
        val alwaysJson = dealer.sent
            .first { it[1].decodeToString().contains("\"type\":\"approval.always\"") }[1].decodeToString()
        assertTrue(alwaysJson.contains("\"tool_name\":\"bash\""))
        assertTrue(alwaysJson.contains("\"tool_run_id\":\"run-1\""))
        assertTrue(alwaysJson.contains("\"conversation_id\":\"conversation-1\""))
        client.close()
    }

    private fun rootCause(error: Throwable): Throwable {
        var current = error
        while (current.cause != null) current = current.cause!!
        return current
    }

    private fun helloOk(id: String, replyTo: String, sessionId: String): List<ByteArray> =
        server(
            "{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576," +
                "\"max_payload_frames\":16,\"version\":1},\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}",
        )

    private fun capabilityAck(id: String, replyTo: String, sessionId: String): List<ByteArray> =
        server(
            "{\"body\":{\"capabilities\":[]},\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":3," +
                "\"type\":\"capability.snapshot.ok\"}",
        )

    private fun turnAccepted(
        id: String,
        replyTo: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
    ): List<ByteArray> = server(
        "{\"conversation_id\":\"$conversationId\",\"id\":\"$id\",\"payload_count\":0," +
            "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":4," +
            "\"turn_id\":\"$turnId\",\"type\":\"turn.accepted\"}",
    )

    private fun toolWaiting(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
        seq: Long,
        toolRunId: String,
        toolName: String,
        prompt: String,
    ): List<ByteArray> = server(
        "{\"body\":{\"kind\":\"approval\",\"prompt\":\"$prompt\",\"tool_run_id\":\"$toolRunId\"," +
            "\"tool_name\":\"$toolName\"},\"conversation_id\":\"$conversationId\",\"id\":\"$id\"," +
            "\"payload_count\":0,\"seq\":$seq,\"session_id\":\"$sessionId\",\"timestamp_ns\":5," +
            "\"turn_id\":\"$turnId\",\"type\":\"tool.waiting\"}",
    )

    private fun assistantCompleted(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
        seq: Long,
        text: String,
    ): List<ByteArray> = server(
        "{\"body\":{\"success\":true,\"text\":\"$text\"},\"conversation_id\":\"$conversationId\"," +
            "\"id\":\"$id\",\"payload_count\":0,\"seq\":$seq,\"session_id\":\"$sessionId\"," +
            "\"timestamp_ns\":6,\"turn_id\":\"$turnId\",\"type\":\"assistant.completed\"}",
    )

    private fun turnCompleted(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
        seq: Long,
    ): List<ByteArray> = server(
        "{\"body\":{\"success\":true},\"conversation_id\":\"$conversationId\",\"id\":\"$id\"," +
            "\"payload_count\":0,\"seq\":$seq,\"session_id\":\"$sessionId\",\"timestamp_ns\":7," +
            "\"turn_id\":\"$turnId\",\"type\":\"turn.completed\"}",
    )

}

private fun server(json: String): List<ByteArray> =
    listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())

/**
 * Interactive dealer: serves the scripted queue and, for every approval
 * command it observes, enqueues the matching daemon receipt so the actor's
 * mid-turn demux is exercised end to end.
 */
private class ApprovalTurnDealer : TextDealer {
    private val queue = ArrayDeque<List<ByteArray>>()
    val sent = mutableListOf<List<ByteArray>>()
    var failNext = false
    private var closed = false

    fun enqueue(frames: List<ByteArray>) {
        queue.addLast(frames)
    }

    override fun send(frames: List<ByteArray>) {
        check(!closed)
        sent += frames.map(ByteArray::copyOf)
        val json = frames[1].decodeToString()
        val requestId = Regex("\"id\":\"([0-9a-f]+)\"").find(json)?.groupValues?.get(1) ?: return
        when {
            failNext && json.contains("\"type\":\"approval.policy\"") -> {
                failNext = false
                queue.addLast(
                    server(
                        "{\"body\":{\"code\":\"approval_denied\",\"message\":\"policy refused\",\"retryable\":false}," +
                            "\"id\":\"err-1\",\"payload_count\":0,\"reply_to\":\"$requestId\"," +
                            "\"session_id\":\"session-1\",\"timestamp_ns\":30,\"type\":\"protocol.error\"}",
                    )
                )
            }
            json.contains("\"type\":\"tool.approve\"") -> queue.addLast(
                server(
                    "{\"id\":\"ack-a\",\"payload_count\":0,\"reply_to\":\"$requestId\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":30,\"type\":\"tool.approve.accepted\"}",
                )
            )
            json.contains("\"type\":\"approval.always\"") -> queue.addLast(
                server(
                    "{\"id\":\"ack-b\",\"payload_count\":0,\"reply_to\":\"$requestId\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":30,\"type\":\"approval.always.accepted\"}",
                )
            )
            json.contains("\"type\":\"approval.policy\"") -> queue.addLast(
                server(
                    "{\"body\":{\"allowed_tools\":[\"bash\"],\"conversation_id\":\"conversation-1\"," +
                        "\"policy\":\"allow_all\"},\"conversation_id\":\"conversation-1\",\"id\":\"ack-c\"," +
                        "\"payload_count\":0,\"reply_to\":\"$requestId\",\"session_id\":\"session-1\"," +
                        "\"timestamp_ns\":30,\"type\":\"approval.policy.accepted\"}",
                )
            )
            json.contains("\"type\":\"approval.inputs\"") -> queue.addLast(
                server(
                    "{\"body\":{\"inputs\":\"{\\\"command\\\":\\\"ls\\\"}\",\"tool_name\":\"bash\"}," +
                        "\"id\":\"ack-d\",\"payload_count\":0,\"reply_to\":\"$requestId\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":30,\"type\":\"approval.inputs.accepted\"}",
                )
            )
            json.contains("\"type\":\"file.access\"") -> queue.addLast(
                server(
                    "{\"body\":{\"conversation_id\":\"conversation-1\",\"mode\":\"readonly\",\"revision\":3}," +
                        "\"conversation_id\":\"conversation-1\",\"id\":\"ack-e\",\"payload_count\":0," +
                        "\"reply_to\":\"$requestId\",\"session_id\":\"session-1\",\"timestamp_ns\":30," +
                        "\"type\":\"file.access.accepted\"}",
                )
            )
        }
    }

    override fun receive(timeoutMillis: Int): List<ByteArray>? {
        check(!closed)
        return queue.pollFirst()
    }

    override fun close() {
        closed = true
    }
}
