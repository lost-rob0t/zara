package ai.zara.app.runtime

import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.diagnostics.ChatErrorDetails
import java.util.ArrayDeque
import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

class ZaraTextClientActorTest {

    @Test fun `connect negotiates an empty capability snapshot before becoming ready`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                server("{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"hello-ok\",\"payload_count\":0,\"reply_to\":\"req-1\",\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )

        assertEquals(
            ConnectedTextSession(1, "session-1"),
            client.connect(ServerProfile.create("tcp://zara.example:7731"), 1).get(),
        )
        assertEquals(2, dealer.sent.size)
        assertEquals(true, dealer.sent[1][1].decodeToString().contains("\"type\":\"capability.snapshot\""))
        assertEquals(true, dealer.sent[1][1].decodeToString().contains("\"capabilities\":[]"))
        client.close()
    }

    @Test fun `actor performs hello then real typed text turn on one dealer owner`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                server("{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"hello-ok\",\"payload_count\":0,\"reply_to\":\"req-1\",\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"text\":\"hel\"},\"conversation_id\":\"conversation-1\",\"id\":\"delta-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.delta\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"hello\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":3,\"session_id\":\"session-1\",\"timestamp_ns\":7,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { endpoint ->
                assertEquals("tcp://zara.example:7731", endpoint)
                dealer
            },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )

        val connected = client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        assertEquals(ConnectedTextSession(4, "session-1"), connected)

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "hello",
        ).get()
        assertEquals(TextTurnResult("conversation-1", "turn-1", "hello", true), result)
        assertEquals(3, dealer.sent.size)
        assertEquals(true, dealer.sent[0][1].decodeToString().contains("\"type\":\"hello\""))
        assertEquals(true, dealer.sent[1][1].decodeToString().contains("\"type\":\"capability.snapshot\""))
        assertEquals(true, dealer.sent[2][1].decodeToString().contains("\"type\":\"turn.submit\""))
        client.close()
        assertEquals(true, dealer.closed)
    }

    @Test fun `stale session event fails closed instead of rendering assistant text`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                server("{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"hello-ok\",\"payload_count\":0,\"reply_to\":\"req-1\",\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}"),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"stale\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"old-session\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 1).get()

        val error = assertThrows(Exception::class.java) {
            client.submitText(1, "session-1", "conversation-1", "hello").get()
        }
        assertEquals(true, rootCause(error) is ZaraWireException)
        client.close()
    }

    @Test fun `reconnect replaces dealer and rejects old generation calls`() {
        val first = ScriptedTextDealer(
            listOf(
                server("{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"hello-ok-1\",\"payload_count\":0,\"reply_to\":\"req-1\",\"session_id\":\"session-1\",\"timestamp_ns\":2,\"type\":\"hello.ok\"}"),
                capabilityAck("caps-ok-1", "req-caps-1", "session-1", 3),
            )
        )
        val second = ScriptedTextDealer(
            listOf(
                server("{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"hello-ok-2\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-2\",\"timestamp_ns\":4,\"type\":\"hello.ok\"}"),
                capabilityAck("caps-ok-2", "req-caps-2", "session-2", 5),
            )
        )
        val dealers = ArrayDeque(listOf(first, second))
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealers.removeFirst() },
            requestIds = sequenceOf("req-1", "req-caps-1", "req-2", "req-caps-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 3L, 4L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 1).get()
        client.connect(ServerProfile.create("tcp://zara.example:7731"), 2).get()
        assertEquals(true, first.closed)

        val error = assertThrows(Exception::class.java) {
            client.submitText(1, "session-1", "c", "old").get()
        }
        assertEquals(true, rootCause(error) is StaleTextSessionException)
        client.close()
    }

    @Test fun `second turn succeeds when the daemon sends assistant response before turn completed`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("assistant.completed", "done-1", "conversation-1", "turn-1", 1, "{\"success\":true,\"text\":\"hello\"}"),
                assistantResponse("resp-1", "conversation-1", "turn-1", "hello"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 2, "{\"success\":true}"),
                turnAccepted("accepted-2", "req-3", "conversation-1", "turn-2"),
                turnFrame("assistant.completed", "done-2", "conversation-1", "turn-2", 3, "{\"success\":true,\"text\":\"again\"}"),
                turnFrame("turn.completed", "turn-done-2", "conversation-1", "turn-2", 4, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2", "req-3", turns = 2)
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val first = client.submitText(4, "session-1", "conversation-1", "hello").get()
        assertEquals(TextTurnResult("conversation-1", "turn-1", "hello", true), first)
        val second = client.submitText(4, "session-1", "conversation-1", "again").get()
        assertEquals(TextTurnResult("conversation-1", "turn-2", "again", true), second)
        client.close()
    }

    @Test fun `assistant response completes the turn when assistant completed is absent`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                assistantResponse("resp-1", "conversation-1", "turn-1", "committed reply"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 1, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()
        assertEquals(TextTurnResult("conversation-1", "turn-1", "committed reply", true), result)
        client.close()
    }

    @Test fun `multiple tool calls in one turn keep activity in order and still complete`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("tool.queued", "tool-1", "conversation-1", "turn-1", 1, "{\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("tool.started", "tool-2", "conversation-1", "turn-1", 2, "{\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("tool.completed", "tool-3", "conversation-1", "turn-1", 3, "{\"success\":true,\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("tool.queued", "tool-4", "conversation-1", "turn-1", 4, "{\"tool_name\":\"run_shell\",\"tool_run_id\":\"run-b\"}"),
                turnFrame("tool.started", "tool-5", "conversation-1", "turn-1", 5, "{\"tool_name\":\"run_shell\",\"tool_run_id\":\"run-b\"}"),
                turnFrame("tool.completed", "tool-6", "conversation-1", "turn-1", 6, "{\"success\":true,\"tool_name\":\"run_shell\",\"tool_run_id\":\"run-b\"}"),
                turnFrame("assistant.completed", "done-1", "conversation-1", "turn-1", 7, "{\"success\":true,\"text\":\"done\"}"),
                assistantResponse("resp-1", "conversation-1", "turn-1", "done"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 8, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()
        assertEquals("done", result.text)
        val commands = result.activity.map { it.kind }.filterIsInstance<TurnActivityBlock.Kind.Command>()
        assertEquals(
            listOf(
                TurnActivityBlock.Kind.Command("run-a", "web_search", TurnActivityBlock.CommandState.Succeeded),
                TurnActivityBlock.Kind.Command("run-b", "run_shell", TurnActivityBlock.CommandState.Succeeded),
            ),
            commands,
        )
        client.close()
    }

    @Test fun `interleaved conversations stay correlated on one session`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-a1", "req-2", "conversation-a", "turn-1"),
                turnFrame("assistant.completed", "done-a1", "conversation-a", "turn-1", 1, "{\"success\":true,\"text\":\"hello-a\"}"),
                assistantResponse("resp-a1", "conversation-a", "turn-1", "hello-a"),
                turnFrame("turn.completed", "turn-done-a1", "conversation-a", "turn-1", 2, "{\"success\":true}"),
                turnAccepted("accepted-b1", "req-3", "conversation-b", "turn-2"),
                turnFrame("assistant.completed", "done-b1", "conversation-b", "turn-2", 3, "{\"success\":true,\"text\":\"hello-b\"}"),
                assistantResponse("resp-b1", "conversation-b", "turn-2", "hello-b"),
                turnFrame("turn.completed", "turn-done-b1", "conversation-b", "turn-2", 4, "{\"success\":true}"),
                turnAccepted("accepted-a2", "req-4", "conversation-a", "turn-3"),
                turnFrame("assistant.completed", "done-a2", "conversation-a", "turn-3", 5, "{\"success\":true,\"text\":\"hello-a2\"}"),
                turnFrame("turn.completed", "turn-done-a2", "conversation-a", "turn-3", 6, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2", "req-3", "req-4", turns = 3)
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        assertEquals(
            TextTurnResult("conversation-a", "turn-1", "hello-a", true),
            client.submitText(4, "session-1", "conversation-a", "hi").get(),
        )
        assertEquals(
            TextTurnResult("conversation-b", "turn-2", "hello-b", true),
            client.submitText(4, "session-1", "conversation-b", "hi").get(),
        )
        assertEquals(
            TextTurnResult("conversation-a", "turn-3", "hello-a2", true),
            client.submitText(4, "session-1", "conversation-a", "hi again").get(),
        )
        client.close()
    }

    @Test fun `failed turn with no assistant frames maps to a typed failed result`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("tool.started", "tool-1", "conversation-1", "turn-1", 1, "{\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("tool.completed", "tool-2", "conversation-1", "turn-1", 2, "{\"success\":false,\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 3, "{\"success\":false}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()
        assertEquals(
            TextTurnResult(
                "conversation-1",
                "turn-1",
                "",
                false,
                activity = listOf(
                    TurnActivityBlock(0, TurnActivityBlock.Kind.Command("run-a", "web_search", TurnActivityBlock.CommandState.Failed)),
                ),
            ),
            result,
        )
        client.close()
    }

    @Test fun `successful turn with no assistant frames completes empty`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 1, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        assertEquals(
            TextTurnResult("conversation-1", "turn-1", "", true),
            client.submitText(4, "session-1", "conversation-1", "hello").get(),
        )
        client.close()
    }

    @Test fun `turn cancellation settles in-flight subagent blocks in the final stream snapshot`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("tool.started", "tool-1", "conversation-1", "turn-1", 1, "{\"tool_name\":\"subagent\",\"tool_run_id\":\"sub-1\"}"),
                turnFrame("turn.cancelled", "cancel-1", "conversation-1", "turn-1", 2, "{\"reason\":\"operator stop\"}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        var streamedActivity: List<TurnActivityBlock> = emptyList()
        client.setTurnStreamListener { _, activity -> streamedActivity = activity }

        val future = client.submitText(4, "session-1", "conversation-1", "hello")
        val error = assertThrows(java.util.concurrent.ExecutionException::class.java) { future.get() }
        assertTrue(error.cause is ZaraWireException)

        val subagent = streamedActivity.single().kind as TurnActivityBlock.Kind.Command
        assertEquals("subagent", subagent.toolName)
        assertEquals(TurnActivityBlock.CommandState.Cancelled, subagent.state)
        assertEquals("turn cancelled: operator stop", subagent.detail)
        client.close()
    }

    @Test fun `multi-leg completions accumulate per-leg text like the desktop transcript`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame("assistant.completed", "done-1", "conversation-1", "turn-1", 1, "{\"success\":true,\"text\":\"Found the\"}"),
                turnFrame("tool.started", "tool-1", "conversation-1", "turn-1", 2, "{\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("tool.completed", "tool-2", "conversation-1", "turn-1", 3, "{\"success\":true,\"tool_name\":\"web_search\",\"tool_run_id\":\"run-a\"}"),
                turnFrame("assistant.completed", "done-2", "conversation-1", "turn-1", 4, "{\"success\":true,\"text\":\"Found the answer\"}"),
                turnFrame("assistant.completed", "done-3", "conversation-1", "turn-1", 5, "{\"success\":true,\"text\":\" Found the answer\"}"),
                turnFrame("turn.completed", "turn-done-1", "conversation-1", "turn-1", 6, "{\"success\":true}"),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()
        assertEquals("Found the answer Found the answer", result.text)
        client.close()
    }

    @Test fun `failure reason within the bound flows to error details unchanged`() {
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame(
                    "turn.completed", "turn-done-1", "conversation-1", "turn-1", 1,
                    "{\"success\":false,\"reason\":\"rate limit reached\"}",
                ),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()

        assertEquals(false, result.success)
        assertEquals("rate limit reached", result.errorDetails)
        client.close()
    }

    @Test fun `oversized failure reason truncates to the persisted error details bound`() {
        val oversized = "a".repeat(ChatErrorDetails.MAX_BYTES - 1) + "é" + "tail"
        val dealer = ScriptedTextDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                turnAccepted("accepted-1", "req-2", "conversation-1", "turn-1"),
                turnFrame(
                    "turn.completed", "turn-done-1", "conversation-1", "turn-1", 1,
                    "{\"success\":false,\"reason\":\"$oversized\"}",
                ),
            )
        )
        val client = clientOver(dealer, "req-1", "req-caps", "req-2")
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val result = client.submitText(4, "session-1", "conversation-1", "hello").get()

        assertEquals(false, result.success)
        val details = checkNotNull(result.errorDetails)
        assertTrue(details.toByteArray(Charsets.UTF_8).size <= ChatErrorDetails.MAX_BYTES)
        assertTrue(!details.contains('\uFFFD'))
        assertEquals("a".repeat(ChatErrorDetails.MAX_BYTES - 1), details)
        client.close()
    }

    private fun clientOver(dealer: ScriptedTextDealer, vararg requestIds: String, turns: Int = 1): ZaraTextClientActor =
        ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf(*requestIds).iterator(),
            timestamps = (sequenceOf(1L, 2L) + generateSequence { 9L }.take(turns)).iterator(),
        )

    private fun turnAccepted(id: String, replyTo: String, conversation: String, turn: String): List<ByteArray> =
        server("{\"conversation_id\":\"$conversation\",\"id\":\"$id\",\"payload_count\":0,\"reply_to\":\"$replyTo\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"$turn\",\"type\":\"turn.accepted\"}")

    private fun turnFrame(type: String, id: String, conversation: String, turn: String, seq: Int, body: String): List<ByteArray> =
        server("{\"body\":$body,\"conversation_id\":\"$conversation\",\"id\":\"$id\",\"payload_count\":0,\"seq\":$seq,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"$turn\",\"type\":\"$type\"}")

    private fun assistantResponse(id: String, conversation: String, turn: String, text: String): List<ByteArray> =
        server("{\"body\":{\"text\":\"$text\",\"truncated\":false},\"conversation_id\":\"$conversation\",\"id\":\"$id\",\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"$turn\",\"type\":\"assistant.response\"}")

    private fun helloOk(id: String, replyTo: String, sessionId: String, timestamp: Long): List<ByteArray> =
        server(
            "{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576,\"max_payload_frames\":16,\"version\":1},\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":$timestamp,\"type\":\"hello.ok\"}"
        )

    private fun capabilityAck(id: String, replyTo: String, sessionId: String, timestamp: Long): List<ByteArray> =
        server(
            "{\"body\":{\"capabilities\":[]},\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":$timestamp," +
                "\"type\":\"capability.snapshot.ok\"}"
        )

    private fun server(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())

    private fun rootCause(error: Throwable): Throwable {
        var current = error
        while (current.cause != null) current = current.cause!!
        return current
    }
}

private class ScriptedTextDealer(responses: List<List<ByteArray>>) : TextDealer {
    private val responses = ArrayDeque(responses)
    val sent = mutableListOf<List<ByteArray>>()
    var closed = false

    override fun send(frames: List<ByteArray>) {
        check(!closed)
        sent += frames.map(ByteArray::copyOf)
    }

    override fun receive(timeoutMillis: Int): List<ByteArray>? {
        check(timeoutMillis > 0)
        return if (responses.isEmpty()) null else responses.removeFirst()
    }

    override fun close() {
        closed = true
    }
}