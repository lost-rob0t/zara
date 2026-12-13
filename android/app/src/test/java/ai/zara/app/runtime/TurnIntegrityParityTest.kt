package ai.zara.app.runtime

import java.io.File
import java.util.ArrayDeque
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for tool-call turn integrity and
 * regenerate replay (#440/#442/#458). Mirrors `t/test_desktop_turn_stream.py`:
 *
 * - a turn whose event stream interleaves tool events before the assistant
 *   completion completes normally (no duplicate/early completion errors) and
 *   the busy state clears exactly once via the whenComplete path;
 * - a failed completion surfaces error details instead of hanging;
 * - cancelling clears the busy state through failTurn;
 * - retry threads the failed turn id through to the wire as
 *   `regenerate_of_turn`, omitted for plain submits (v1-compatible).
 */
class TurnIntegrityParityTest {

    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val turnFailure = File("src/main/java/ai/zara/app/ui/TurnFailure.kt").readText()

    @Test fun `actor completes a turn whose stream interleaves tool events`() {
        val dealer = ScriptedTurnIntegrityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"tool.started\"}"),
                server("{\"body\":{\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-2\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"tool.completed\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"Found it\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":3,\"session_id\":\"session-1\",\"timestamp_ns\":7,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":4,\"session_id\":\"session-1\",\"timestamp_ns\":8,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 4L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        client.setTurnStreamListener { _, _ -> }

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "search for it",
        ).get()

        assertTrue(result.success)
        assertEquals("Found it", result.text)
        client.close()
    }

    @Test fun `a failed completion returns success false for the error path`() {
        val dealer = ScriptedTurnIntegrityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"success\":false,\"text\":\"\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":false},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 4L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        client.setTurnStreamListener { _, _ -> }

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "retry me",
        ).get()

        assertFalse(result.success)
        client.close()
    }

    @Test fun `retry submits carry the replay turn id on the wire`() {
        val dealer = ScriptedTurnIntegrityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-2\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"again\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-2\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-2\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 4L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        client.setTurnStreamListener { _, _ -> }

        client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "retry me",
            regenerateOfTurn = "turn-1",
        ).get()

        val submitFrame = dealer.sent
            .map { frames -> frames.joinToString("") { it.decodeToString() } }
            .last { it.contains("turn.submit") }
        assertTrue(submitFrame.contains("regenerate_of_turn"))
        assertTrue(submitFrame.contains("turn-1"))
        client.close()
    }

    @Test fun `plain submits stay v1 compatible without the replay field`() {
        val frames = ZaraTextCodec.encodeTurnSubmit(
            requestId = "req-1",
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "fresh",
            timestampNs = 9,
        )
        assertFalse(frames[1].decodeToString().contains("regenerate_of_turn"))
    }

    @Test fun `busy clears exactly once in the turn completion path`() {
        val completion = mainActivity
            .substringAfter("future.whenComplete { result, error ->")
            .substringBefore("drainSteeringQueue(")
        assertEquals(1, completion.split("operationBusy = false").size - 1)
    }

    @Test fun `cancelling clears busy through failTurn`() {
        val cancelHandler = mainActivity
            .substringAfter("onCancelTextReply = {")
            .substringBefore("onSteerText =")
        assertTrue(cancelHandler.contains("cancelActiveTextReply()"))
        val cancelPath = mainActivity
            .substringAfter("fun cancelActiveTextReply() {")
            .substringBefore("\n            }")
        assertTrue(cancelPath.contains("conversationStore.failTurn(id, \"Reply stopped.\")"))
        assertTrue(cancelPath.contains("operationBusy = false"))
    }

    @Test fun `failed completions surface error details`() {
        // The completion path captures error details for a success=false result…
        assertTrue(
            mainActivity.contains("result?.success == false -> result.errorDetails ?: appSession.captureChatError(")
        )
        // …the store persists them on the failed turn…
        assertTrue(turnFailureSection().contains("errorDetails"))
        // …and the chat surface offers the copy action on failed turns.
        assertTrue(zaraApp.contains("if (turn.success == false) {"))
        assertTrue(zaraApp.contains("ChatErrorDetailsAction(turn.errorDetails, onCopyChatErrorDetails)"))
    }

    @Test fun `retry threads the failed turn id through to the codec`() {
        // The failure card carries the failed turn's id…
        assertTrue(turnFailure.contains("val turnId: String?"))
        // …the retry handler passes it into the submit chain…
        val retry = mainActivity
            .substringAfter("onRetryTurn = { text ->")
            .substringBefore("onReconnectRemote =")
        assertTrue(retry.contains("regenerateOfTurn = turnFailure?.turnId"))
        // …submitChatText forwards it into the remote submit…
        assertTrue(mainActivity.contains("fun submitChatText(text: String, conversation: ConversationRecord, project: ProjectContext?, regenerateOfTurn: String? = null)"))
        // …the session reaches the text controller…
        assertTrue(
            File("src/main/java/ai/zara/app/AndroidAppSession.kt").readText()
                .contains("regenerateOfTurn: String?")
        )
        // …and the controller forwards it to the client actor.
        assertTrue(
            File("src/main/java/ai/zara/app/runtime/AndroidTextSessionController.kt").readText()
                .contains("regenerateOfTurn")
        )
    }

    private fun turnFailureSection(): String = mainActivity
        .substringAfter("private fun recordTurnFailure(")
        .substringBefore("private fun copyChatErrorDetails(")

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
}

private class ScriptedTurnIntegrityDealer(responses: List<List<ByteArray>>) : TextDealer {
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
