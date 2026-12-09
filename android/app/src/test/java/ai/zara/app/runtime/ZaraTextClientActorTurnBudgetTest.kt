package ai.zara.app.runtime

import java.util.Collections
import java.util.concurrent.atomic.AtomicBoolean
import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Wire-budget contracts for ZARA/1 text turns: handshake and turn acceptance
 * waits use the short request budget, while the open-ended turn event stream
 * (assistant deltas, tool activity, completion) waits on the long turn budget
 * so slow LLM turns no longer kill healthy sessions.
 */
class ZaraTextClientActorTurnBudgetTest {

    @Test fun `turn event stream waits on the turn budget not the request budget`() {
        val dealer = BudgetRecordingDealer(
            listOf(
                helloOk("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
                assistantDelta("delta-1", "session-1", "conversation-1", "turn-1", "hel"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            )
        )
        val client = client(dealer, requestTimeoutMillis = 1_234, turnEventTimeoutMillis = 5_678)

        val result = connectAndSubmit(client, "session-1")
        assertEquals(TextTurnResult("conversation-1", "turn-1", "hello", true), result)
        assertEquals(
            listOf(1_234, 1_234, 1_234, 5_678, 5_678, 5_678),
            dealer.receiveBudgets,
        )
        client.close()
    }

    @Test fun `slow first assistant delta survives inside the turn event budget`() {
        val dealer = DelayedFramesDealer(
            delayMillis = 400,
            immediate = listOf(
                helloOk("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
            ),
            delayed = listOf(
                assistantDelta("delta-1", "session-1", "conversation-1", "turn-1", "hel"),
                assistantDelta("delta-2", "session-1", "conversation-1", "turn-1", "hello"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            ),
        )
        val client = client(dealer, requestTimeoutMillis = 120, turnEventTimeoutMillis = 4_000)
        val streamed = java.util.concurrent.CopyOnWriteArrayList<String>()
        client.setTurnStreamListener { text, _ -> streamed += text }

        val started = System.nanoTime()
        val result = connectAndSubmit(client, "session-1")
        val elapsedMillis = (System.nanoTime() - started) / 1_000_000L
        assertEquals(TextTurnResult("conversation-1", "turn-1", "hello", true), result)
        assertTrue("turn should outlive the request budget", elapsedMillis >= 400)
        assertTrue("turn should finish inside the turn budget", elapsedMillis < 4_000)
        assertEquals(listOf("hel", "helhello"), streamed)
        client.close()
    }

    @Test fun `unanswered hello still fails on the short request budget`() {
        val dealer = DelayedFramesDealer(delayMillis = 2_000, immediate = emptyList(), delayed = emptyList())
        val client = client(dealer, requestTimeoutMillis = 150, turnEventTimeoutMillis = 1_500)

        val started = System.nanoTime()
        val error = assertThrows(Exception::class.java) {
            client.connect(ServerProfile.create("tcp://zara.example:7731"), 1).get()
        }
        val elapsedMillis = (System.nanoTime() - started) / 1_000_000L
        assertEquals(true, rootCause(error) is TextRequestTimeoutException)
        assertTrue("hello timeout should follow the request budget", elapsedMillis < 1_500)
        client.close()
    }

    @Test fun `updateBudgets applies to subsequent receives and rejects invalid values`() {
        val dealer = BudgetRecordingDealer(
            listOf(
                helloOk("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            )
        )
        val client = client(dealer)
        client.updateBudgets(requestTimeoutMillis = 250, turnEventTimeoutMillis = 750)

        connectAndSubmit(client, "session-1")
        assertEquals(
            listOf(250, 250, 250, 750, 750),
            dealer.receiveBudgets,
        )
        assertThrows(IllegalArgumentException::class.java) {
            client.updateBudgets(requestTimeoutMillis = 0, turnEventTimeoutMillis = 750)
        }
        assertThrows(IllegalArgumentException::class.java) {
            client.updateBudgets(requestTimeoutMillis = 250, turnEventTimeoutMillis = -1)
        }
        client.close()
    }

    @Test fun `defaults carry the 15 second request and 60 second turn budgets`() {
        assertEquals(15_000, ZaraTextClientActor.DEFAULT_REQUEST_TIMEOUT_MILLIS)
        assertEquals(60_000, ZaraTextClientActor.DEFAULT_TURN_EVENT_TIMEOUT_MILLIS)
    }

    @Test fun `server turn budget acknowledgement clamps the local turn budget`() {
        val dealer = BudgetRecordingDealer(
            listOf(
                helloOk("session-1", "req-1", version = 2, turnEventWaitMillis = 2_000),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
                assistantDelta("delta-1", "session-1", "conversation-1", "turn-1", "hel"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            )
        )
        val client = client(dealer, requestTimeoutMillis = 1_234, turnEventTimeoutMillis = 5_678)

        connectAndSubmit(client, "session-1")
        assertEquals(
            listOf(1_234, 1_234, 1_234, 2_000, 2_000, 2_000),
            dealer.receiveBudgets,
        )
        client.close()
    }

    @Test fun `acknowledgement above the local budget keeps the local budget`() {
        val dealer = BudgetRecordingDealer(
            listOf(
                helloOk("session-1", "req-1", version = 2, turnEventWaitMillis = 90_000),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            )
        )
        val client = client(dealer, requestTimeoutMillis = 1_234, turnEventTimeoutMillis = 5_678)

        connectAndSubmit(client, "session-1")
        assertEquals(
            listOf(1_234, 1_234, 1_234, 5_678, 5_678),
            dealer.receiveBudgets,
        )
        client.close()
    }

    @Test fun `protocol one session keeps the local turn budget`() {
        val dealer = BudgetRecordingDealer(
            listOf(
                helloOk("session-1", "req-1"),
                capabilityAck("caps-ok", "req-caps", "session-1"),
                turnAccepted("accepted-1", "req-2", "session-1", "conversation-1", "turn-1"),
                assistantCompleted("done-1", "session-1", "conversation-1", "turn-1", "hello"),
                turnCompleted("turn-done-1", "session-1", "conversation-1", "turn-1"),
            )
        )
        val client = client(dealer, requestTimeoutMillis = 1_234, turnEventTimeoutMillis = 5_678)

        connectAndSubmit(client, "session-1")
        assertEquals(
            listOf(1_234, 1_234, 1_234, 5_678, 5_678),
            dealer.receiveBudgets,
        )
        client.close()
    }

    private fun client(
        dealer: TextDealer,
        requestTimeoutMillis: Int = ZaraTextClientActor.DEFAULT_REQUEST_TIMEOUT_MILLIS,
        turnEventTimeoutMillis: Int = ZaraTextClientActor.DEFAULT_TURN_EVENT_TIMEOUT_MILLIS,
    ): ZaraTextClientActor =
        ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
            requestTimeoutMillis = requestTimeoutMillis,
            turnEventTimeoutMillis = turnEventTimeoutMillis,
        )

    private fun connectAndSubmit(
        client: ZaraTextClientActor,
        sessionId: String,
    ): TextTurnResult {
        val connected = client.connect(ServerProfile.create("tcp://zara.example:7731"), 4).get()
        assertEquals(ConnectedTextSession(4, sessionId), connected)
        return client.submitText(4, sessionId, "conversation-1", "hello").get()
    }

    private fun helloOk(
        sessionId: String,
        replyTo: String,
        version: Int = 1,
        turnEventWaitMillis: Int? = null,
    ): List<ByteArray> {
        val waitField = turnEventWaitMillis?.let { ",\"turn_event_wait_ms\":$it" } ?: ""
        return frame(
            "{\"body\":{\"max_payload_bytes\":4194304,\"max_payload_frame_bytes\":1048576," +
                "\"max_payload_frames\":16$waitField,\"version\":$version},\"id\":\"hello-ok\"," +
                "\"payload_count\":0,\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\"," +
                "\"timestamp_ns\":2,\"type\":\"hello.ok\"}"
        )
    }

    private fun capabilityAck(id: String, replyTo: String, sessionId: String): List<ByteArray> =
        frame(
            "{\"body\":{\"capabilities\":[]},\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\"," +
                "\"timestamp_ns\":3,\"type\":\"capability.snapshot.ok\"}"
        )

    private fun turnAccepted(
        id: String,
        replyTo: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
    ): List<ByteArray> =
        frame(
            "{\"conversation_id\":\"$conversationId\",\"id\":\"$id\",\"payload_count\":0," +
                "\"reply_to\":\"$replyTo\",\"session_id\":\"$sessionId\",\"timestamp_ns\":4," +
                "\"turn_id\":\"$turnId\",\"type\":\"turn.accepted\"}"
        )

    private fun assistantDelta(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
        text: String,
    ): List<ByteArray> =
        frame(
            "{\"body\":{\"text\":\"$text\"},\"conversation_id\":\"$conversationId\"," +
                "\"id\":\"$id\",\"payload_count\":0,\"seq\":1,\"session_id\":\"$sessionId\"," +
                "\"timestamp_ns\":5,\"turn_id\":\"$turnId\",\"type\":\"assistant.delta\"}"
        )

    private fun assistantCompleted(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
        text: String,
    ): List<ByteArray> =
        frame(
            "{\"body\":{\"success\":true,\"text\":\"$text\"},\"conversation_id\":\"$conversationId\"," +
                "\"id\":\"$id\",\"payload_count\":0,\"seq\":2,\"session_id\":\"$sessionId\"," +
                "\"timestamp_ns\":6,\"turn_id\":\"$turnId\",\"type\":\"assistant.completed\"}"
        )

    private fun turnCompleted(
        id: String,
        sessionId: String,
        conversationId: String,
        turnId: String,
    ): List<ByteArray> =
        frame(
            "{\"body\":{\"success\":true},\"conversation_id\":\"$conversationId\"," +
                "\"id\":\"$id\",\"payload_count\":0,\"seq\":3,\"session_id\":\"$sessionId\"," +
                "\"timestamp_ns\":7,\"turn_id\":\"$turnId\",\"type\":\"turn.completed\"}"
        )

    private fun frame(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())

    private fun rootCause(error: Throwable): Throwable {
        var current = error
        while (current.cause != null) current = current.cause!!
        return current
    }
}

private class BudgetRecordingDealer(responses: List<List<ByteArray>>) : TextDealer {
    private val responses = ArrayDeque(responses)
    val receiveBudgets: MutableList<Int> = Collections.synchronizedList(mutableListOf())
    var closed = false

    override fun send(frames: List<ByteArray>) {
        check(!closed)
    }

    override fun receive(timeoutMillis: Int): List<ByteArray>? {
        receiveBudgets += timeoutMillis
        return if (responses.isEmpty()) null else responses.removeFirst()
    }

    override fun close() {
        closed = true
    }
}

/**
 * Serves [immediate] frames at once, then waits until the delay has elapsed
 * before serving [delayed] frames; receives that time out first return null
 * like a real ZMQ dealer, so the actor observes a genuine timeout.
 */
private class DelayedFramesDealer(
    private val delayMillis: Long,
    immediate: List<List<ByteArray>>,
    delayed: List<List<ByteArray>>,
) : TextDealer {
    private val immediate = ArrayDeque(immediate)
    private val delayed = ArrayDeque(delayed)
    private val readyAt = System.nanoTime() + delayMillis * 1_000_000L
    val closed = AtomicBoolean(false)

    override fun send(frames: List<ByteArray>) {
        check(!closed.get())
    }

    override fun receive(timeoutMillis: Int): List<ByteArray>? {
        if (immediate.isNotEmpty()) {
            return immediate.removeFirst()
        }
        val deadline = System.nanoTime() + timeoutMillis * 1_000_000L
        while (true) {
            if (System.nanoTime() >= readyAt) {
                return if (delayed.isEmpty()) null else delayed.removeFirst()
            }
            if (System.nanoTime() >= deadline) {
                return null
            }
            Thread.sleep(10)
        }
    }

    override fun close() {
        closed.set(true)
    }
}
