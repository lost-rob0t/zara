package ai.zara.app.runtime

import ai.zara.app.conversations.TurnActivityBlock
import java.util.ArrayDeque
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class ZaraTextClientActorToolActivityTest {

    @Test fun `tool events stream into the listener and the result carries final activity`() {
        val dealer = ScriptedToolActivityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"text\":\"Let me look\"},\"conversation_id\":\"conversation-1\",\"id\":\"delta-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.delta\"}"),
                server("{\"body\":{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"tool.started\"}"),
                server("{\"body\":{\"text\":\" Found it\"},\"conversation_id\":\"conversation-1\",\"id\":\"delta-2\",\"payload_count\":0,\"seq\":3,\"session_id\":\"session-1\",\"timestamp_ns\":7,\"turn_id\":\"turn-1\",\"type\":\"assistant.delta\"}"),
                server("{\"body\":{\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-2\",\"payload_count\":0,\"seq\":4,\"session_id\":\"session-1\",\"timestamp_ns\":8,\"turn_id\":\"turn-1\",\"type\":\"tool.completed\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"Let me look Found it\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":5,\"session_id\":\"session-1\",\"timestamp_ns\":9,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":6,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val updates = mutableListOf<Pair<String, List<TurnActivityBlock>>>()
        client.setTurnStreamListener { text, activity -> updates += text to activity }

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "hello",
        ).get()

        assertEquals("Let me look Found it", updates.last().first)
        assertTrue(updates.any { it.first == "Let me look" && it.second.isEmpty() })
        val running = updates.first { it.second.any { block -> block.kind is TurnActivityBlock.Kind.Command } }.second
        val runningCommand = running.filterIsInstance<TurnActivityBlock>().last { it.kind is TurnActivityBlock.Kind.Command }
        assertEquals(
            TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running),
            runningCommand.kind,
        )

        val finalThought = result.activity.first().kind as TurnActivityBlock.Kind.Thought
        assertEquals("Let me look", finalThought.text)
        val finalCommand = result.activity.last().kind as TurnActivityBlock.Kind.Command
        assertEquals(
            TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded),
            finalCommand,
        )
        client.close()
    }

    @Test fun `assistant thought deltas stream into thought blocks and the final activity`() {
        val dealer = ScriptedToolActivityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"text\":\"weighing the options\"},\"conversation_id\":\"conversation-1\",\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}"),
                server("{\"body\":{\"text\":\"The answer is 4\"},\"conversation_id\":\"conversation-1\",\"id\":\"delta-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"assistant.delta\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"The answer is 4\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":3,\"session_id\":\"session-1\",\"timestamp_ns\":7,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":4,\"session_id\":\"session-1\",\"timestamp_ns\":8,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val updates = mutableListOf<Pair<String, List<TurnActivityBlock>>>()
        client.setTurnStreamListener { text, activity -> updates += text to activity }

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "hello",
        ).get()

        val thoughts = result.activity.filter { it.kind is TurnActivityBlock.Kind.Thought }
        assertEquals(1, thoughts.size)
        assertEquals(
            TurnActivityBlock.Kind.Thought("weighing the options"),
            thoughts.single().kind,
        )
        assertTrue(
            updates.any { (_, activity) -> activity.any { it.kind is TurnActivityBlock.Kind.Thought } },
        )
        assertEquals("The answer is 4", updates.last().first)
        client.close()
    }

    @Test fun `v4 tool details and thought deltas stream into the activity`() {
        val dealer = ScriptedToolActivityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"text\":\"weighing options\"},\"conversation_id\":\"conversation-1\",\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}"),
                server("{\"body\":{\"inputs\":\"path=notes.org\",\"tool_run_id\":\"run-1\",\"tool_name\":\"edit_file\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":6,\"turn_id\":\"turn-1\",\"type\":\"tool.started\"}"),
                server("{\"body\":{\"diff\":\"--- a/n\\n+++ b/n\\n@@ -1 +1 @@\\n-old\\n+new\",\"result\":\"notes.org saved\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"edit_file\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-2\",\"payload_count\":0,\"seq\":3,\"session_id\":\"session-1\",\"timestamp_ns\":7,\"turn_id\":\"turn-1\",\"type\":\"tool.completed\"}"),
                server("{\"body\":{\"success\":true,\"text\":\"Done\"},\"conversation_id\":\"conversation-1\",\"id\":\"done-1\",\"payload_count\":0,\"seq\":4,\"session_id\":\"session-1\",\"timestamp_ns\":8,\"turn_id\":\"turn-1\",\"type\":\"assistant.completed\"}"),
                server("{\"body\":{\"success\":true},\"conversation_id\":\"conversation-1\",\"id\":\"turn-done-1\",\"payload_count\":0,\"seq\":5,\"session_id\":\"session-1\",\"timestamp_ns\":9,\"turn_id\":\"turn-1\",\"type\":\"turn.completed\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()

        val updates = mutableListOf<Pair<String, List<TurnActivityBlock>>>()
        client.setTurnStreamListener { text, activity -> updates += text to activity }

        val result = client.submitText(
            generation = 4,
            sessionId = "session-1",
            conversationId = "conversation-1",
            text = "edit the notes",
        ).get()

        // Provider reasoning never enters the streamed reply text.
        assertTrue(updates.all { it.first.isEmpty() })
        val thought = result.activity.first().kind as TurnActivityBlock.Kind.Thought
        assertEquals("weighing options", thought.text)
        val command = result.activity.last().kind as TurnActivityBlock.Kind.Command
        assertEquals("path=notes.org", command.inputs)
        assertEquals("notes.org saved", command.output)
        assertEquals("--- a/n\n+++ b/n\n@@ -1 +1 @@\n-old\n+new", command.diff)
        assertEquals(TurnActivityBlock.CommandState.Succeeded, command.state)
        client.close()
    }

    @Test fun `tool events with stale correlation fail closed`() {
        val dealer = ScriptedToolActivityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
                server("{\"conversation_id\":\"conversation-1\",\"id\":\"accepted-1\",\"payload_count\":0,\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":4,\"turn_id\":\"turn-1\",\"type\":\"turn.accepted\"}"),
                server("{\"body\":{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"conversation_id\":\"conversation-1\",\"id\":\"tool-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":5,\"turn_id\":\"other-turn\",\"type\":\"tool.started\"}"),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps", "req-2").iterator(),
            timestamps = sequenceOf(1L, 2L, 9L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        client.setTurnStreamListener { _, _ -> }

        val error = org.junit.Assert.assertThrows(Exception::class.java) {
            client.submitText(4, "session-1", "conversation-1", "hello").get()
        }
        assertEquals(true, rootCause(error) is ZaraWireException)
        client.close()
    }

    @Test fun `listener is cleared when a new one replaces it`() {
        val dealer = ScriptedToolActivityDealer(
            responses = listOf(
                helloOk("hello-ok", "req-1", "session-1", 2),
                capabilityAck("caps-ok", "req-caps", "session-1", 3),
            )
        )
        val client = ZaraTextClientActor(
            dealerFactory = TextDealerFactory { dealer },
            requestIds = sequenceOf("req-1", "req-caps").iterator(),
            timestamps = sequenceOf(1L, 2L).iterator(),
        )
        client.connect(ServerProfile.create("tcp://zara.example:7731"), generation = 4).get()
        client.setTurnStreamListener { _, _ -> }
        client.setTurnStreamListener(null)
        client.close()
    }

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

private class ScriptedToolActivityDealer(responses: List<List<ByteArray>>) : TextDealer {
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
