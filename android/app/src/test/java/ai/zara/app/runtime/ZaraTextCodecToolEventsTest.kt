package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Test

class ZaraTextCodecToolEventsTest {

    private fun toolJson(type: String, body: String, seq: Long = 9) =
        "{\"body\":$body,\"conversation_id\":\"conversation-1\",\"id\":\"tool-1\",\"payload_count\":0,\"seq\":$seq,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"$type\"}"

    @Test fun `tool lifecycle events decode with correlation`() {
        val cases = listOf(
            "tool.queued" to "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
            "tool.started" to "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
            "tool.waiting" to "{\"kind\":\"approval\",\"prompt\":\"Allow shell?\",\"tool_run_id\":\"run-1\",\"tool_name\":\"run_shell\"}",
            "tool.completed" to "{\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
            "tool.completed" to "{\"success\":false,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
            "tool.failed" to "{\"reason\":\"timeout\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
            "tool.cancelled" to "{\"reason\":\"user\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
        )
        cases.forEach { (type, body) ->
            val message = ZaraTextCodec.decode(frames(toolJson(type, body)))
            val event = message as TextServerMessage.ToolEvent
            assertEquals(type, event.kind.wireType)
            assertEquals("run-1", event.toolRunId)
            assertEquals(
                TextServerMessage.ToolEvent(
                    id = "tool-1",
                    sessionId = "session-1",
                    conversationId = "conversation-1",
                    turnId = "turn-1",
                    sequence = 9,
                    kind = event.kind,
                    toolRunId = "run-1",
                    toolName = event.toolName,
                ),
                event,
            )
        }
    }

    @Test fun `tool event kind carries payload fields`() {
        val completed = ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(TextServerMessage.ToolEvent.Kind.Completed(success = true), completed.kind)

        val failed = ZaraTextCodec.decode(frames(toolJson("tool.failed", "{\"reason\":\"timeout\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(TextServerMessage.ToolEvent.Kind.Failed(reason = "timeout"), failed.kind)
        val cancelled = ZaraTextCodec.decode(frames(toolJson("tool.cancelled", "{\"reason\":\"user\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(TextServerMessage.ToolEvent.Kind.Cancelled(reason = "user"), cancelled.kind)

        val waiting = ZaraTextCodec.decode(frames(toolJson("tool.waiting", "{\"kind\":\"approval\",\"prompt\":\"Allow shell?\",\"tool_run_id\":\"run-1\",\"tool_name\":\"run_shell\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.WaitingForUser(kind = "approval", prompt = "Allow shell?"),
            waiting.kind,
        )

        assertEquals(TextServerMessage.ToolEvent.Kind.Queued, (ZaraTextCodec.decode(frames(toolJson("tool.queued", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}"))) as TextServerMessage.ToolEvent).kind)
        assertEquals(TextServerMessage.ToolEvent.Kind.Started(), (ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}"))) as TextServerMessage.ToolEvent).kind)
    }

    @Test fun `v3 tool results decode and stay bounded`() {
        val completed = ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"result\":\"found it\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Completed(success = true, result = "found it"),
            completed.kind,
        )

        val failed = ZaraTextCodec.decode(frames(toolJson("tool.failed", "{\"reason\":\"timeout\",\"result\":\"partial\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Failed(reason = "timeout", result = "partial"),
            failed.kind,
        )

        // A v2 daemon omits result entirely; the legacy shape still decodes.
        val legacy = ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Completed(success = true, result = ""),
            legacy.kind,
        )

        // The daemon caps results at MAX_TOOL_RESULT_CHARS (280); reject overflow.
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    toolJson(
                        "tool.completed",
                        "{\"result\":\"${"x".repeat(281)}\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
                    )
                )
            )
        }
    }

    @Test fun `tool events reject malformed envelopes and bodies`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web search\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_name\":\"web_search\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\",\"success\":\"yes\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.failed", "{\"reason\":\"boom\\u0007\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"${"x".repeat(129)}\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.waiting", "{\"kind\":\"other\",\"prompt\":\"x\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\",\"extra\":1}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames("{\"body\":{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"},\"id\":\"tool-1\",\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"tool.started\"}")
            )
        }
    }

    @Test fun `v4 tool started carries bounded inputs and completed carries bounded diff`() {
        val started = ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"inputs\":\"query=weather in tokyo\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Started(inputs = "query=weather in tokyo"),
            started.kind,
        )

        // A pre-v4 daemon omits inputs entirely; the legacy shape still decodes.
        val legacyStarted = ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(TextServerMessage.ToolEvent.Kind.Started(inputs = ""), legacyStarted.kind)

        val diff = "--- a/notes.org\n+++ b/notes.org\n@@ -1,2 +1,2 @@\n-old line\n+new line\n context"
        val completed = ZaraTextCodec.decode(
            frames(
                toolJson(
                    "tool.completed",
                    "{\"diff\":\"${diff.replace("\n", "\\n")}\",\"result\":\"notes.org updated\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"edit_file\"}",
                )
            )
        ) as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Completed(success = true, result = "notes.org updated", diff = diff),
            completed.kind,
        )

        // A v3 daemon never sends diff; the legacy shape still decodes.
        val legacyCompleted = ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"result\":\"found it\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
            as TextServerMessage.ToolEvent
        assertEquals(
            TextServerMessage.ToolEvent.Kind.Completed(success = true, result = "found it"),
            legacyCompleted.kind,
        )
    }

    @Test fun `v4 tool inputs and diff reject overflow and malformed values`() {
        // The daemon bounds inputs at MAX_TOOL_INPUTS_CHARS (1024); reject overflow.
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    toolJson(
                        "tool.started",
                        "{\"inputs\":\"${"x".repeat(1025)}\",\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}",
                    )
                )
            )
        }
        // The daemon bounds diffs at MAX_TOOL_DIFF_CHARS (4096); reject overflow.
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    toolJson(
                        "tool.completed",
                        "{\"diff\":\"${"x".repeat(4097)}\",\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"edit_file\"}",
                    )
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"inputs\":42,\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.completed", "{\"diff\":[],\"success\":true,\"tool_run_id\":\"run-1\",\"tool_name\":\"edit_file\"}")))
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(frames(toolJson("tool.started", "{\"tool_run_id\":\"run-1\",\"tool_name\":\"web_search\",\"extra\":1}")))
        }
    }

    @Test fun `assistant thought deltas decode with correlation (v3 vocabulary)`() {
        val message = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"text\":\"considering tool options\"},\"conversation_id\":\"conversation-1\",\"id\":\"thought-1\",\"payload_count\":0,\"seq\":2,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}"
            )
        )
        assertEquals(
            TextServerMessage.ThoughtDelta(
                id = "thought-1",
                sessionId = "session-1",
                conversationId = "conversation-1",
                turnId = "turn-1",
                sequence = 2,
                text = "considering tool options",
            ),
            message,
        )
    }

    @Test fun `assistant thought rejects malformed bodies`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames("{\"body\":{},\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}")
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames("{\"body\":{\"text\":7},\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}")
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames("{\"body\":{\"text\":\"ok\",\"extra\":1},\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"turn_id\":\"turn-1\",\"type\":\"assistant.thought\"}")
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames("{\"body\":{\"text\":\"ok\"},\"id\":\"thought-1\",\"payload_count\":0,\"seq\":1,\"session_id\":\"session-1\",\"timestamp_ns\":10,\"type\":\"assistant.thought\"}")
            )
        }
    }

    private fun frames(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())
}
