package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * ZARA/1 wire contract for the context meter + compaction control channel
 * (issue #618, desktop parity): `context.usage`, `context.compact`,
 * `context.compaction` requests and the three snapshot receipts they trigger.
 */
class ContextUsageWireCodecTest {

    private fun decodeOk(
        type: String,
        body: String,
        conversationId: String? = "conv-7",
    ): TextServerMessage.ContextUsage {
        val envelope = buildString {
            append("{\"type\":\"")
            append(type)
            append("\",\"id\":\"srv-1\",\"reply_to\":\"req-1\",\"session_id\":\"session-1\",")
            if (conversationId != null) {
                append("\"conversation_id\":\"")
                append(conversationId)
                append("\",")
            }
            append("\"timestamp_ns\":1,\"payload_count\":0,\"body\":")
            append(body)
            append("}")
        }
        val frames = listOf("ZARA/1".encodeToByteArray(), envelope.encodeToByteArray())
        return ZaraTextCodec.decode(frames) as TextServerMessage.ContextUsage
    }

    @Test fun `context usage fetch omits the body and carries session correlation`() {
        val frames = ZaraTextCodec.encodeContextUsage("req-1", "session-1", null, 10L)
        assertEquals(
            "{\"id\":\"req-1\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":10,\"type\":\"context.usage\"}",
            frames[1].decodeToString(),
        )
    }

    @Test fun `context usage fetch carries an optional conversation scope`() {
        val frames = ZaraTextCodec.encodeContextUsage("req-2", "session-1", "conv-7", 11L)
        val encoded = frames[1].decodeToString()
        assertTrue(encoded.contains("\"conversation_id\":\"conv-7\""))
        assertTrue(encoded.contains("\"type\":\"context.usage\""))
    }

    @Test fun `context compact requires a conversation id`() {
        val frames = ZaraTextCodec.encodeContextCompact("req-3", "session-1", "conv-7", 12L)
        val encoded = frames[1].decodeToString()
        assertTrue(encoded.contains("\"type\":\"context.compact\""))
        assertTrue(encoded.contains("\"conversation_id\":\"conv-7\""))
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeContextCompact("req-4", "session-1", "", 13L)
        }
    }

    @Test fun `context compaction toggle sends a boolean auto_compact body`() {
        val off = ZaraTextCodec.encodeContextCompaction("req-5", "session-1", false, 14L)
        assertEquals(
            "{\"body\":{\"auto_compact\":false},\"id\":\"req-5\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":14,\"type\":\"context.compaction\"}",
            off[1].decodeToString(),
        )
        val on = ZaraTextCodec.encodeContextCompaction("req-6", "session-1", true, 15L)
        assertTrue(on[1].decodeToString().contains("\"body\":{\"auto_compact\":true}"))
    }

    @Test fun `usage receipt decodes the bounded snapshot`() {
        val message = decodeOk(
            "context.usage.ok",
            body = "{\"active_conversation_id\":\"conv-7\",\"auto_compact\":true," +
                "\"auto_compact_threshold_pct\":50,\"budget_tokens\":8000," +
                "\"compaction_supported\":true,\"used_tokens\":1234}",
        )
        assertEquals("req-1", message.replyTo)
        assertEquals(1234L, message.snapshot.usedTokens)
        assertEquals(8000L, message.snapshot.budgetTokens)
        assertTrue(message.snapshot.autoCompact)
        assertEquals(50, message.snapshot.autoCompactThresholdPct)
        assertTrue(message.snapshot.compactionSupported)
        assertEquals("conv-7", message.snapshot.activeConversationId)
        assertNull(message.changed)
    }

    @Test fun `compacted receipt carries the change counts`() {
        val message = decodeOk(
            "context.compact.ok",
            body = "{\"active_conversation_id\":\"conv-7\",\"after_tokens\":1234," +
                "\"auto_compact\":true,\"auto_compact_threshold_pct\":50,\"before_tokens\":9000," +
                "\"budget_tokens\":8000,\"changed\":true,\"compaction_supported\":true," +
                "\"used_tokens\":1234}",
        )
        assertEquals(true, message.changed)
        assertEquals(9000L, message.beforeTokens)
        assertEquals(1234L, message.afterTokens)
    }

    @Test fun `projection runtime receipts stay honest`() {
        val message = decodeOk(
            "context.usage.ok",
            body = "{\"active_conversation_id\":\"\",\"auto_compact\":false," +
                "\"auto_compact_threshold_pct\":0,\"budget_tokens\":0," +
                "\"compaction_supported\":false,\"used_tokens\":0}",
            conversationId = null,
        )
        assertFalse(message.snapshot.compactionSupported)
        assertEquals(0L, message.snapshot.budgetTokens)
    }

    @Test fun `receipts reject unknown or malformed fields`() {
        assertThrows(ZaraWireException::class.java) {
            decodeOk(
                "context.usage.ok",
                body = "{\"active_conversation_id\":\"conv-7\",\"auto_compact\":true," +
                    "\"auto_compact_threshold_pct\":50,\"budget_tokens\":8000," +
                    "\"chaos\":true,\"compaction_supported\":true,\"used_tokens\":1234}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeOk(
                "context.usage.ok",
                body = "{\"active_conversation_id\":\"conv-7\",\"auto_compact\":true," +
                    "\"auto_compact_threshold_pct\":-1,\"budget_tokens\":8000," +
                    "\"compaction_supported\":true,\"used_tokens\":1234}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeOk(
                "context.usage.ok",
                body = "{\"active_conversation_id\":\"conv-7\",\"auto_compact\":true," +
                    "\"auto_compact_threshold_pct\":50,\"budget_tokens\":\"8000\"," +
                    "\"compaction_supported\":true,\"used_tokens\":1234}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeOk(
                "context.compact.ok",
                body = "{\"active_conversation_id\":\"conv-7\",\"auto_compact\":true," +
                    "\"auto_compact_threshold_pct\":50,\"budget_tokens\":8000," +
                    "\"compaction_supported\":true,\"used_tokens\":1234}",
            )
        }
    }

    @Test fun `usage snapshots are pure data`() {
        val snapshot = ContextUsageSnapshot(
            usedTokens = 10L,
            budgetTokens = 20L,
            autoCompact = true,
            autoCompactThresholdPct = 50,
            compactionSupported = true,
            activeConversationId = "conv-7",
        )
        assertEquals(snapshot, snapshot.copy())
        assertFalse(snapshot.copy(autoCompact = false) == snapshot)
    }
}
