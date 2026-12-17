package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * ZARA/1 wire contract for per-chat pinning and skill selection
 * (milestone settings_providers_pages, slice 6). Mirrors the desktop
 * codec: conversation.pin/pin.fetch/skills and skill.catalog requests
 * with closed bodies, typed bounded receipts on the reply path.
 */
class ConversationPinWireCodecTest {

    @Test fun `conversation pin request carries provider, model, and the chat id`() {
        val pinned = ZaraTextCodec.encodeConversationPin(
            "req-1", "session-1", "conversation-1", "anthropic", "claude-x", 10L,
        )
        assertEquals(
            "{\"body\":{\"model\":\"claude-x\",\"provider\":\"anthropic\"},\"conversation_id\":\"conversation-1\"," +
                "\"id\":\"req-1\",\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":10," +
                "\"type\":\"conversation.pin\"}",
            pinned[1].decodeToString(),
        )
        val defaultModel = ZaraTextCodec.encodeConversationPin(
            "req-2", "session-1", "conversation-1", "ollama", null, 11L,
        )
        assertTrue(defaultModel[1].decodeToString().contains("\"body\":{\"provider\":\"ollama\"}"))
    }

    @Test fun `conversation pin rejects unsupported providers and bad chat ids`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeConversationPin("req-3", "session-1", "conversation-1", "zai", null, 12L)
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeConversationPin("req-4", "session-1", "", "ollama", null, 13L)
        }
    }

    @Test fun `pin fetch and skill catalog requests are session-scoped with closed bodies`() {
        assertEquals(
            "{\"body\":{},\"conversation_id\":\"conversation-1\",\"id\":\"req-5\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":14,\"type\":\"conversation.pin.fetch\"}",
            ZaraTextCodec.encodeConversationPinFetch("req-5", "session-1", "conversation-1", 14L)[1].decodeToString(),
        )
        assertEquals(
            "{\"body\":{},\"id\":\"req-6\",\"payload_count\":0,\"session_id\":\"session-1\"," +
                "\"timestamp_ns\":15,\"type\":\"skill.catalog\"}",
            ZaraTextCodec.encodeSkillCatalog("req-6", "session-1", 15L)[1].decodeToString(),
        )
    }

    @Test fun `conversation skills request carries the pinned names or inherits`() {
        val pinned = ZaraTextCodec.encodeConversationSkills(
            "req-7", "session-1", "conversation-1", listOf("research", "coding"), 16L,
        )
        assertEquals(
            "{\"body\":{\"skills\":[\"research\",\"coding\"]},\"conversation_id\":\"conversation-1\"," +
                "\"id\":\"req-7\",\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":16," +
                "\"type\":\"conversation.skills\"}",
            pinned[1].decodeToString(),
        )
        val inherit = ZaraTextCodec.encodeConversationSkills(
            "req-8", "session-1", "conversation-1", null, 17L,
        )
        assertTrue(inherit[1].decodeToString().contains("\"conversation_id\":\"conversation-1\""))
        assertTrue(inherit[1].decodeToString().contains("\"body\":{},"))
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeConversationSkills("req-9", "session-1", "conversation-1", emptyList(), 18L)
        }
    }

    @Test fun `conversation pinned receipt decodes the applied snapshot`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"applied\":true,\"conversation_id\":\"conversation-1\",\"endpoint\":\"\"," +
                    "\"error\":\"\",\"key_source\":\"env:ANTHROPIC_API_KEY\",\"model\":\"claude-x\"," +
                    "\"provider\":\"anthropic\"},\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":20,\"type\":\"conversation.pinned\"}",
            )
        )
        assertEquals(
            TextServerMessage.ConversationPinned(
                id = "ack-1", replyTo = "req-1", sessionId = "session-1",
                conversationId = "conversation-1", provider = "anthropic", model = "claude-x",
                endpoint = "", keySource = "env:ANTHROPIC_API_KEY", applied = true, error = "",
            ),
            receipt,
        )
    }

    @Test fun `pin snapshot receipt decodes the read-only model`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"conversation_id\":\"conversation-1\",\"endpoint\":\"https://api.openai.com/v1\"," +
                    "\"key_source\":\"config\",\"model\":\"gpt-4o\",\"provider\":\"openai\"}," +
                    "\"id\":\"ack-2\",\"payload_count\":0,\"reply_to\":\"req-5\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":21,\"type\":\"conversation.pin.snapshot\"}",
            )
        )
        assertEquals(
            TextServerMessage.ConversationPinSnapshot(
                id = "ack-2", replyTo = "req-5", sessionId = "session-1",
                conversationId = "conversation-1", provider = "openai", model = "gpt-4o",
                endpoint = "https://api.openai.com/v1", keySource = "config",
            ),
            receipt,
        )
    }

    @Test fun `skills receipt decodes pinned and inherit shapes`() {
        val pinned = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"applied\":true,\"conversation_id\":\"conversation-1\",\"error\":\"\"," +
                    "\"skills\":[\"research\"]},\"id\":\"ack-3\",\"payload_count\":0,\"reply_to\":\"req-7\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":22,\"type\":\"conversation.skills.accepted\"}",
            )
        )
        assertEquals(
            TextServerMessage.ConversationSkillsAccepted(
                id = "ack-3", replyTo = "req-7", sessionId = "session-1",
                conversationId = "conversation-1", skills = listOf("research"), applied = true, error = "",
            ),
            pinned,
        )
        val inherit = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"applied\":true,\"conversation_id\":\"conversation-1\",\"error\":\"\",\"skills\":[]}," +
                    "\"id\":\"ack-4\",\"payload_count\":0,\"reply_to\":\"req-8\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":23,\"type\":\"conversation.skills.accepted\"}",
            )
        )
        inherit as TextServerMessage.ConversationSkillsAccepted
        assertTrue(inherit.skills.isEmpty())
    }

    @Test fun `skill catalog completed decodes bounded entries`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"skills\":[{\"description\":\"deep research\",\"name\":\"research\"}," +
                    "{\"description\":\"\",\"name\":\"coding\"}]}," +
                    "\"id\":\"ack-5\",\"payload_count\":0,\"reply_to\":\"req-6\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":24,\"type\":\"skill.catalog.completed\"}",
            )
        )
        assertEquals(
            TextServerMessage.SkillCatalogCompleted(
                id = "ack-5", replyTo = "req-6", sessionId = "session-1",
                skills = listOf(
                    SkillCatalogEntryWire("research", "deep research"),
                    SkillCatalogEntryWire("coding", ""),
                ),
            ),
            receipt,
        )
    }

    @Test fun `receipts reject extra fields and missing correlation`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"applied\":true,\"conversation_id\":\"conversation-1\",\"endpoint\":\"\"," +
                        "\"error\":\"\",\"extra\":1,\"key_source\":\"\",\"model\":\"claude-x\"," +
                        "\"provider\":\"anthropic\"},\"id\":\"ack-6\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":25,\"type\":\"conversation.pinned\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"skills\":[]},\"conversation_id\":\"conversation-1\",\"id\":\"ack-7\"," +
                        "\"payload_count\":0,\"reply_to\":\"req-6\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":26,\"type\":\"skill.catalog.completed\"}",
                )
            )
        }
    }

    private fun frames(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())
}
