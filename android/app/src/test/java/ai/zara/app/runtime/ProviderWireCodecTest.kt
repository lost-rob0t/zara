package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * ZARA/1 wire contract for the provider gadget (issue #619):
 * `provider.catalog` request/reply and `provider.select` request/reply,
 * bounded and validated against the mirrored provider vocabulary.
 */
class ProviderWireCodecTest {

    @Test fun `provider catalog request sends an empty session-scoped body`() {
        val frames = ZaraTextCodec.encodeProviderCatalog("req-1", "session-1", 10L)
        assertEquals(
            "{\"body\":{},\"id\":\"req-1\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":10,\"type\":\"provider.catalog\"}",
            frames[1].decodeToString(),
        )
    }

    @Test fun `provider select sends the provider and optional model`() {
        val withModel = ZaraTextCodec.encodeProviderSelect("req-2", "session-1", "openai", "gpt-4o", 11L)
        assertEquals(
            "{\"body\":{\"model\":\"gpt-4o\",\"provider\":\"openai\"},\"id\":\"req-2\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":11,\"type\":\"provider.select\"}",
            withModel[1].decodeToString(),
        )
        val defaultModel = ZaraTextCodec.encodeProviderSelect("req-3", "session-1", "ollama", null, 12L)
        assertTrue(defaultModel[1].decodeToString().contains("\"body\":{\"provider\":\"ollama\"}"))
    }

    @Test fun `provider select rejects unsupported providers and oversized models`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeProviderSelect("req-4", "session-1", "zai", null, 13L)
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeProviderSelect("req-5", "session-1", "openai", "x".repeat(200), 14L)
        }
    }

    @Test fun `provider selected decodes applied selection with reply correlation`() {
        val selected = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"applied\":true,\"error\":\"\",\"model\":\"gpt-4o\",\"provider\":\"openai\"}," +
                    "\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-2\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":20,\"type\":\"provider.selected\"}",
            )
        )
        assertEquals(
            TextServerMessage.ProviderSelected(
                id = "ack-1", replyTo = "req-2", sessionId = "session-1",
                provider = "openai", model = "gpt-4o", applied = true, error = "",
            ),
            selected,
        )
    }

    @Test fun `provider selected decodes credential failure with the daemon message`() {
        val selected = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"applied\":false,\"error\":\"ANTHROPIC_API_KEY is not set\"," +
                    "\"model\":\"\",\"provider\":\"anthropic\"}," +
                    "\"id\":\"ack-2\",\"payload_count\":0,\"reply_to\":\"req-6\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":21,\"type\":\"provider.selected\"}",
            )
        )
        selected as TextServerMessage.ProviderSelected
        assertTrue(!selected.applied)
        assertEquals("ANTHROPIC_API_KEY is not set", selected.error)
    }

    @Test fun `provider selected rejects unknown providers and missing fields`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"applied\":true,\"error\":\"\",\"model\":\"x\",\"provider\":\"zai\"}," +
                        "\"id\":\"ack-3\",\"payload_count\":0,\"reply_to\":\"req-7\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":22,\"type\":\"provider.selected\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"applied\":true,\"error\":\"\",\"model\":\"x\"}," +
                        "\"id\":\"ack-4\",\"payload_count\":0,\"reply_to\":\"req-8\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":23,\"type\":\"provider.selected\"}",
                )
            )
        }
    }

    @Test fun `provider catalog completed decodes bounded entries and active selection`() {
        val completed = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"active\":{\"model\":\"llama3.2\",\"provider\":\"ollama\"}," +
                    "\"providers\":[{\"id\":\"ollama\",\"models\":[\"llama3.2\",\"qwen2.5\"],\"requires_key\":false}," +
                    "{\"id\":\"openai\",\"models\":[\"gpt-4o\"],\"requires_key\":true}]}," +
                    "\"id\":\"ack-5\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":24,\"type\":\"provider.catalog.completed\"}",
            )
        )
        assertEquals(
            TextServerMessage.ProviderCatalogCompleted(
                id = "ack-5",
                replyTo = "req-1",
                sessionId = "session-1",
                providers = listOf(
                    ProviderCatalogEntryWire("ollama", false, listOf("llama3.2", "qwen2.5")),
                    ProviderCatalogEntryWire("openai", true, listOf("gpt-4o")),
                ),
                active = ActiveProviderSelection("ollama", "llama3.2"),
            ),
            completed,
        )
    }

    @Test fun `provider catalog completed rejects duplicate or mismatched entries`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"active\":null,\"providers\":[" +
                        "{\"id\":\"ollama\",\"models\":[\"llama3.2\"],\"requires_key\":false}," +
                        "{\"id\":\"ollama\",\"models\":[\"qwen2.5\"],\"requires_key\":false}]}," +
                        "\"id\":\"ack-6\",\"payload_count\":0,\"reply_to\":\"req-9\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":25,\"type\":\"provider.catalog.completed\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"active\":null,\"providers\":[" +
                        "{\"id\":\"openai\",\"models\":[\"gpt-4o\"],\"requires_key\":false}]}," +
                        "\"id\":\"ack-7\",\"payload_count\":0,\"reply_to\":\"req-10\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":26,\"type\":\"provider.catalog.completed\"}",
                )
            )
        }
    }

    private fun frames(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())
}
