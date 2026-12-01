package ai.zara.app.plugins

import ai.zara.app.runtime.ZaraTextCodec
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class PluginCatalogTest {
    private fun completedEnvelope(entries: String, truncated: Boolean = false): List<ByteArray> {
        val json = """
            {"type":"plugin.catalog.completed","id":"resp-1","reply_to":"req-1",
             "session_id":"session-1","timestamp_ns":1,"payload_count":0,
             "body":{"entries":$entries,"truncated":$truncated}}
        """.trimIndent()
        return listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())
    }

    @Test
    fun `wire catalog decodes typed entries with health and capabilities`() {
        val message = ZaraTextCodec.decode(
            completedEnvelope(
                """[{"name":"weather","version":"1.0","plugin_type":"service","source":"builtin",
                     "health":"ready","enabled":true,
                     "capabilities":["weather_lookup"],
                     "composable_capabilities":["weather_lookup"],
                     "config_key":"plugins.weather","diagnostic":""}]""",
            )
        ) as ai.zara.app.runtime.TextServerMessage.PluginCatalogCompleted

        assertEquals(1, message.entries.size)
        val weather = message.entries.single()
        assertEquals("weather", weather.name)
        assertEquals(PluginHealth.READY, weather.health)
        assertEquals("builtin", weather.source)
        assertEquals(listOf("weather_lookup"), weather.capabilities)
        assertEquals("plugins.weather", weather.configKey)
    }

    @Test
    fun `wire catalog rejects unknown entry fields structurally`() {
        try {
            ZaraTextCodec.decode(
                completedEnvelope(
                    """[{"name":"weather","health":"ready","enabled":true,
                         "token":"sk-secret-value"}]""",
                )
            )
            throw AssertionError("unknown entry fields must be rejected")
        } catch (expected: ai.zara.app.runtime.ZaraWireException) {
            assertTrue(expected.message!!.contains("invalid fields"))
        }
    }

    @Test
    fun `wire catalog rejects invalid health values`() {
        try {
            ZaraTextCodec.decode(
                completedEnvelope("""[{"name":"weather","health":"AUTHORIZED_ROOT","enabled":true}]""")
            )
            throw AssertionError("invalid health must be rejected")
        } catch (expected: ai.zara.app.runtime.ZaraWireException) {
            assertTrue(expected.message!!.contains("health"))
        }
    }

    @Test
    fun `wire catalog rejects oversized entry lists structurally`() {
        val entries = (0 until 300).joinToString(",") { index ->
            """{"name":"plugin-$index","version":"","plugin_type":"service","source":"user","health":"ready","enabled":true,"capabilities":[],"composable_capabilities":[],"config_key":"plugins.plugin-$index","diagnostic":""}"""
        }
        try {
            ZaraTextCodec.decode(completedEnvelope("[$entries]", truncated = true))
            throw AssertionError("oversized catalogs must be rejected")
        } catch (expected: ai.zara.app.runtime.ZaraWireException) {
            assertTrue(expected.message!!.contains("entry limit"))
        }

        val bounded = ZaraTextCodec.decode(
            completedEnvelope(
                """[{"name":"weather","version":"","plugin_type":"service","source":"user","health":"ready","enabled":true,"capabilities":[],"composable_capabilities":[],"config_key":"plugins.weather","diagnostic":""}]""",
                truncated = true,
            )
        ) as ai.zara.app.runtime.TextServerMessage.PluginCatalogCompleted
        assertTrue(bounded.truncated)
    }

    @Test
    fun `catalog state exposes bounded search without authority hints`() {
        val entries = listOf(
            PluginCatalogEntry(
                name = "weather", version = "1.0", pluginType = "service", source = "builtin",
                health = PluginHealth.READY, enabled = true,
                capabilities = listOf("weather_lookup"), composableCapabilities = emptyList(),
                configKey = "plugins.weather", diagnostic = "",
            ),
            PluginCatalogEntry(
                name = "discord", version = "2.0", pluginType = "service", source = "user",
                health = PluginHealth.DISABLED, enabled = false,
                capabilities = emptyList(), composableCapabilities = emptyList(),
                configKey = "plugins.discord", diagnostic = "",
            ),
        )
        val state = PluginCatalogState(
            origin = PluginCatalogOrigin.REMOTE,
            entries = entries,
            truncated = false,
            error = null,
        )

        assertEquals(listOf("discord"), state.query("disc").map { it.name })
        assertEquals(2, state.query(null).size)
        assertNull(state.error)
    }

    @Test
    fun `local-only runtime projects explicit unavailable state`() {
        val state = PluginCatalogState.localUnavailable()
        assertEquals(PluginCatalogOrigin.LOCAL_UNAVAILABLE, state.origin)
        assertEquals(0, state.entries.size)
        assertTrue(state.error!!.contains("desktop runtime", ignoreCase = true))
    }
}
