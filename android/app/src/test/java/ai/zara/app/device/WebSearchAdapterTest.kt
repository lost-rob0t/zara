package ai.zara.app.device

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

class WebSearchAdapterTest {
    @Test
    fun `web search targets a reviewed browser alias only`() {
        val launcher = FakeLauncher(available = setOf("chrome", "browser"))
        val adapter = WebSearchAdapter(launcher)

        assertEquals(
            DeviceActionResult.Completed,
            adapter.execute(DeviceActionArguments.WebSearch("chrome", "zara project")),
        )
        assertEquals(listOf("chrome" to "https://www.google.com/search?q=zara%20project"), launcher.opens)
    }

    @Test
    fun `unreviewed unavailable and malformed arguments fail closed`() {
        val launcher = FakeLauncher(available = setOf("chrome"))
        val adapter = WebSearchAdapter(launcher)

        assertEquals(
            DeviceActionResult.Error(DeviceActionErrorCode.InvalidArguments),
            adapter.execute(DeviceActionArguments.WebSearch("tinder", "zara project")),
        )
        assertEquals(
            DeviceActionResult.Error(DeviceActionErrorCode.Unavailable),
            adapter.execute(DeviceActionArguments.WebSearch("browser", "zara project")),
        )
        assertEquals(
            DeviceActionResult.Error(DeviceActionErrorCode.InvalidArguments),
            adapter.execute(DeviceActionArguments.WebSearch("chrome", "  ")),
        )
        assertEquals(
            DeviceActionResult.Error(DeviceActionErrorCode.InvalidArguments),
            adapter.execute(DeviceActionArguments.WebSearch("chrome", "x".repeat(513))),
        )
        assertTrue(launcher.opens.isEmpty())
    }

    @Test
    fun `query is percent encoded and never executed`() {
        assertEquals(
            "https://www.google.com/search?q=zara%20%22project%22%20%26%20more",
            WebSearchAdapter.searchUrl("zara \"project\" & more"),
        )
        assertEquals(
            "https://www.google.com/search?q=zara%2Bproject",
            WebSearchAdapter.searchUrl("zara+project"),
        )
    }

    @Test
    fun `web search never requires platform special access`() {
        val adapter = WebSearchAdapter(FakeLauncher(available = setOf("chrome")))

        assertFalse(adapter.requiresSpecialAccess)
    }

    private class FakeLauncher(
        private val available: Set<String>,
    ) : WebSearchLauncher {
        val opens = mutableListOf<Pair<String, String>>()

        override fun isAvailable(alias: String): Boolean = alias in available

        override fun open(alias: String, url: String) {
            opens += alias to url
        }
    }
}
