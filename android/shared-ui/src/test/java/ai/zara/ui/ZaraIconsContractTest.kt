package ai.zara.ui

import ai.zara.ui.icon.ZaraIconPathData
import ai.zara.ui.icon.ZaraIconRegistry
import androidx.compose.ui.unit.dp
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class ZaraIconsContractTest {

    @Test fun `every registered icon builds a 24dp single-path vector`() {
        assertTrue("icon registry must not shrink", ZaraIconRegistry.size >= 30)
        ZaraIconRegistry.forEach { (name, vector) ->
            assertEquals("vector $name viewport width", 24f, vector.viewportWidth)
            assertEquals("vector $name viewport height", 24f, vector.viewportHeight)
            assertEquals("vector $name default width", 24.dp, vector.defaultWidth)
            assertEquals("vector $name keeps its identity", "Zara$name", vector.name)
        }
    }

    @Test fun `registry vectors and raw path data stay in parity`() {
        assertEquals(ZaraIconPathData.keys, ZaraIconRegistry.keys)
    }

    @Test fun `each semantic icon has distinct path data`() {
        val duplicates = ZaraIconPathData.entries
            .groupBy({ it.value }, { it.key })
            .filterValues { it.size > 1 }
        assertTrue("icons must not share path data: $duplicates", duplicates.isEmpty())
    }

    @Test fun `path data is non blank and bounded`() {
        ZaraIconPathData.forEach { (name, data) ->
            assertTrue("icon $name path data is blank", data.isNotBlank())
            assertTrue("icon $name path data exceeds bound", data.length <= 1_400)
        }
    }

    @Test fun `core surfaces have dedicated icons`() {
        val required = setOf(
            "Menu", "ChatBubble", "Code", "Heart", "VoiceOrb", "Folder", "Swap",
            "Clock", "Plugin", "Contrast", "Bolt", "Info", "Settings",
            "Send", "Stop", "Mic", "MicOff", "Waveform", "Keyboard", "Play", "Pause",
            "Thought", "Tool", "Hourglass", "AutoRenew", "CheckCircle", "Error", "PauseCircle",
            "ExpandMore", "ExpandLess", "Close", "Add", "Copy", "Check", "Warning",
            "Refresh", "Graph", "Terminal",
        )
        assertEquals(emptySet<String>(), required - ZaraIconRegistry.keys)
    }
}
