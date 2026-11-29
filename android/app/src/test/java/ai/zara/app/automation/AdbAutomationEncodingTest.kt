package ai.zara.app.automation

import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class AdbAutomationEncodingTest {
    @Test
    fun `settings keys accept bounded lowercase dotted atoms`() {
        assertEquals("stay_on_while_plugged_in", AdbAutomationEncoding.settingsKey("stay_on_while_plugged_in"))
        assertEquals("wifi.sleep_policy", AdbAutomationEncoding.settingsKey("wifi.sleep_policy"))
    }

    @Test
    fun `settings keys reject uppercase dashes spaces and oversized atoms`() {
        listOf(
            "Bad-Key",
            "a b",
            "key;drop",
            "",
            "k".repeat(129),
        ).forEach { key ->
            val error = runCatching { AdbAutomationEncoding.settingsKey(key) }.exceptionOrNull()
            assertTrue("settings key must fail closed: '$key'", error is IllegalArgumentException)
        }
    }

    @Test
    fun `settings values accept shell-safe bounded text`() {
        assertEquals("1", AdbAutomationEncoding.settingsValue("1"))
        assertEquals("a.b:c/d+e-f", AdbAutomationEncoding.settingsValue("a.b:c/d+e-f"))
    }

    @Test
    fun `settings values reject shell-sensitive characters`() {
        listOf(
            "a;b",
            "a b",
            "a\$b",
            "a`b`",
            "a'b",
            "\"quoted\"",
            "a|b",
            "",
            "v".repeat(513),
        ).forEach { value ->
            val error = runCatching { AdbAutomationEncoding.settingsValue(value) }.exceptionOrNull()
            assertTrue("settings value must fail closed: '$value'", error is IllegalArgumentException)
        }
    }

    @Test
    fun `input text encoding preserves the shipped space escaping`() {
        assertEquals("hello%sworld", AdbAutomationEncoding.encodeInputText("hello world"))
    }
}
