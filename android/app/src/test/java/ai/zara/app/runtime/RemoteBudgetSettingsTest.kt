package ai.zara.app.runtime

import ai.zara.app.prolog.PrologSource
import ai.zara.app.prolog.PrologWorkspace
import java.io.File
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Rule
import org.junit.Test
import org.junit.rules.TemporaryFolder

class RemoteBudgetSettingsTest {

    @get:Rule
    val temp = TemporaryFolder()

    @Test fun `defaults carry the actor budget constants`() {
        assertEquals(
            RemoteBudgetSettings(
                ZaraTextClientActor.DEFAULT_REQUEST_TIMEOUT_MILLIS,
                ZaraTextClientActor.DEFAULT_TURN_EVENT_TIMEOUT_MILLIS,
            ),
            RemoteBudgetSettings.DEFAULTS,
        )
    }

    @Test fun `prolog source round trips through parse`() {
        val settings = RemoteBudgetSettings(requestTimeoutMillis = 22_500, turnWaitMillis = 120_000)
        assertEquals(settings, RemoteBudgetSettings.parse(settings.toPrologSource()))
    }

    @Test fun `parse rejects malformed or incomplete sources`() {
        assertNull(RemoteBudgetSettings.parse(""))
        assertNull(RemoteBudgetSettings.parse("remote_request_timeout_ms(15000)."))
        assertNull(RemoteBudgetSettings.parse("remote_turn_wait_ms(60000)."))
        assertNull(
            RemoteBudgetSettings.parse(
                "remote_request_timeout_ms(abc).\nremote_turn_wait_ms(60000).\n",
            )
        )
        assertNull(
            RemoteBudgetSettings.parse(
                "remote_request_timeout_ms(0).\nremote_turn_wait_ms(60000).\n",
            )
        )
    }

    @Test fun `settings reject non positive budgets`() {
        assertThrows(IllegalArgumentException::class.java) {
            RemoteBudgetSettings(0, 60_000)
        }
        assertThrows(IllegalArgumentException::class.java) {
            RemoteBudgetSettings(15_000, -1)
        }
    }

    @Test fun `workspace round trip persists the managed source`() {
        val workspace = PrologWorkspace(File(temp.root, "prolog-workspace"))
        assertNull(RemoteBudgetSettings.fromWorkspace(workspace))

        val saved = RemoteBudgetSettings(18_000, 75_000).saveTo(workspace)

        assertEquals(PrologSource(RemoteBudgetSettings.SOURCE_NAME, saved.toPrologSource()), workspace.readSource(RemoteBudgetSettings.SOURCE_NAME))
        assertEquals(saved, RemoteBudgetSettings.fromWorkspace(workspace))
        val source = workspace.readSource(RemoteBudgetSettings.SOURCE_NAME).text
        assertTrue(source.contains("remote_request_timeout_ms(18000)."))
        assertTrue(source.contains("remote_turn_wait_ms(75000)."))
    }
}
