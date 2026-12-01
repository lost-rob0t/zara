package ai.zara.app.prolog

import ai.zara.app.accessibility.AccessibilityAutomationAdapter
import ai.zara.app.automation.AdbAutomationKey
import ai.zara.app.automation.AdbAutomationPort
import ai.zara.app.automation.AdbAutomationService
import ai.zara.app.automation.AdbAutomationServiceState
import ai.zara.app.automation.AdbSettingsNamespace
import ai.zara.app.control.AndroidControlAccess
import ai.zara.app.device.AppLauncher
import ai.zara.app.device.AppSearchAdapter
import ai.zara.app.device.AppSearchLauncher
import ai.zara.app.device.DeviceActionErrorCode
import ai.zara.app.device.DeviceActionResult
import ai.zara.app.device.OpenAppAdapter
import ai.zara.app.device.OpenUriAdapter
import ai.zara.app.device.UriLauncher
import ai.zara.app.device.WebSearchAdapter
import ai.zara.app.device.WebSearchLauncher
import ai.zara.app.runtime.LocalQueryResult
import org.junit.Assert.assertEquals
import org.junit.Test
import java.util.concurrent.CompletableFuture

class AndroidAutomationRunnerTest {
    @Test
    fun `youtube demo executes typed search without special access`() {
        val search = FakeSearchLauncher(setOf("youtube"))
        val runner = runner(
            result = "actions([app_search(youtube, 'psytrance')])",
            search = search,
            accessibilityGranted = false,
        )

        val outcome = runner.run("youtube_psytrance").get()

        assertEquals(
            AndroidAutomationResult.Completed(
                AndroidAutomationPlan(
                    "youtube_psytrance",
                    listOf(AndroidAutomationAction.SearchApp("youtube", "psytrance")),
                )
            ),
            outcome,
        )
        assertEquals(listOf("youtube" to "psytrance"), search.searches)
    }

    @Test
    fun `ADB plan executes only through typed port`() {
        val adb = FakeAdbPort()
        val runner = runner(
            result = "actions([adb_tap(100,200), adb_key(home)])",
            search = FakeSearchLauncher(emptySet()),
            accessibilityGranted = false,
            adb = adb,
        )

        val outcome = runner.run("adb_demo").get()

        assertEquals(
            AndroidAutomationResult.Completed(
                AndroidAutomationPlan(
                    "adb_demo",
                    listOf(
                        AndroidAutomationAction.AdbTap(100, 200),
                        AndroidAutomationAction.AdbKey(AdbAutomationKey.Home),
                    ),
                )
            ),
            outcome,
        )
        assertEquals(listOf("tap:100:200", "key:home"), adb.actions)
    }

    @Test
    fun `web search executes without special access`() {
        val webSearch = FakeWebSearchLauncher(setOf("chrome"))
        val runner = runner(
            result = "actions([web_search(chrome, 'zara project')])",
            search = FakeSearchLauncher(emptySet()),
            accessibilityGranted = false,
            webSearch = webSearch,
        )

        val outcome = runner.run("chrome_search_zara").get()

        assertEquals(
            AndroidAutomationResult.Completed(
                AndroidAutomationPlan(
                    "chrome_search_zara",
                    listOf(AndroidAutomationAction.WebSearch("chrome", "zara project")),
                )
            ),
            outcome,
        )
        assertEquals(
            listOf("chrome" to "https://www.google.com/search?q=zara%20project"),
            webSearch.opens,
        )
    }

    @Test
    fun `web search stops at first failing action`() {
        val webSearch = FakeWebSearchLauncher(emptySet())
        val runner = runner(
            result = "actions([web_search(chrome, 'zara project'), open_uri('https://example.com')])",
            search = FakeSearchLauncher(emptySet()),
            accessibilityGranted = false,
            webSearch = webSearch,
        )

        val outcome = runner.run("chrome_search_zara").get()

        val failed = outcome as AndroidAutomationResult.Failed
        assertEquals(0, failed.actionIndex)
        assertEquals(DeviceActionErrorCode.Unavailable, failed.error)
    }

    @Test
    fun `ADB system plan executes only through typed port`() {
        val adb = FakeAdbPort()
        val runner = runner(
            result = "actions([adb_settings_put(global, stay_on, \"1\"), adb_svc(wifi, disable)])",
            search = FakeSearchLauncher(emptySet()),
            accessibilityGranted = false,
            adb = adb,
        )

        val outcome = runner.run("system_demo").get()

        assertEquals(
            AndroidAutomationResult.Completed(
                AndroidAutomationPlan(
                    "system_demo",
                    listOf(
                        AndroidAutomationAction.AdbSettingsPut(
                            AdbSettingsNamespace.Global,
                            "stay_on",
                            "1",
                        ),
                        AndroidAutomationAction.AdbSvc(
                            AdbAutomationService.Wifi,
                            AdbAutomationServiceState.Disable,
                        ),
                    ),
                )
            ),
            outcome,
        )
        assertEquals(
            listOf("settings:global:stay_on:1", "svc:wifi:disable"),
            adb.actions,
        )
    }

    @Test
    fun `accessibility action stops and requests access before side effect`() {
        val runner = runner(
            result = "actions([ui_click(text('Play'))])",
            search = FakeSearchLauncher(emptySet()),
            accessibilityGranted = false,
        )

        val outcome = runner.run("click_play").get()
        val needsAccess = outcome as AndroidAutomationResult.NeedsAccess

        assertEquals(AndroidControlAccess.Accessibility, needsAccess.access)
        assertEquals(0, needsAccess.actionIndex)
    }

    private fun runner(
        result: String,
        search: FakeSearchLauncher,
        accessibilityGranted: Boolean,
        adb: AdbAutomationPort = FakeAdbPort(),
        webSearch: FakeWebSearchLauncher = FakeWebSearchLauncher(emptySet()),
    ): AndroidAutomationRunner = AndroidAutomationRunner(
        queryProlog = { query ->
            CompletableFuture.completedFuture(LocalQueryResult(query, listOf(result), 1))
        },
        openApp = OpenAppAdapter(FakeAppLauncher()),
        openUri = OpenUriAdapter(FakeUriLauncher()),
        appSearch = AppSearchAdapter(search),
        webSearch = WebSearchAdapter(webSearch),
        accessibility = AccessibilityAutomationAdapter(),
        adb = adb,
        accessGranted = { access -> access == AndroidControlAccess.Accessibility && accessibilityGranted },
    )

    private class FakeAdbPort : AdbAutomationPort {
        val actions = mutableListOf<String>()

        override fun isAvailable(): Boolean = true

        override fun tap(x: Int, y: Int): DeviceActionResult {
            actions += "tap:$x:$y"
            return DeviceActionResult.Completed
        }

        override fun settingsPut(
            namespace: AdbSettingsNamespace,
            key: String,
            value: String,
        ): DeviceActionResult {
            actions += "settings:${namespace.wire}:$key:$value"
            return DeviceActionResult.Completed
        }

        override fun svc(
            service: AdbAutomationService,
            state: AdbAutomationServiceState,
        ): DeviceActionResult {
            actions += "svc:${service.wire}:${state.wire}"
            return DeviceActionResult.Completed
        }

        override fun swipe(
            x1: Int,
            y1: Int,
            x2: Int,
            y2: Int,
            durationMs: Int,
        ): DeviceActionResult {
            actions += "swipe:$x1:$y1:$x2:$y2:$durationMs"
            return DeviceActionResult.Completed
        }

        override fun typeText(text: String): DeviceActionResult {
            actions += "text:$text"
            return DeviceActionResult.Completed
        }

        override fun key(key: AdbAutomationKey): DeviceActionResult {
            actions += "key:${key.name.lowercase()}"
            return DeviceActionResult.Completed
        }

        override fun wait(durationMs: Int): DeviceActionResult {
            actions += "wait:$durationMs"
            return DeviceActionResult.Completed
        }

        override fun screenshotPng(): Result<ByteArray> =
            Result.success(byteArrayOf(0x89.toByte(), 0x50, 0x4E, 0x47))
    }

    private class FakeAppLauncher : AppLauncher {
        override fun isAvailable(alias: String): Boolean = true
        override fun launch(alias: String) = Unit
    }

    private class FakeUriLauncher : UriLauncher {
        override fun isAvailable(): Boolean = true
        override fun open(uri: String) = Unit
    }

    private class FakeSearchLauncher(
        private val available: Set<String>,
    ) : AppSearchLauncher {
        val searches = mutableListOf<Pair<String, String>>()
        override fun isAvailable(alias: String): Boolean = alias in available
        override fun search(alias: String, query: String) {
            check(alias in available)
            searches += alias to query
        }
    }

    private class FakeWebSearchLauncher(
        private val available: Set<String>,
    ) : WebSearchLauncher {
        val opens = mutableListOf<Pair<String, String>>()
        override fun isAvailable(alias: String): Boolean = alias in available
        override fun open(alias: String, url: String) {
            check(alias in available)
            opens += alias to url
        }
    }
}
