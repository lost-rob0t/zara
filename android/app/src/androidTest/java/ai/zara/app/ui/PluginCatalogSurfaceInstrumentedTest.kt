package ai.zara.app.ui

import ai.zara.app.MainActivity
import android.content.Intent
import android.os.SystemClock
import android.view.accessibility.AccessibilityNodeInfo
import androidx.test.platform.app.InstrumentationRegistry
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Emulator-level contract for the Plugins surface (issue #655).
 *
 * Drives the real installed app into the Plugins route through the actual
 * drawer and asserts the honest states: the gated placeholder must be gone
 * and an emulator with no paired desktop must never pretend a local plugin
 * loader exists.
 */
class PluginCatalogSurfaceInstrumentedTest {
    @Test
    fun pluginsRouteRendersHonestStatesWithoutGatedPlaceholder() {
        val instrumentation = InstrumentationRegistry.getInstrumentation()
        val context = instrumentation.targetContext
        context.startActivity(
            Intent(context, MainActivity::class.java).addFlags(Intent.FLAG_ACTIVITY_NEW_TASK)
        )
        val automation = instrumentation.uiAutomation
        val deadline = SystemClock.uptimeMillis() + 30_000

        // A fresh install legitimately opens the versioned changelog before
        // Chat, and on recent Android releases that dialog owns the active
        // accessibility window, hiding the drawer control. Dismiss it when it
        // is up; every later assertion below is unchanged.
        var changelogDismissed = false
        while (SystemClock.uptimeMillis() < deadline && !changelogDismissed) {
            val root = automation.rootInActiveWindow
            val menu = root?.let { find(it, "Open navigation menu") }
            val continueButton = root?.let { find(it, "Continue") }
            if (menu != null) {
                changelogDismissed = true
            } else if (continueButton != null) {
                clickable(continueButton).performAction(AccessibilityNodeInfo.ACTION_CLICK)
                SystemClock.sleep(500)
            } else {
                SystemClock.sleep(500)
            }
        }
        assertTrue("Changelog did not settle before the drawer probe", changelogDismissed)

        // Open the navigation drawer from the compact top bar.
        var opened = false
        while (SystemClock.uptimeMillis() < deadline && !opened) {
            val root = automation.rootInActiveWindow
            val menu = root?.let { find(it, "Open navigation menu") }
            if (menu != null) {
                opened = clickable(menu).performAction(AccessibilityNodeInfo.ACTION_CLICK)
            }
            if (!opened) SystemClock.sleep(500)
        }
        assertTrue("Drawer menu control was not reachable", opened)

        // Navigate to the Plugins route: drawer -> Settings overview -> scroll
        // the EXTENSIONS section into view -> its "Plugins" row.
        var navigated = false
        while (SystemClock.uptimeMillis() < deadline && !navigated) {
            val root = automation.rootInActiveWindow
            val plugins = root?.let { find(it, "Plugins") }
            val runtimeRow = root?.let { find(it, "Runtime & local AI") }
            val drawerOpen = root?.let { find(it, "Navigation drawer open") }
            val menuButton = root?.let { find(it, "Open navigation menu") }
            when {
                plugins != null ->
                    navigated = clickable(plugins).performAction(AccessibilityNodeInfo.ACTION_CLICK)
                drawerOpen != null -> {
                    val settings = root?.let { find(it, "Settings") }
                    if (settings != null) {
                        clickable(settings).performAction(AccessibilityNodeInfo.ACTION_CLICK)
                    }
                }
                runtimeRow != null -> scrollForward(root)
                menuButton != null ->
                    clickable(menuButton).performAction(AccessibilityNodeInfo.ACTION_CLICK)
            }
            if (!navigated) SystemClock.sleep(500)
        }
        assertTrue("Plugins route was not reachable from the drawer", navigated)

        // The surface must render a real state, never the gated placeholder.
        var surfaceText: String? = null
        while (SystemClock.uptimeMillis() < deadline && surfaceText == null) {
            val root = automation.rootInActiveWindow
            val text = root?.let { collectText(it) }.orEmpty()
            if (text.contains("PLUGIN CATALOG") || text.contains("PLUGIN RUNTIME")) {
                surfaceText = text
            } else {
                SystemClock.sleep(500)
            }
        }
        assertNotNull("Plugins surface did not render its real states", surfaceText)
        val rendered = surfaceText!!
        assertNull(
            "Gated placeholder must not survive the Plugins implementation",
            rendered.takeIf { it.contains("NOT YET WIRED") },
        )
        assertTrue(
            "Unloaded catalog must stay honest about the desktop runtime or load state",
            rendered.contains("desktop runtime") ||
                rendered.contains("not loaded yet") ||
                rendered.contains("Loading plugin catalog") ||
                rendered.contains("INSTALLED PLUGINS"),
        )
    }

    private fun scrollForward(node: AccessibilityNodeInfo): Boolean {
        if (node.isScrollable) return node.performAction(AccessibilityNodeInfo.ACTION_SCROLL_FORWARD)
        for (index in 0 until node.childCount) {
            if (scrollForward(node.getChild(index))) return true
        }
        return false
    }

    private fun clickable(node: AccessibilityNodeInfo): AccessibilityNodeInfo {
        var action: AccessibilityNodeInfo? = node
        repeat(8) {
            if (action?.isClickable != true) action = action?.parent
        }
        return action ?: node
    }

    private fun collectText(node: AccessibilityNodeInfo?): String {
        if (node == null) return ""
        val parts = mutableListOf<String>()
        node.text?.let { parts.add(it.toString()) }
        node.contentDescription?.let { parts.add(it.toString()) }
        for (index in 0 until node.childCount) parts.add(collectText(node.getChild(index)))
        return parts.joinToString("\n")
    }

    private fun find(node: AccessibilityNodeInfo?, text: String): AccessibilityNodeInfo? {
        if (node == null) return null
        if (node.text?.toString() == text || node.contentDescription?.toString() == text) return node
        for (index in 0 until node.childCount) find(node.getChild(index), text)?.let { return it }
        return null
    }
}
