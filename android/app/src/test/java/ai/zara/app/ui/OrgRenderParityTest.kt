package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for chat Org rendering: assistant
 * messages parse into Org blocks, tables render as real tables, src blocks
 * render highlighted with a copy affordance, and message bodies never
 * scroll vertically. Mirrors `t/test_desktop_org_render.py` (#441).
 */
class OrgRenderParityTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val orgMarkup = File("src/main/java/ai/zara/app/ui/OrgMarkup.kt").readText()
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()

    private val assistantMessage = zaraApp.substringAfter("private fun AssistantMessage(")
        .substringBefore("private fun ActivityBlocks(")

    @Test fun `assistant message wires the org renderer`() {
        assertTrue(assistantMessage.contains("parseOrgDocument(text)"))
        assertTrue(assistantMessage.contains("OrgDocument("))
        assertTrue(assistantMessage.contains("onCopyCodeSnippet"))
    }

    @Test fun `org renderer parses tables headers and code blocks`() {
        assertTrue(orgMarkup.contains("data class Table(val header: List<String>, val rows: List<List<String>>)"))
        assertTrue(orgMarkup.contains("data class Code(val language: String, val code: String)"))
        assertTrue(orgMarkup.contains("ORG_SEPARATOR_CELL"))
        assertTrue(orgMarkup.contains("fun parseOrgDocument(text: String): List<OrgNode>"))
    }

    @Test fun `table composable exists with header and body rows`() {
        assertTrue(orgMarkup.contains("private fun OrgTable("))
        assertTrue(orgMarkup.contains("FontWeight.Bold"))
    }

    @Test fun `code blocks carry a copy affordance with content description`() {
        assertTrue(orgMarkup.contains("contentDescription = \"Copy code\""))
        assertTrue(orgMarkup.contains("onCopyCodeSnippet(node.code)"))
        assertTrue(mainActivity.contains("private fun copyCodeSnippet(code: String): Boolean"))
        assertTrue(mainActivity.contains("onCopyCodeSnippet = ::copyCodeSnippet"))
    }

    @Test fun `clipboard wiring mirrors the error-details callback pattern`() {
        assertTrue(mainActivity.contains("private fun copyChatErrorDetails(details: String): Boolean"))
        assertTrue(mainActivity.contains("ClipboardManager::class.java"))
    }

    @Test fun `code blocks scroll horizontally only`() {
        assertTrue(orgMarkup.contains("horizontalScroll(rememberScrollState())"))
    }

    @Test fun `message body composables never scroll vertically`() {
        assertFalse(assistantMessage.contains("verticalScroll"))
        val document = orgMarkup.substringAfter("fun OrgDocument(")
            .substringBefore("private fun OrgHeading(")
        assertFalse(document.contains("verticalScroll"))
    }

    @Test fun `syntax coloring is deterministic keyword based`() {
        assertTrue(orgMarkup.contains("fun tokenizeOrgCode(code: String, language: String)"))
        assertTrue(orgMarkup.contains("\"python\" to setOf("))
        assertTrue(orgMarkup.contains("\"kotlin\" to setOf("))
        assertTrue(orgMarkup.contains("\"bash\" to setOf("))
        assertTrue(orgMarkup.contains("\"json\" to setOf("))
        assertTrue(orgMarkup.contains("\"org\" to setOf("))
    }
}
