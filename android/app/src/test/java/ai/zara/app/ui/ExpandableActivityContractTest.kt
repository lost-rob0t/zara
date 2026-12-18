package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for issue #643: tool activity rows
 * expand individually — inputs above, output below, themed diff for file
 * edits — and thought rows expand to their full text. The desktop renderer
 * lands the mirror behavior on its own surface; the wire contract itself is
 * asserted by `t/test_desktop_mobile_parity.py`.
 */
class ExpandableActivityContractTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val activityState = File("src/main/java/ai/zara/app/ui/TurnActivityBlocks.kt").readText()

    private val activityRegion = zaraApp.substringAfter("private fun ActivityBlocks(")
        .substringBefore("private fun ChatErrorDetailsAction(")

    @Test fun `command rows toggle individually instead of a static label`() {
        assertTrue(activityRegion.contains("state.toggleRow(block)"))
        assertTrue(activityRegion.contains("state.isRowExpanded(block)"))
        assertTrue(activityRegion.contains("\"zara.activity.command-row\""))
        assertTrue(activityRegion.contains("\"zara.activity.thought-row\""))
    }

    @Test fun `expansion memory is hoisted outside the per-activity state recreation`() {
        // Mid-turn stream events recreate TurnActivityBlocksState; the memory
        // must be remembered independently so chip and row expansions survive.
        assertTrue(zaraApp.contains("remember { TurnActivityExpansionMemory() }"))
        assertTrue(zaraApp.contains("remember(activity) { TurnActivityBlocksState(activity, activityExpansionMemory) }"))
        assertTrue(activityState.contains("class TurnActivityExpansionMemory"))
        assertTrue(activityState.contains("\"command:${'$'}{kind.toolRunId}\""))
        assertTrue(activityState.contains("\"thought:${'$'}{block.ordinal}\""))
    }

    @Test fun `expanded command shows inputs above and output below`() {
        val detail = zaraApp.substringAfter("private fun ActivityBlockDetail(")
        val inputs = detail.indexOf("\"Inputs\"")
        val output = detail.indexOf("\"Output\"")
        assertTrue(inputs >= 0)
        assertTrue(output > inputs)
    }

    @Test fun `diff renders with zara theme tokens and no hardcoded colors`() {
        val diff = zaraApp.substringAfter("private fun ActivityDiff(")
            .substringBefore("private fun ChatErrorDetailsAction(")
        assertTrue(diff.contains("diffLineRole("))
        assertTrue(diff.contains("DiffLineRole.Addition -> tokens.success"))
        assertTrue(diff.contains("DiffLineRole.Deletion -> tokens.error"))
        assertTrue(diff.contains("DiffLineRole.Hunk -> tokens.warning"))
        assertTrue(diff.contains("diffRenderSlice("))
        assertTrue(diff.contains("\"zara.activity.diff\""))
        assertTrue(!Regex("Color\\(0x").containsMatchIn(diff))
    }

    @Test fun `truncated diffs disclose the withheld line count in a muted row`() {
        val diff = zaraApp.substringAfter("private fun ActivityDiff(")
            .substringBefore("private fun ChatErrorDetailsAction(")
        assertTrue(diff.contains("diffRenderSlice("))
        val withheldRow = diff.substringAfter("withheld?.let")
        assertTrue(withheldRow.contains("more lines"))
        assertTrue(withheldRow.contains("tokens.textMuted"))
        assertTrue(!Regex("Color\\(0x").containsMatchIn(withheldRow))
    }

    @Test fun `rows keep the command a11y pattern and add expand collapse semantics`() {
        assertTrue(
            activityRegion.contains(
                "\"Command ${'$'}{command.toolName} ${'$'}{command.state.name.lowercase()}\"",
            )
        )
        assertTrue(activityRegion.contains("if (expanded) \", collapse\" else \", expand\""))
        assertTrue(activityRegion.contains("onClickLabel = if (expanded) \"collapse\" else \"expand\""))
    }

    @Test fun `thought rows collapse to a bounded preview and expand to full text`() {
        assertTrue(activityState.contains("fun TurnActivityBlock.Kind.Thought.preview()"))
        assertTrue(activityState.contains("MAX_THOUGHT_PREVIEW_CHARS"))
        val detail = zaraApp.substringAfter("private fun ActivityBlockDetail(")
            .substringBefore("private fun ActivityDetailSection(")
        assertTrue(detail.contains("kind.text"))
    }
}
