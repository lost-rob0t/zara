package ai.zara.app.ui

import ai.zara.app.conversations.TurnActivityBlock
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class TurnActivityBlocksTest {

    @Test fun `collapsed state shows only the summary chip`() {
        val blocks = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
        )
        val state = TurnActivityBlocksState(blocks)

        assertEquals("1 thought · 1 command ran", state.chipLabel)
        assertFalse(state.expanded)
        assertTrue(state.visibleBlocks.isEmpty())
    }

    @Test fun `turns without activity show no chip at all`() {
        val state = TurnActivityBlocksState(emptyList())
        assertNull(state.chipLabel)
        assertFalse(state.hasActivity)
    }

    @Test fun `expanding reveals every block in ordinal order`() {
        val blocks = listOf(
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-2", "run_shell", TurnActivityBlock.CommandState.Failed, "timeout")),
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
        )
        val state = TurnActivityBlocksState(blocks)

        state.toggle()
        assertTrue(state.expanded)
        assertEquals(listOf(0, 1), state.visibleBlocks.map { it.ordinal })
    }

    @Test fun `command states map to distinct state icons`() {
        val icons = TurnActivityBlock.CommandState.entries.associateWith { state -> state.icon() }
        assertEquals(
            "every command state must have its own icon",
            icons.size,
            icons.values.toSet().size,
        )
        assertTrue(icons[TurnActivityBlock.CommandState.Running] != icons[TurnActivityBlock.CommandState.Waiting])
    }

    @Test fun `thoughts and commands use different icons`() {
        assertTrue(
            TurnActivityBlock.Kind.Thought("x").icon() != TurnActivityBlock.Kind.Command(
                "r", "n", TurnActivityBlock.CommandState.Running,
            ).icon(),
        )
    }

    @Test fun `zara interpret command renders a humanized label in terminal states`() {
        val succeeded = TurnActivityBlock.Kind.Command(
            "run-interpret",
            "zara-interpret",
            TurnActivityBlock.CommandState.Succeeded,
            "complete, conversation:greet",
        )
        assertEquals("Zara Interpret", succeeded.humanizedToolName)
        assertEquals("Zara Interpret", succeeded.label())

        val failed = TurnActivityBlock.Kind.Command(
            "run-interpret",
            "zara-interpret",
            TurnActivityBlock.CommandState.Failed,
            null,
        )
        assertEquals("Zara Interpret — failed", failed.label())
    }

    @Test fun `subagent runs carry lifecycle wording per state`() {
        fun subagent(
            state: TurnActivityBlock.CommandState,
            detail: String? = null,
        ) = TurnActivityBlock.Kind.Command("run-sub", "subagent", state, detail)

        assertEquals("Subagent queued", subagent(TurnActivityBlock.CommandState.Queued).label())
        assertEquals("Subagent running", subagent(TurnActivityBlock.CommandState.Running).label())
        assertEquals("Subagent completed", subagent(TurnActivityBlock.CommandState.Succeeded).label())
        assertEquals("Subagent failed — boom", subagent(TurnActivityBlock.CommandState.Failed, "boom").label())
        assertEquals("Subagent failed", subagent(TurnActivityBlock.CommandState.Failed).label())
        assertEquals("Subagent cancelled", subagent(TurnActivityBlock.CommandState.Cancelled).label())
    }

    @Test fun `rows expand and collapse independently`() {
        val blocks = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
        )
        val state = TurnActivityBlocksState(blocks)
        state.toggle()

        assertFalse(state.isRowExpanded(blocks[0]))
        state.toggleRow(blocks[0])
        assertTrue(state.isRowExpanded(blocks[0]))
        assertFalse(state.isRowExpanded(blocks[1]))
        state.toggleRow(blocks[1])
        assertTrue(state.isRowExpanded(blocks[0]))
        assertTrue(state.isRowExpanded(blocks[1]))
        state.toggleRow(blocks[0])
        assertFalse(state.isRowExpanded(blocks[0]))
        assertTrue(state.isRowExpanded(blocks[1]))
    }

    @Test fun `recreated state with the same expansion memory keeps chip and row expansions`() {
        val memory = TurnActivityExpansionMemory()
        val blocks = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running)),
        )
        val state = TurnActivityBlocksState(blocks, memory)
        state.toggle()
        state.toggleRow(blocks[0])
        state.toggleRow(blocks[1])

        // Mid-turn stream events rebuild the state for every activity list;
        // the recreated state must keep the chip and individually expanded rows.
        val rebuilt = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
            TurnActivityBlock(2, TurnActivityBlock.Kind.Thought("new burst")),
        )
        val recreated = TurnActivityBlocksState(rebuilt, memory)
        assertTrue(recreated.expanded)
        assertTrue(recreated.isRowExpanded(rebuilt[0]))
        assertTrue(recreated.isRowExpanded(rebuilt[1]))
        assertFalse(recreated.isRowExpanded(rebuilt[2]))
    }

    @Test fun `command row expansion identity is the tool run id`() {
        val memory = TurnActivityExpansionMemory()
        val before = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running)),
        )
        val state = TurnActivityBlocksState(before, memory)
        state.toggleRow(before[0])
        assertTrue(state.isRowExpanded(before[0]))

        val after = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-2", "run_shell", TurnActivityBlock.CommandState.Running)),
        )
        val recreated = TurnActivityBlocksState(after, memory)
        assertTrue(recreated.isRowExpanded(after[0]))
        assertFalse(recreated.isRowExpanded(after[1]))
    }

    @Test fun `states without a shared memory start collapsed`() {
        val blocks = listOf(TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")))
        val state = TurnActivityBlocksState(blocks)
        state.toggle()
        state.toggleRow(blocks[0])

        val recreated = TurnActivityBlocksState(blocks)
        assertFalse(recreated.expanded)
        assertFalse(recreated.isRowExpanded(blocks[0]))
    }

    @Test fun `long thoughts collapse to a bounded preview and expand to full text`() {
        val text = "x".repeat(500)
        val thought = TurnActivityBlock.Kind.Thought(text)

        val preview = thought.preview()
        assertTrue(preview.length <= MAX_THOUGHT_PREVIEW_CHARS + 1)
        assertTrue(preview.endsWith("…"))
        assertEquals(text, thought.label())
    }

    @Test fun `short thoughts show their full text as preview`() {
        assertEquals("Looking", TurnActivityBlock.Kind.Thought("Looking").preview())
    }

    @Test fun `diff lines classify into themed roles`() {
        assertEquals(DiffLineRole.Meta, diffLineRole("--- a/notes.org"))
        assertEquals(DiffLineRole.Meta, diffLineRole("+++ b/notes.org"))
        assertEquals(DiffLineRole.Hunk, diffLineRole("@@ -1,2 +1,2 @@"))
        assertEquals(DiffLineRole.Addition, diffLineRole("+new line"))
        assertEquals(DiffLineRole.Deletion, diffLineRole("-old line"))
        assertEquals(DiffLineRole.Context, diffLineRole(" context"))
        assertEquals(DiffLineRole.Context, diffLineRole(""))
    }

    @Test fun `diff slice withholds lines only past the render cap`() {
        val (rendered, withheld) =
            diffRenderSlice((1..MAX_DIFF_RENDER_LINES).joinToString("\n") { "+line $it" })
        assertEquals(MAX_DIFF_RENDER_LINES, rendered.size)
        assertNull(withheld)

        val (truncated, remaining) =
            diffRenderSlice((1..(MAX_DIFF_RENDER_LINES + 7)).joinToString("\n") { "+line $it" })
        assertEquals(MAX_DIFF_RENDER_LINES, truncated.size)
        assertEquals(7, remaining)

        assertNull(diffRenderSlice("").second)
    }
}
