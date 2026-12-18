package ai.zara.app.conversations

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class TurnActivityTrackerTest {

    @Test fun `deltas between tool runs close into thought blocks`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Delta("Let me look that up"))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        tracker.observe(TurnActivityEvent.Delta("Found it, summarizing"))

        val blocks = tracker.blocks()
        assertEquals(2, blocks.size)
        assertEquals(TurnActivityBlock.Kind.Thought("Let me look that up"), blocks[0].kind)
        assertEquals(
            TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running),
            blocks[1].kind,
        )
        assertEquals("Let me look that upFound it, summarizing", tracker.streamingText())
    }

    @Test fun `tool transitions update the same command block in place`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.ToolQueued("run-1", "web_search"))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        tracker.observe(TurnActivityEvent.ToolQueued("run-2", "run_shell"))
        tracker.observe(TurnActivityEvent.ToolWaiting("run-2", "run_shell", "Allow shell?"))
        tracker.observe(TurnActivityEvent.ToolCompleted("run-2", "run_shell", success = true))
        tracker.observe(TurnActivityEvent.ToolFailed("run-1", "web_search", "timeout"))

        val blocks = tracker.blocks()
        assertEquals(2, blocks.size)
        assertEquals(
            TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Failed, "timeout"),
            blocks[0].kind,
        )
        assertEquals(
            TurnActivityBlock.Kind.Command("run-2", "run_shell", TurnActivityBlock.CommandState.Succeeded),
            blocks[1].kind,
        )
    }

    @Test fun `cancelled command carries its reason`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        tracker.observe(TurnActivityEvent.ToolCancelled("run-1", "web_search", "user"))
        assertEquals(
            TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Cancelled, "user"),
            tracker.blocks().single().kind,
        )
    }

    @Test fun `blank segments never become thoughts`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Delta("   "))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        assertEquals(1, tracker.blocks().size)
    }

    @Test fun `summary counts both kinds with singular forms`() {
        assertEquals(null, TurnActivityTracker.summary(emptyList()))
        assertEquals("1 command ran", TurnActivityTracker.summary(listOf(commandBlock())))
        assertEquals("2 thoughts", TurnActivityTracker.summary(listOf(thoughtBlock("a"), thoughtBlock("b"))))
        assertEquals(
            "2 thoughts · 3 commands ran",
            TurnActivityTracker.summary(
                listOf(thoughtBlock("a"), thoughtBlock("b"), commandBlock(), commandBlock(), commandBlock()),
            ),
        )
        assertEquals(
            "1 thought · 1 command ran",
            TurnActivityTracker.summary(listOf(thoughtBlock("a"), commandBlock())),
        )
    }

    @Test fun `blocks are capped and never grow unbounded`() {
        val tracker = TurnActivityTracker()
        repeat(TurnActivityTracker.MAX_BLOCKS + 10) { index ->
            tracker.observe(TurnActivityEvent.Delta("thought $index"))
            tracker.observe(TurnActivityEvent.ToolStarted("run-$index", "web_search"))
        }
        assertEquals(TurnActivityTracker.MAX_BLOCKS, tracker.blocks().size)
    }

    @Test fun `thought text is bounded`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Delta("x".repeat(TurnActivityTracker.MAX_THOUGHT_CHARS + 5_000)))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        val thought = tracker.blocks().first().kind as TurnActivityBlock.Kind.Thought
        assertEquals(TurnActivityTracker.MAX_THOUGHT_CHARS, thought.text.length)
    }

    @Test fun `reasoning deltas accumulate into thought blocks without touching the reply stream`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Thought("weighing the options"))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))

        val thought = tracker.blocks().first().kind as TurnActivityBlock.Kind.Thought
        assertEquals("weighing the options", thought.text)
        assertEquals("", tracker.streamingText())
    }

    @Test fun `first reply delta closes the open reasoning thought like the desktop leg boundary`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Thought("hidden reasoning"))
        tracker.observe(TurnActivityEvent.Delta("The answer is 4"))
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))

        val thoughts = tracker.blocks()
            .map { it.kind }
            .filterIsInstance<TurnActivityBlock.Kind.Thought>()
        assertEquals(listOf("hidden reasoning"), thoughts.map { it.text })
        assertEquals("The answer is 4", tracker.streamingText())
    }

    @Test fun `reasoning deltas respect the same thought bound as the desktop`() {
        val tracker = TurnActivityTracker()
        tracker.observe(
            TurnActivityEvent.Thought("x".repeat(TurnActivityTracker.MAX_THOUGHT_CHARS + 5_000)),
        )
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search"))
        val thought = tracker.blocks().first().kind as TurnActivityBlock.Kind.Thought
        assertEquals(TurnActivityTracker.MAX_THOUGHT_CHARS, thought.text.length)
    }

    @Test fun `trailing reasoning flushes into a thought block at completion`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.Thought("trailing reasoning with no tool run"))

        val flushed = tracker.flushOpenThought()
        assertTrue(flushed)
        val thought = tracker.blocks().single().kind as TurnActivityBlock.Kind.Thought
        assertEquals("trailing reasoning with no tool run", thought.text)
        assertFalse(tracker.flushOpenThought())
        assertEquals(1, tracker.blocks().size)
    }

    @Test fun `command inputs arrive with started and output with completed`() {
        val tracker = TurnActivityTracker()
        val diff = "--- a/notes.org\n+++ b/notes.org\n@@ -1 +1 @@\n-old\n+new"
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "edit_file", inputs = "path=notes.org"))
        tracker.observe(TurnActivityEvent.ToolCompleted("run-1", "edit_file", success = true, result = "saved", diff = diff))

        val command = tracker.blocks().single().kind as TurnActivityBlock.Kind.Command
        assertEquals("path=notes.org", command.inputs)
        assertEquals("saved", command.output)
        assertEquals(diff, command.diff)
        assertEquals(TurnActivityBlock.CommandState.Succeeded, command.state)
    }

    @Test fun `completion without output preserves started inputs`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.ToolStarted("run-1", "web_search", inputs = "query=weather"))
        tracker.observe(TurnActivityEvent.ToolCompleted("run-1", "web_search", success = true))

        val command = tracker.blocks().single().kind as TurnActivityBlock.Kind.Command
        assertEquals("query=weather", command.inputs)
        assertNull(command.output)
        assertNull(command.diff)
    }

    @Test fun `command inputs output and diff are clamped to their bounds`() {
        val tracker = TurnActivityTracker()
        tracker.observe(
            TurnActivityEvent.ToolStarted(
                "run-1",
                "web_search",
                inputs = "x".repeat(TurnActivityTracker.MAX_COMMAND_INPUTS_CHARS + 10),
            )
        )
        tracker.observe(
            TurnActivityEvent.ToolCompleted(
                "run-1",
                "web_search",
                success = true,
                result = "y".repeat(TurnActivityTracker.MAX_COMMAND_OUTPUT_CHARS + 10),
                diff = "z".repeat(TurnActivityTracker.MAX_COMMAND_DIFF_CHARS + 10),
            )
        )

        val command = tracker.blocks().single().kind as TurnActivityBlock.Kind.Command
        assertEquals(TurnActivityTracker.MAX_COMMAND_INPUTS_CHARS, command.inputs!!.length)
        assertEquals(TurnActivityTracker.MAX_COMMAND_OUTPUT_CHARS, command.output!!.length)
        assertEquals(TurnActivityTracker.MAX_COMMAND_DIFF_CHARS, command.diff!!.length)
    }

    private fun thoughtBlock(text: String) = TurnActivityBlock(0, TurnActivityBlock.Kind.Thought(text))

    private fun commandBlock() =
        TurnActivityBlock(0, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded))

    private fun subagentBlock(ordinal: Int = 0) = TurnActivityBlock(
        ordinal,
        TurnActivityBlock.Kind.Command("run-sub-$ordinal", TurnActivityTracker.SUBAGENT_TOOL_NAME, TurnActivityBlock.CommandState.Succeeded),
    )

    @Test fun `summary separates subagent runs from commands`() {
        assertEquals("1 subagent", TurnActivityTracker.summary(listOf(subagentBlock())))
        assertEquals(
            "2 subagents",
            TurnActivityTracker.summary(listOf(subagentBlock(0), subagentBlock(1))),
        )
        assertEquals(
            "2 commands ran · 1 subagent",
            TurnActivityTracker.summary(listOf(commandBlock(), commandBlock(), subagentBlock())),
        )
        assertEquals(
            "1 thought · 1 command ran · 1 subagent",
            TurnActivityTracker.summary(
                listOf(thoughtBlock("a"), commandBlock(), subagentBlock()),
            ),
        )
    }

    @Test fun `subagent runs ride the generic command lifecycle with output`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.ToolStarted("sub-1", TurnActivityTracker.SUBAGENT_TOOL_NAME))
        tracker.observe(TurnActivityEvent.ToolCompleted("sub-1", TurnActivityTracker.SUBAGENT_TOOL_NAME, success = true, result = "child synthesis"))
        val command = tracker.blocks().single().kind as TurnActivityBlock.Kind.Command
        assertEquals("subagent", command.toolName)
        assertEquals(TurnActivityBlock.CommandState.Succeeded, command.state)
        assertEquals("child synthesis", command.output)

        val cancelled = TurnActivityTracker()
        cancelled.observe(TurnActivityEvent.ToolStarted("sub-2", TurnActivityTracker.SUBAGENT_TOOL_NAME))
        cancelled.observe(TurnActivityEvent.ToolCancelled("sub-2", TurnActivityTracker.SUBAGENT_TOOL_NAME, "parent turn cancelled"))
        val stopped = cancelled.blocks().single().kind as TurnActivityBlock.Kind.Command
        assertEquals(TurnActivityBlock.CommandState.Cancelled, stopped.state)
        assertEquals("parent turn cancelled", stopped.detail)
    }

    @Test fun `turn cancellation settles in-flight blocks so nothing renders stale running`() {
        val tracker = TurnActivityTracker()
        tracker.observe(TurnActivityEvent.ToolStarted("sub-1", TurnActivityTracker.SUBAGENT_TOOL_NAME))
        tracker.observe(TurnActivityEvent.ToolStarted("run-2", "web_search"))
        tracker.observe(TurnActivityEvent.ToolCompleted("run-2", "web_search", success = true, result = "hits"))

        tracker.cancelInFlight("turn cancelled")

        val states = tracker.blocks().associate { block ->
            val command = block.kind as TurnActivityBlock.Kind.Command
            command.toolRunId to command.state
        }
        assertEquals(TurnActivityBlock.CommandState.Cancelled, states["sub-1"])
        assertEquals(TurnActivityBlock.CommandState.Succeeded, states["run-2"])
        val settled = tracker.blocks().first { block ->
            (block.kind as TurnActivityBlock.Kind.Command).toolRunId == "sub-1"
        }
        assertEquals("turn cancelled", (settled.kind as TurnActivityBlock.Kind.Command).detail)
    }
}
