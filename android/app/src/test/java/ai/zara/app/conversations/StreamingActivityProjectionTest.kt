package ai.zara.app.conversations

import org.junit.Assert.assertEquals
import org.junit.Test

class StreamingActivityProjectionTest {

    private fun stateWithRunningTurn(): ConversationState {
        val file = java.io.File.createTempFile("zara-projection", ".bin")
        check(file.delete())
        val store = ConversationStore(file, idFactory = { "conv-1" }, clock = { 1L })
        store.create()
        store.beginTurn("conv-1", "question")
        return store.state()
    }

    @Test fun `streaming reply carries live activity blocks onto the pending turn`() {
        val state = stateWithRunningTurn()
        val activity = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Running)),
        )

        val projected = state.withStreamingReply("conv-1", expectedTurns = 1, text = "partial answer", activity = activity)
        val pending = projected.conversation("conv-1")!!.turns.single()

        assertEquals("partial answer", pending.assistantText)
        assertEquals(activity, pending.activity)
    }

    @Test fun `completed or foreign turns are never mutated`() {
        val state = stateWithRunningTurn()
        val activity = listOf(TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking")))

        assertEquals(state, state.withStreamingReply("conv-1", expectedTurns = 2, text = "x", activity = activity))

        val completed = state.conversation("conv-1")!!.let {
            state.copy(conversations = listOf(it.copy(turns = it.turns.map { turn -> turn.copy(success = true) })))
        }
        assertEquals(completed, completed.withStreamingReply("conv-1", expectedTurns = 1, text = "x", activity = activity))
    }
}
