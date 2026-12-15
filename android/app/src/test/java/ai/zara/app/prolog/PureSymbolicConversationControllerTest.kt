package ai.zara.app.prolog

import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.runtime.LocalQueryResult
import java.util.concurrent.CompletableFuture
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class PureSymbolicConversationControllerTest {
    private val emptyCatalog = PrologWorkspaceCatalog(
        facts = emptyList(),
        rules = emptyList(),
        schemas = emptyList(),
        experts = emptyList(),
        activations = emptyMap(),
    )

    private fun greetFrames() = listOf(
        ZaraInterpretFrame("conversation", "greet", emptyList(), ZaraInterpretStatus.Complete),
    )

    @Test
    fun `natural text resolves frames into canonical summary with zara-interpret block`() {
        val queries = mutableListOf<String>()
        val resolves = mutableListOf<String>()
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { query ->
                queries += query
                CompletableFuture.completedFuture(LocalQueryResult(query, listOf("unexpected"), 4))
            },
            resolve = { text ->
                resolves += text
                CompletableFuture.completedFuture(greetFrames())
            },
            turnIds = listOf("turn-natural").iterator(),
        )

        val result = controller.submit("help me", "chat-a").get()

        assertTrue(queries.isEmpty())
        assertEquals(listOf("help me"), resolves)
        assertEquals(PureSymbolicRoute.FRAME_RESOLVER, result.route)
        assertEquals(0, result.maxModelCalls)
        assertEquals(0, result.maxProviderCalls)
        assertEquals(0, result.providerCalls)
        assertEquals(0, result.modelCalls)
        assertEquals("symbolic-term/v1", result.renderer)
        assertEquals("complete, conversation:greet", result.turn.text)
        assertTrue(result.turn.success)
        val block = result.turn.activity.single().kind as TurnActivityBlock.Kind.Command
        assertEquals("zara-interpret", block.toolName)
        assertEquals(TurnActivityBlock.CommandState.Succeeded, block.state)
        assertEquals("complete, conversation:greet", block.detail)
        assertTrue(block.toolRunId.isNotBlank())
    }

    @Test
    fun `resolver summary joins frames with newlines and carries the full detail`() {
        val frames = greetFrames() + ZaraInterpretFrame("app", "open", emptyList(), ZaraInterpretStatus.Missing(listOf("target")))
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("query path must not run") },
            resolve = { CompletableFuture.completedFuture(frames) },
            turnIds = listOf("turn-multi").iterator(),
        )

        val result = controller.submit("hello and open", "chat-a").get()

        assertEquals(
            "complete, conversation:greet\nmissing, app:open, missing=target",
            result.turn.text,
        )
        val block = result.turn.activity.single().kind as TurnActivityBlock.Kind.Command
        assertEquals("complete, conversation:greet\nmissing, app:open, missing=target", block.detail)
        assertEquals(TurnActivityBlock.CommandState.Succeeded, block.state)
    }

    @Test
    fun `no symbolic match returns deterministic unsupported result without fallback`() {
        var calls = 0
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("query path must not run") },
            resolve = { text ->
                calls += 1
                CompletableFuture.completedFuture(emptyList<ZaraInterpretFrame>())
            },
            turnIds = listOf("turn-unknown").iterator(),
        )

        val result = controller.submit("make up something", "chat-a").get()

        assertEquals(1, calls)
        assertFalse(result.turn.success)
        assertEquals(
            "I don't have a deterministic symbolic answer for that yet.",
            result.turn.text,
        )
        val block = result.turn.activity.single().kind as TurnActivityBlock.Kind.Command
        assertEquals("zara-interpret", block.toolName)
        assertEquals(TurnActivityBlock.CommandState.Failed, block.state)
        assertNull(block.detail)
        assertEquals(0, result.providerCalls)
        assertEquals(0, result.modelCalls)
    }

    @Test
    fun `symbolic runtime error remains zero-model and never becomes provider fallback`() {
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("query path must not run") },
            resolve = {
                CompletableFuture.failedFuture<List<ZaraInterpretFrame>>(
                    IllegalStateException("fixture resolver failure"),
                )
            },
            turnIds = listOf("turn-error").iterator(),
        )

        val result = controller.submit("hello", "chat-a").get()

        assertFalse(result.turn.success)
        assertEquals(PureSymbolicRoute.FRAME_RESOLVER, result.route)
        assertEquals(
            "The symbolic runtime could not complete this turn.",
            result.turn.text,
        )
        val block = result.turn.activity.single().kind as TurnActivityBlock.Kind.Command
        assertEquals("zara-interpret", block.toolName)
        assertEquals(TurnActivityBlock.CommandState.Failed, block.state)
        assertEquals(0, result.providerCalls)
        assertEquals(0, result.modelCalls)
    }

    @Test
    fun `cancelling submitted symbolic turn cancels resolver and fences late output`() {
        val resolver = CompletableFuture<List<ZaraInterpretFrame>>()
        val turnIds = listOf("turn-cancelled").iterator()
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("query path must not run") },
            resolve = { resolver },
            turnIds = turnIds,
        )

        val result = controller.submit("keep thinking", "chat-a")

        assertTrue(result.cancel(true))
        assertTrue(result.isCancelled)
        assertTrue(resolver.isCancelled)
        assertTrue(turnIds.hasNext())
        assertFalse(resolver.complete(listOf(ZaraInterpretFrame("conversation", "greet", emptyList(), ZaraInterpretStatus.Complete))))
        assertTrue(result.isCancelled)
        assertTrue(turnIds.hasNext())
    }

    @Test
    fun `upstream symbolic cancellation stays cancelled instead of rendering runtime failure`() {
        val resolver = CompletableFuture<List<ZaraInterpretFrame>>()
        val turnIds = listOf("turn-upstream-cancelled").iterator()
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("query path must not run") },
            resolve = { resolver },
            turnIds = turnIds,
        )

        val result = controller.submit("cancel me", "chat-a")
        assertTrue(resolver.cancel(true))

        assertTrue(result.isCancelled)
        assertTrue(turnIds.hasNext())
    }

    @Test
    fun `explicit prolog stays inside symbolic query boundary without activity blocks`() {
        val queries = mutableListOf<String>()
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { query ->
                queries += query
                CompletableFuture.completedFuture(LocalQueryResult(query, listOf("Result = ok"), 2))
            },
            resolve = { error("resolver must not run") },
            turnIds = listOf("turn-query").iterator(),
        )

        val result = controller.submit("?- true.", "chat-a").get()

        assertEquals(listOf("?- true."), queries)
        assertEquals(PureSymbolicRoute.EXPLICIT_QUERY, result.route)
        assertEquals("Result = ok", result.turn.text)
        assertTrue(result.turn.activity.isEmpty())
        assertEquals(0, result.modelCalls)
    }

    @Test
    fun `blank input is rejected before symbolic execution`() {
        val controller = PureSymbolicConversationController(
            catalog = { emptyCatalog },
            query = { error("must not run") },
            resolve = { error("must not run") },
        )

        try {
            controller.submit("   ", "chat-a")
            throw AssertionError("blank input should be rejected")
        } catch (error: IllegalArgumentException) {
            assertTrue(error.message.orEmpty().contains("required"))
        }
    }
}
