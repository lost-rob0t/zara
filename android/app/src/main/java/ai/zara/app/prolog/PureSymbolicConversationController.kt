package ai.zara.app.prolog

import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.conversations.TurnActivityTracker
import ai.zara.app.runtime.LocalQueryResult
import ai.zara.app.runtime.TextTurnResult
import java.util.UUID
import java.util.concurrent.CancellationException
import java.util.concurrent.CompletableFuture
import java.util.concurrent.CompletionException

enum class PureSymbolicRoute {
    EXPLICIT_QUERY,
    EXPLICIT_COMMAND,
    FRAME_RESOLVER,
}

private sealed interface SymbolicResolution {
    data class Explicit(val result: LocalQueryResult) : SymbolicResolution

    data class Frames(val frames: List<ZaraInterpretFrame>) : SymbolicResolution
}

data class PureSymbolicTurnResult(
    val turn: TextTurnResult,
    val route: PureSymbolicRoute,
    val renderer: String = "symbolic-term/v1",
    val maxModelCalls: Int = 0,
    val maxProviderCalls: Int = 0,
    val modelCalls: Int = 0,
    val providerCalls: Int = 0,
) {
    init {
        require(maxModelCalls == 0) { "Pure symbolic turns require max_model_calls=0" }
        require(maxProviderCalls == 0) { "Pure symbolic turns require max_provider_calls=0" }
        require(modelCalls == 0) { "Pure symbolic turns require model_calls=0" }
        require(providerCalls == 0) { "Pure symbolic turns require provider_calls=0" }
    }
}

/**
 * Android pure-symbolic conversation boundary.
 *
 * This controller intentionally has no model client, provider client, socket fallback, or
 * alternate natural-language router dependency. Natural text goes through the canonical
 * Prolog frame resolver. Explicit Prolog/expert commands remain inside the existing bounded
 * Prolog command contract. A miss or runtime error is rendered deterministically and ends the
 * turn; it never escalates to a model/provider path.
 *
 * The controller does not own conversation history or expert registration. Callers persist the
 * returned evidence against Zara's canonical conversation store/projection and keep actual
 * effects behind the existing registered-predicate capability/approval boundary.
 */
class PureSymbolicConversationController(
    private val catalog: () -> PrologWorkspaceCatalog,
    private val query: (String) -> CompletableFuture<LocalQueryResult>,
    private val resolve: (String) -> CompletableFuture<List<ZaraInterpretFrame>>,
    private val turnIds: Iterator<String> = generateSequence {
        UUID.randomUUID().toString()
    }.iterator(),
) {
    private val turnIdLock = Any()

    fun submit(
        text: String,
        conversationId: String,
    ): CompletableFuture<PureSymbolicTurnResult> {
        val input = text.trim()
        require(input.isNotEmpty()) { "Text is required" }
        require(input.length <= MAX_INPUT_CHARS) { "Text exceeds pure-symbolic input limit" }
        val normalizedConversationId = conversationId.trim()
        require(normalizedConversationId.isNotEmpty()) { "Conversation id is required" }
        require(normalizedConversationId.length <= MAX_CONVERSATION_ID_CHARS) {
            "Conversation id is too long"
        }
        require(normalizedConversationId.none(Char::isISOControl)) {
            "Conversation id contains control characters"
        }

        val routed = try {
            route(input)
        } catch (error: CancellationException) {
            return cancelledTurnFuture()
        } catch (error: Exception) {
            return CompletableFuture.completedFuture(
                failure(
                    conversationId = normalizedConversationId,
                    route = routeKind(input),
                    runtimeFailure = true,
                ),
            )
        }

        val output = LinkedTurnFuture<PureSymbolicTurnResult>(routed.upstream)
        routed.future.whenComplete { resolution, error ->
            if (output.isDone) {
                return@whenComplete
            }
            if (routed.upstream.isCancelled || isCancellation(error)) {
                output.cancel(false)
                return@whenComplete
            }
            try {
                val completed = when {
                    error != null || resolution == null -> failure(
                        conversationId = normalizedConversationId,
                        route = routed.route,
                        runtimeFailure = true,
                    )
                    resolution is SymbolicResolution.Frames -> resolverTurn(
                        conversationId = normalizedConversationId,
                        frames = resolution.frames,
                        route = routed.route,
                    )
                    resolution is SymbolicResolution.Explicit && resolution.result.terms.isEmpty() -> failure(
                        conversationId = normalizedConversationId,
                        route = routed.route,
                        runtimeFailure = false,
                    )
                    else -> explicitTurn(
                        conversationId = normalizedConversationId,
                        result = (resolution as SymbolicResolution.Explicit).result,
                        route = routed.route,
                    )
                }
                output.complete(completed)
            } catch (completionError: Throwable) {
                output.completeExceptionally(completionError)
            }
        }
        return output
    }

    private fun route(input: String): RoutedQuery = when (routeKind(input)) {
        PureSymbolicRoute.EXPLICIT_QUERY -> explicit(PureSymbolicRoute.EXPLICIT_QUERY, query(input))
        PureSymbolicRoute.EXPLICIT_COMMAND -> {
            val command = LocalPrologCommand.parse(input, catalog())
            explicit(PureSymbolicRoute.EXPLICIT_COMMAND, query(command.query))
        }
        PureSymbolicRoute.FRAME_RESOLVER -> resolver(PureSymbolicRoute.FRAME_RESOLVER, resolve(input))
    }

    private fun explicit(
        route: PureSymbolicRoute,
        upstream: CompletableFuture<LocalQueryResult>,
    ): RoutedQuery =
        RoutedQuery(route, upstream, upstream.thenApply { SymbolicResolution.Explicit(it) })

    private fun resolver(
        route: PureSymbolicRoute,
        upstream: CompletableFuture<List<ZaraInterpretFrame>>,
    ): RoutedQuery =
        RoutedQuery(route, upstream, upstream.thenApply { SymbolicResolution.Frames(it) })

    private fun routeKind(input: String): PureSymbolicRoute = when {
        input.startsWith("?-") -> PureSymbolicRoute.EXPLICIT_QUERY
        input.startsWith("/prolog ") || input.startsWith("/expert ") ->
            PureSymbolicRoute.EXPLICIT_COMMAND
        else -> PureSymbolicRoute.FRAME_RESOLVER
    }

    private fun resolverTurn(
        conversationId: String,
        frames: List<ZaraInterpretFrame>,
        route: PureSymbolicRoute,
    ): PureSymbolicTurnResult {
        val summary = formatZaraInterpretSummary(frames)
        if (summary.isEmpty()) {
            return failure(conversationId, route, runtimeFailure = false)
        }
        return PureSymbolicTurnResult(
            turn = TextTurnResult(
                conversationId = conversationId,
                turnId = nextTurnId(),
                text = summary,
                success = true,
                activity = listOf(
                    interpretBlock(TurnActivityBlock.CommandState.Succeeded, summary),
                ),
            ),
            route = route,
        )
    }

    private fun interpretBlock(
        state: TurnActivityBlock.CommandState,
        detail: String?,
    ): TurnActivityBlock = TurnActivityBlock(
        ordinal = 0,
        kind = TurnActivityBlock.Kind.Command(
            toolRunId = UUID.randomUUID().toString(),
            toolName = "zara-interpret",
            state = state,
            detail = detail?.take(TurnActivityTracker.MAX_COMMAND_DETAIL_CHARS)?.trim()?.ifEmpty { null },
        ),
    )

    private fun explicitTurn(
        conversationId: String,
        result: LocalQueryResult,
        route: PureSymbolicRoute,
    ): PureSymbolicTurnResult = PureSymbolicTurnResult(
        turn = TextTurnResult(
            conversationId = conversationId,
            turnId = nextTurnId(),
            text = result.terms.joinToString("\n"),
            success = true,
        ),
        route = route,
    )

    private fun failure(
        conversationId: String,
        route: PureSymbolicRoute,
        runtimeFailure: Boolean,
    ): PureSymbolicTurnResult = PureSymbolicTurnResult(
        turn = TextTurnResult(
            conversationId = conversationId,
            turnId = nextTurnId(),
            text = if (runtimeFailure) {
                "The symbolic runtime could not complete this turn."
            } else {
                "I don't have a deterministic symbolic answer for that yet."
            },
            success = false,
            activity = if (route == PureSymbolicRoute.FRAME_RESOLVER) {
                listOf(interpretBlock(TurnActivityBlock.CommandState.Failed, null))
            } else {
                emptyList()
            },
        ),
        route = route,
    )

    private fun nextTurnId(): String = synchronized(turnIdLock) {
        check(turnIds.hasNext()) { "Pure symbolic turn id source is exhausted" }
        turnIds.next()
    }

    private fun cancelledTurnFuture(): CompletableFuture<PureSymbolicTurnResult> =
        CompletableFuture<PureSymbolicTurnResult>().also { it.cancel(false) }

    private fun isCancellation(error: Throwable?): Boolean {
        var current = error
        while (current is CompletionException && current.cause != null) {
            current = current.cause
        }
        return current is CancellationException
    }

    private data class RoutedQuery(
        val route: PureSymbolicRoute,
        val upstream: CompletableFuture<*>,
        val future: CompletableFuture<SymbolicResolution>,
    )

    private class LinkedTurnFuture<T>(
        private val upstream: CompletableFuture<*>,
    ) : CompletableFuture<T>() {
        override fun cancel(mayInterruptIfRunning: Boolean): Boolean {
            val cancelled = super.cancel(mayInterruptIfRunning)
            if (cancelled) {
                upstream.cancel(mayInterruptIfRunning)
            }
            return cancelled
        }
    }

    companion object {
        private const val MAX_INPUT_CHARS = 32 * 1024
        private const val MAX_CONVERSATION_ID_CHARS = 256
    }
}
