package ai.zara.app.conversations

/**
 * One expandable activity entry rendered under an assistant turn: either a
 * reasoning segment (streamed `assistant.thought` deltas, or narration before
 * a tool run from servers without reasoning capture) or one server tool
 * invocation ("command").
 */
data class TurnActivityBlock(
    val ordinal: Int,
    val kind: Kind,
) {
    sealed interface Kind {
        data class Thought(val text: String) : Kind

        data class Command(
            val toolRunId: String,
            val toolName: String,
            val state: CommandState,
            val detail: String? = null,
            val inputs: String? = null,
            val output: String? = null,
            val diff: String? = null,
        ) : Kind
    }

    enum class CommandState { Queued, Waiting, Running, Succeeded, Failed, Cancelled }
}

/** True for bounded subagent runs (#647): the wire tool name both surfaces classify. */
val TurnActivityBlock.Kind.Command.isSubagent: Boolean
    get() = toolName == TurnActivityTracker.SUBAGENT_TOOL_NAME

/** Decoder-agnostic turn activity feed consumed by [TurnActivityTracker]. */
sealed interface TurnActivityEvent {
    data class Delta(val text: String) : TurnActivityEvent

    /** One bounded hidden-reasoning delta (desktop `ReasoningDelta` mirror). */
    data class Thought(val text: String) : TurnActivityEvent
    data class ToolQueued(val toolRunId: String, val toolName: String) : TurnActivityEvent
    data class ToolStarted(val toolRunId: String, val toolName: String, val inputs: String = "") : TurnActivityEvent
    data class ToolWaiting(val toolRunId: String, val toolName: String, val prompt: String) : TurnActivityEvent
    data class ToolCompleted(
        val toolRunId: String,
        val toolName: String,
        val success: Boolean,
        val result: String = "",
        val diff: String = "",
    ) : TurnActivityEvent
    data class ToolFailed(val toolRunId: String, val toolName: String, val reason: String) : TurnActivityEvent
    data class ToolCancelled(val toolRunId: String, val toolName: String, val reason: String) : TurnActivityEvent
}

class TurnActivityTracker {

    private val blocks = mutableListOf<TurnActivityBlock>()
    private val streaming = StringBuilder()
    private var openThought = StringBuilder()
    private var reasoningSeen = false

    fun observe(event: TurnActivityEvent) {
        when (event) {
            is TurnActivityEvent.Delta -> {
                if (reasoningSeen) {
                    // Real reasoning owns the thought blocks: the first reply
                    // delta closes the open reasoning thought (desktop leg
                    // parity), and the narration stays reply text only.
                    closeOpenThought()
                } else {
                    openThought.append(event.text)
                    clamp(openThought, MAX_THOUGHT_CHARS)
                }
                streaming.append(event.text)
                clamp(streaming, MAX_STREAMING_TEXT_CHARS)
            }
            is TurnActivityEvent.Thought -> {
                openThought.append(event.text)
                clamp(openThought, MAX_THOUGHT_CHARS)
                reasoningSeen = true
            }
            is TurnActivityEvent.ToolQueued -> {
                closeOpenThought()
                upsertCommand(event.toolRunId, event.toolName, TurnActivityBlock.CommandState.Queued)
            }
            is TurnActivityEvent.ToolStarted -> {
                closeOpenThought()
                upsertCommand(
                    event.toolRunId,
                    event.toolName,
                    TurnActivityBlock.CommandState.Running,
                    inputs = event.inputs,
                )
            }
            is TurnActivityEvent.ToolWaiting -> {
                closeOpenThought()
                upsertCommand(event.toolRunId, event.toolName, TurnActivityBlock.CommandState.Waiting, event.prompt)
            }
            is TurnActivityEvent.ToolCompleted -> upsertCommand(
                event.toolRunId,
                event.toolName,
                if (event.success) TurnActivityBlock.CommandState.Succeeded else TurnActivityBlock.CommandState.Failed,
                output = event.result,
                diff = event.diff,
            )
            is TurnActivityEvent.ToolFailed -> upsertCommand(
                event.toolRunId,
                event.toolName,
                TurnActivityBlock.CommandState.Failed,
                event.reason,
            )
            is TurnActivityEvent.ToolCancelled -> upsertCommand(
                event.toolRunId,
                event.toolName,
                TurnActivityBlock.CommandState.Cancelled,
                event.reason,
            )
        }
    }

    fun blocks(): List<TurnActivityBlock> = blocks.toList()

    /**
     * Settles every in-flight command block (queued/waiting/running) to
     * Cancelled with a surfaced reason: a cancelled turn must never render
     * a stale running row (desktop TurnCancelled mirror, #647).
     */
    fun cancelInFlight(reason: String) {
        for (index in blocks.indices) {
            val kind = blocks[index].kind as? TurnActivityBlock.Kind.Command
            if (kind == null || kind.state !in IN_FLIGHT_STATES) continue
            blocks[index] = blocks[index].copy(
                kind = kind.copy(
                    state = TurnActivityBlock.CommandState.Cancelled,
                    detail = reason.take(MAX_COMMAND_DETAIL_CHARS).ifBlank { "cancelled" },
                ),
            )
        }
    }

    fun streamingText(): String = streaming.toString()

    /** Closes an open reasoning burst; true when a thought block was appended.
     *
     * Narration-only buffers never flush: without provider reasoning the
     * narration stays reply text (desktop leg parity, master behavior). */
    fun flushOpenThought(): Boolean {
        if (!reasoningSeen) return false
        val before = blocks.size
        closeOpenThought()
        return blocks.size > before
    }

    private fun closeOpenThought() {
        val text = openThought.toString().trim()
        openThought = StringBuilder()
        if (text.isEmpty()) return
        val clamped = if (text.length > MAX_THOUGHT_CHARS) text.take(MAX_THOUGHT_CHARS) else text
        val thoughtCount = blocks.count { it.kind is TurnActivityBlock.Kind.Thought }
        if (thoughtCount >= MAX_THOUGHT_BLOCKS) return
        blocks += TurnActivityBlock(ordinal = blocks.size, kind = TurnActivityBlock.Kind.Thought(clamped))
    }

    private fun upsertCommand(
        toolRunId: String,
        toolName: String,
        state: TurnActivityBlock.CommandState,
        detail: String? = null,
        inputs: String? = null,
        output: String? = null,
        diff: String? = null,
    ) {
        val index = blocks.indexOfFirst { block ->
            val kind = block.kind as? TurnActivityBlock.Kind.Command
            kind?.toolRunId == toolRunId
        }
        val clampedDetail = detail?.take(MAX_COMMAND_DETAIL_CHARS)?.trim()?.ifEmpty { null }
        val clampedInputs = inputs?.take(MAX_COMMAND_INPUTS_CHARS)?.ifEmpty { null }
        val clampedOutput = output?.take(MAX_COMMAND_OUTPUT_CHARS)?.ifEmpty { null }
        val clampedDiff = diff?.take(MAX_COMMAND_DIFF_CHARS)?.ifEmpty { null }
        if (index >= 0) {
            val existing = blocks[index].kind as TurnActivityBlock.Kind.Command
            blocks[index] = blocks[index].copy(
                kind = existing.copy(
                    state = state,
                    detail = clampedDetail ?: existing.detail.takeIf { state == TurnActivityBlock.CommandState.Waiting },
                    inputs = clampedInputs ?: existing.inputs,
                    output = clampedOutput ?: existing.output,
                    diff = clampedDiff ?: existing.diff,
                ),
            )
            return
        }
        if (blocks.size >= MAX_BLOCKS) return
        blocks += TurnActivityBlock(
            ordinal = blocks.size,
            kind = TurnActivityBlock.Kind.Command(toolRunId, toolName, state, clampedDetail, clampedInputs, clampedOutput, clampedDiff),
        )
    }

    private fun clamp(builder: StringBuilder, maximum: Int) {
        if (builder.length > maximum) {
            builder.delete(maximum, builder.length)
        }
    }

    companion object {
        const val MAX_BLOCKS = 64
        const val MAX_THOUGHT_BLOCKS = 32
        const val MAX_THOUGHT_CHARS = 4_096
        const val MAX_COMMAND_DETAIL_CHARS = 512
        const val MAX_COMMAND_INPUTS_CHARS = 1_024
        const val MAX_COMMAND_OUTPUT_CHARS = 280
        const val MAX_COMMAND_DIFF_CHARS = 4_096
        const val MAX_STREAMING_TEXT_CHARS = 65_536

        /** Subagent runs (#647) ride the generic command lifecycle with this
         * wire tool name; desktop classifies the same token. */
        const val SUBAGENT_TOOL_NAME = "subagent"

        private val IN_FLIGHT_STATES = setOf(
            TurnActivityBlock.CommandState.Queued,
            TurnActivityBlock.CommandState.Waiting,
            TurnActivityBlock.CommandState.Running,
        )

        fun summary(blocks: List<TurnActivityBlock>): String? {
            val thoughts = blocks.count { it.kind is TurnActivityBlock.Kind.Thought }
            val commands = blocks.count {
                val kind = it.kind as? TurnActivityBlock.Kind.Command
                kind != null && !kind.isSubagent
            }
            val subagents = blocks.count {
                val kind = it.kind as? TurnActivityBlock.Kind.Command
                kind != null && kind.isSubagent
            }
            val thoughtText = when (thoughts) {
                0 -> null
                1 -> "1 thought"
                else -> "$thoughts thoughts"
            }
            val commandText = when (commands) {
                0 -> null
                1 -> "1 command ran"
                else -> "$commands commands ran"
            }
            val subagentText = when (subagents) {
                0 -> null
                1 -> "1 subagent"
                else -> "$subagents subagents"
            }
            return listOfNotNull(thoughtText, commandText, subagentText)
                .takeIf { it.isNotEmpty() }
                ?.joinToString(" · ")
        }
    }
}
