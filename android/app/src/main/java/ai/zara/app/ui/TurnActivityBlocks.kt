package ai.zara.app.ui

import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.conversations.isSubagent
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateMapOf
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.setValue
import androidx.compose.ui.graphics.vector.ImageVector
import ai.zara.ui.icon.AutoRenewIcon
import ai.zara.ui.icon.CheckCircleIcon
import ai.zara.ui.icon.ErrorIcon
import ai.zara.ui.icon.HourglassIcon
import ai.zara.ui.icon.PauseCircleIcon
import ai.zara.ui.icon.ThoughtIcon
import ai.zara.ui.icon.ToolIcon

/** Collapsed thought rows truncate to this many characters before an ellipsis. */
const val MAX_THOUGHT_PREVIEW_CHARS = 120

/** Expanded diff renderings show at most this many lines; the wire bounds the text. */
const val MAX_DIFF_RENDER_LINES = 200

/** Which part of a unified diff a line is, mapped to theme tokens at render time. */
enum class DiffLineRole { Addition, Deletion, Hunk, Meta, Context }

fun diffLineRole(line: String): DiffLineRole = when {
    line.startsWith("---") || line.startsWith("+++") -> DiffLineRole.Meta
    line.startsWith("@@") -> DiffLineRole.Hunk
    line.startsWith("+") -> DiffLineRole.Addition
    line.startsWith("-") -> DiffLineRole.Deletion
    else -> DiffLineRole.Context
}

fun TurnActivityBlock.Kind.Thought.preview(): String =
    if (text.length <= MAX_THOUGHT_PREVIEW_CHARS) {
        text
    } else {
        text.take(MAX_THOUGHT_PREVIEW_CHARS).trimEnd() + "…"
    }

/** Lines to render and the count withheld by [MAX_DIFF_RENDER_LINES], if any. */
fun diffRenderSlice(diff: String): Pair<List<String>, Int?> {
    val lines = diff.lines()
    val rendered = lines.take(MAX_DIFF_RENDER_LINES)
    val remaining = lines.size - rendered.size
    return rendered to if (remaining > 0) remaining else null
}

/**
 * Expansion memory hoisted outside the per-activity-list state recreation:
 * mid-turn stream events rebuild [TurnActivityBlocksState] on every activity
 * emission, and this holder keeps the chip and per-row expansions alive
 * across rebuilds. Row identity is the command toolRunId and the thought
 * ordinal (tracker ordinals are append-stable).
 */
class TurnActivityExpansionMemory {
    var panelExpanded: Boolean by mutableStateOf(false)
    val expandedRows = mutableStateMapOf<String, Boolean>()

    fun rowKey(block: TurnActivityBlock): String = when (val kind = block.kind) {
        is TurnActivityBlock.Kind.Command -> "command:${kind.toolRunId}"
        is TurnActivityBlock.Kind.Thought -> "thought:${block.ordinal}"
    }
}

/**
 * Presentation state for one turn's activity blocks: collapsed it shows only
 * the "n thoughts · m commands ran" chip; expanded it reveals every block,
 * each individually expandable (thoughts to their full text, commands to
 * inputs above output below plus the themed diff when present). Expansion
 * state lives in the shared [TurnActivityExpansionMemory] so recreation of
 * this state with a newer activity list does not collapse the panel.
 */
class TurnActivityBlocksState(
    blocks: List<TurnActivityBlock>,
    private val memory: TurnActivityExpansionMemory = TurnActivityExpansionMemory(),
) {

    val blocks: List<TurnActivityBlock> = blocks.sortedBy { it.ordinal }

    val hasActivity: Boolean = this.blocks.isNotEmpty()

    val chipLabel: String? = TurnActivitySummary.label(this.blocks)

    var expanded: Boolean
        get() = memory.panelExpanded
        private set(value) {
            memory.panelExpanded = value
        }

    val visibleBlocks: List<TurnActivityBlock>
        get() = if (expanded) blocks else emptyList()

    fun toggle() {
        memory.panelExpanded = !memory.panelExpanded
    }

    fun isRowExpanded(block: TurnActivityBlock): Boolean =
        memory.expandedRows[memory.rowKey(block)] == true

    fun toggleRow(block: TurnActivityBlock) {
        val key = memory.rowKey(block)
        memory.expandedRows[key] = !(memory.expandedRows[key] ?: false)
    }
}

object TurnActivitySummary {
    fun label(blocks: List<TurnActivityBlock>): String? = ai.zara.app.conversations.TurnActivityTracker.summary(blocks)
}

fun TurnActivityBlock.Kind.icon(): ImageVector = when (this) {
    is TurnActivityBlock.Kind.Thought -> ThoughtIcon
    is TurnActivityBlock.Kind.Command -> state.icon()
}

fun TurnActivityBlock.CommandState.icon(): ImageVector = when (this) {
    TurnActivityBlock.CommandState.Queued -> HourglassIcon
    TurnActivityBlock.CommandState.Waiting -> PauseCircleIcon
    TurnActivityBlock.CommandState.Running -> AutoRenewIcon
    TurnActivityBlock.CommandState.Succeeded -> CheckCircleIcon
    TurnActivityBlock.CommandState.Failed -> ErrorIcon
    TurnActivityBlock.CommandState.Cancelled -> ai.zara.ui.icon.StopIcon
}

fun TurnActivityBlock.Kind.label(): String = when (this) {
    is TurnActivityBlock.Kind.Thought -> text
    is TurnActivityBlock.Kind.Command -> when {
        isSubagent -> subagentLabel()
        else -> when (state) {
            TurnActivityBlock.CommandState.Queued -> humanizedToolName
            TurnActivityBlock.CommandState.Waiting -> "$humanizedToolName — waiting for approval"
            TurnActivityBlock.CommandState.Running -> humanizedToolName
            TurnActivityBlock.CommandState.Succeeded -> humanizedToolName
            TurnActivityBlock.CommandState.Failed -> "$humanizedToolName — ${detail ?: "failed"}"
            TurnActivityBlock.CommandState.Cancelled -> "$humanizedToolName — cancelled"
        }
    }
}

/** Visible wording for humans ("web_search" -> "Web search"); raw id stays in semantics. */
val TurnActivityBlock.Kind.Command.humanizedToolName: String
    get() = toolName.split('_', '-', '.')
        .filter { it.isNotBlank() }
        .joinToString(" ") { word -> word.replaceFirstChar { it.uppercase() } }
        .ifBlank { toolName }

/**
 * Lifecycle wording for one subagent run (#647): the same status words the
 * desktop segment renders (queued/running/completed/failed/cancelled).
 */
fun TurnActivityBlock.Kind.Command.subagentLabel(): String = when (state) {
    TurnActivityBlock.CommandState.Queued -> "Subagent queued"
    TurnActivityBlock.CommandState.Running -> "Subagent running"
    TurnActivityBlock.CommandState.Succeeded -> "Subagent completed"
    TurnActivityBlock.CommandState.Failed ->
        if (detail.isNullOrBlank()) "Subagent failed" else "Subagent failed — $detail"
    TurnActivityBlock.CommandState.Cancelled -> "Subagent cancelled"
    TurnActivityBlock.CommandState.Waiting -> "Subagent — waiting for approval"
}
