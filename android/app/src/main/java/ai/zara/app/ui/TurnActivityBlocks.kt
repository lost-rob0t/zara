package ai.zara.app.ui

import ai.zara.app.conversations.TurnActivityBlock
import androidx.compose.ui.graphics.vector.ImageVector
import ai.zara.ui.icon.AutoRenewIcon
import ai.zara.ui.icon.CheckCircleIcon
import ai.zara.ui.icon.ErrorIcon
import ai.zara.ui.icon.HourglassIcon
import ai.zara.ui.icon.PauseCircleIcon
import ai.zara.ui.icon.ThoughtIcon
import ai.zara.ui.icon.ToolIcon

/**
 * Presentation state for one turn's activity blocks: collapsed it shows only
 * the "n thoughts · m commands ran" chip; expanded it reveals every block.
 */
class TurnActivityBlocksState(blocks: List<TurnActivityBlock>) {

    val blocks: List<TurnActivityBlock> = blocks.sortedBy { it.ordinal }

    val hasActivity: Boolean = this.blocks.isNotEmpty()

    val chipLabel: String? = TurnActivitySummary.label(this.blocks)

    var expanded: Boolean = false
        private set

    val visibleBlocks: List<TurnActivityBlock>
        get() = if (expanded) blocks else emptyList()

    fun toggle() {
        expanded = !expanded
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
    is TurnActivityBlock.Kind.Command -> when (state) {
        TurnActivityBlock.CommandState.Queued -> toolName
        TurnActivityBlock.CommandState.Waiting -> "$toolName — waiting for approval"
        TurnActivityBlock.CommandState.Running -> toolName
        TurnActivityBlock.CommandState.Succeeded -> toolName
        TurnActivityBlock.CommandState.Failed -> "$toolName — ${detail ?: "failed"}"
        TurnActivityBlock.CommandState.Cancelled -> "$toolName — cancelled"
    }
}
