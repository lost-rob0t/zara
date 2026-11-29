package ai.zara.app.ui

import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.projects.ProjectContext

/** One drawer project row with its bounded conversation sub-drawer. */
data class ProjectDrawerItem(
    val project: ProjectContext,
    val conversations: List<ConversationRecord>,
    val active: Boolean,
)

/**
 * Groups conversations under their projects for the navigation drawer:
 * every registered project appears (even without chats), the active project
 * keeps its highlight, and each sub-drawer lists the most recent chats
 * bounded to [MAX_PROJECT_CHAT_ROWS].
 */
fun projectDrawerItems(
    projects: List<ProjectContext>,
    selectedProjectId: String?,
    conversations: List<ConversationRecord>,
): List<ProjectDrawerItem> {
    return projects.map { project ->
        val scoped = conversations
            .filter { it.projectId == project.id }
            .sortedByDescending { it.updatedAtEpochMs }
            .take(MAX_PROJECT_CHAT_ROWS)
        ProjectDrawerItem(
            project = project,
            conversations = scoped,
            active = project.id == selectedProjectId,
        )
    }
}

const val MAX_PROJECT_CHAT_ROWS = 5
