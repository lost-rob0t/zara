package ai.zara.app.ui

import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.projects.ProjectContext
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

class DrawerProjectsProjectionTest {

    private fun project(id: String, name: String) = ProjectContext(id = id, name = name)

    private fun conversation(id: String, projectId: String?, updated: Long) = ConversationRecord(
        id = id,
        projectId = projectId,
        createdAtEpochMs = updated,
        updatedAtEpochMs = updated,
    )

    @Test fun `every project appears even without conversations`() {
        val items = projectDrawerItems(
            projects = listOf(project("p1", "Alpha"), project("p2", "Beta")),
            selectedProjectId = null,
            conversations = emptyList(),
        )
        assertEquals(listOf("p1", "p2"), items.map { it.project.id })
        assertTrue(items.all { it.conversations.isEmpty() })
        assertTrue(items.none { it.active })
    }

    @Test fun `conversations group under their project and sort by recency`() {
        val items = projectDrawerItems(
            projects = listOf(project("p1", "Alpha")),
            selectedProjectId = "p1",
            conversations = listOf(
                conversation("c1", "p1", updated = 10),
                conversation("c2", "p1", updated = 30),
                conversation("c3", null, updated = 99),
            ),
        )
        val item = items.single()
        assertTrue(item.active)
        assertEquals(listOf("c2", "c1"), item.conversations.map { it.id })
    }

    @Test fun `unscoped conversations stay in the general sections`() {
        val items = projectDrawerItems(
            projects = listOf(project("p1", "Alpha")),
            selectedProjectId = null,
            conversations = listOf(conversation("c3", null, updated = 99)),
        )
        assertTrue(items.single().conversations.isEmpty())
    }

    @Test fun `sub drawers are bounded`() {
        val chats = (1..(MAX_PROJECT_CHAT_ROWS + 4)).map {
            conversation("c$it", "p1", updated = it.toLong())
        }
        val items = projectDrawerItems(
            projects = listOf(project("p1", "Alpha")),
            selectedProjectId = null,
            conversations = chats,
        )
        assertEquals(MAX_PROJECT_CHAT_ROWS, items.single().conversations.size)
        assertEquals(listOf("c9", "c8", "c7", "c6", "c5"), items.single().conversations.map { it.id })
    }

    @Test fun `only the selected project is active`() {
        val items = projectDrawerItems(
            projects = listOf(project("p1", "Alpha"), project("p2", "Beta")),
            selectedProjectId = "p2",
            conversations = emptyList(),
        )
        assertFalse(items[0].active)
        assertTrue(items[1].active)
    }
}
