package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class ProjectChatDrawersTest {

    private val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()

    @Test fun `drawer renders per project expandable chat drawers`() {
        val drawer = source.substringAfter("private fun ZaraDrawer(")
            .substringBefore("private fun ProjectDrawerRow")
        assertTrue(drawer.contains("DrawerDividerLabel(\"PROJECTS\")"))
        assertTrue(drawer.contains("projectDrawerItems("))
        assertTrue(drawer.contains("onOpenProjectChat"))
        assertTrue(drawer.contains("No projects yet"))
    }

    @Test fun `project rows expand into bounded conversation rows with tags`() {
        val row = source.substringAfter("private fun ProjectDrawerRow(")
            .substringBefore("private fun ConversationDrawerRow")
        assertTrue(row.contains("rememberSaveable(item.project.id)"))
        assertTrue(row.contains("testTag(\"zara.drawer.project.${'$'}{item.project.id}\")"))
        assertTrue(row.contains("testTag(\"zara.drawer.project-chat.${'$'}{conversation.id}\")"))
        assertTrue(row.contains("See all in Projects"))
    }
}
