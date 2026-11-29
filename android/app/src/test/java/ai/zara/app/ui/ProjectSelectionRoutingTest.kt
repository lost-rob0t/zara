package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class ProjectSelectionRoutingTest {

    @Test fun `opening a project chat selects the project scope and conversation`() {
        val host = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
        assertTrue(host.contains("onOpenProjectChat = { projectId, conversationId ->"))
        assertTrue(host.contains("projectState = projectStore.select(projectId)"))
        assertTrue(host.contains("conversationStore.select(conversationId)"))
        assertTrue(
            "opening a project chat must not move other conversations",
            !host.contains("moveToProject(\n                        conversationId,\n                        projectId,\n                    )\n                },\n                onSendText"),
        )
    }

    @Test fun `drawer routes to the chat route scoped to the project`() {
        val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
        val wiring = source.substringAfter("onOpenProjectChat = { projectId, conversationId ->")
            .substringBefore("onOpenProjectsSurface")
        assertTrue(wiring.contains("onOpenProjectChat(projectId, conversationId)"))
        assertTrue(wiring.contains("navigation.selectRoute(AppRoute.Chat)"))
    }

    @Test fun `breadcrumb still marks project scoped chat`() {
        val source = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
        assertTrue(source.contains("ProjectBreadcrumb(it)"))
    }
}
