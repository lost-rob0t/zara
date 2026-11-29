package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

class LogicIconHierarchyTest {

    private val source = File("src/main/java/ai/zara/app/ui/PrologStudioSurface.kt").readText()

    @Test fun `studio panes carry dedicated icons instead of glyph labels`() {
        assertTrue(source.contains("enum class StudioPane(val label: String, val icon: ImageVector)"))
        listOf(
            "Console(\"Console\", TerminalIcon)",
            "Editor(\"IDE\", CodeIcon)",
            "Expert(\"Expert\", ThoughtIcon)",
            "Syntax(\"Syntax\", CheckCircleIcon)",
            "Advanced(\"KB\", FolderIcon)",
            "Graph(\"Graph\", GraphIcon)",
            "Learn(\"Learn\", InfoIcon)",
        ).forEach { declaration ->
            assertTrue("missing pane icon mapping: $declaration", source.contains(declaration))
        }
    }

    @Test fun `console is the first class query surface`() {
        val panes = source.substringAfter("private enum class StudioPane")
            .substringBefore("}")
        assertTrue(panes.indexOf("Console") < panes.indexOf("Editor"))
        assertTrue(source.contains("QUERY CONSOLE"))
        assertTrue(source.contains("contentDescription = \"Run query\""))
    }

    @Test fun `workspace browser exposes load state and provenance`() {
        assertTrue(source.contains("WORKSPACE BROWSER"))
        assertTrue(source.contains("LogicWorkspace.browse(sources, localState.loadedSources)"))
        assertTrue(source.contains("${'$'}{summary.facts}F ${'$'}{summary.rules}R"))
    }
}
