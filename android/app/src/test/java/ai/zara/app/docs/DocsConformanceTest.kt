package ai.zara.app.docs

import ai.zara.app.device.AndroidAppAliases
import ai.zara.app.device.WebSearchAdapter
import ai.zara.app.prolog.AndroidAutomationPlanParser
import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Docs-truth gate: the Android tutorials under android/docs must describe
 * exactly the automation behavior that ships. Tutorial action grammars are
 * re-parsed here; aliases are checked against the reviewed tables; plan
 * names referenced by docs must be defined by the docs themselves or by
 * the in-app example catalog. android/AGENTS.md makes stale tutorial
 * claims a build failure.
 */
class DocsConformanceTest {
    private val docsDir: File
        get() {
            val cwd = File(System.getProperty("user.dir"))
            val candidates = listOf(
                File(cwd, "docs"),
                File(cwd, "../docs"),
                File(cwd, "android/docs"),
                File(cwd.parentFile ?: cwd, "android/docs"),
            )
            return candidates.firstOrNull { it.isDirectory }
                ?: error("android/docs directory not found from $cwd")
        }

    private val catalogSource: String
        get() {
            val cwd = File(System.getProperty("user.dir"))
            val candidates = listOf(
                File(cwd, "src/main/java/ai/zara/app/prolog/AndroidAutomationCatalog.kt"),
                File(cwd, "android/app/src/main/java/ai/zara/app/prolog/AndroidAutomationCatalog.kt"),
                File(cwd.parentFile ?: cwd, "android/app/src/main/java/ai/zara/app/prolog/AndroidAutomationCatalog.kt"),
            )
            return candidates.firstOrNull(File::exists)?.readText()
                ?: error("AndroidAutomationCatalog.kt not found from $cwd")
        }

    @Test
    fun `the documentation hub and tutorials exist`() {
        listOf(
            "README.md",
            "tutorial.md",
            "tutorial-intent-expert.md",
            "tutorial-automation.md",
        ).forEach { name ->
            val file = File(docsDir, name)
            assertTrue("missing doc: $name", file.isFile && file.length() > 0)
        }
    }

    @Test
    fun `every action inside documented plans is in the shipped grammar`() {
        docFiles().forEach { file ->
            prologBlocks(file.readText()).forEach { block ->
                actionPlanBodies(block).forEach { body ->
                    actionTerms(body).forEach { term ->
                        val name = actionHead(term)
                        assertTrue(
                            "${file.name}: action '$term' is not in the shipped grammar " +
                                "(supported: ${AndroidAutomationPlanParser.actionNames})",
                            name in AndroidAutomationPlanParser.actionNames,
                        )
                    }
                }
            }
        }
    }

    @Test
    fun `every documented alias is a reviewed app alias`() {
        val aliasCall = Regex("""\b(open_app|app_search|web_search)\(\s*([a-z][a-z0-9_]*)""")
        docFiles().forEach { file ->
            prologBlocks(file.readText()).forEach { block ->
                aliasCall.findAll(block).forEach { match ->
                    val action = match.groupValues[1]
                    val alias = match.groupValues[2]
                    assertTrue(
                        "${file.name}: $action($alias, …) uses an unreviewed alias " +
                            "(reviewed: ${AndroidAppAliases.reviewed})",
                        alias in AndroidAppAliases.reviewed,
                    )
                    if (action == "app_search") {
                        assertTrue(
                            "${file.name}: app_search($alias) is not searchable " +
                                "(searchable aliases are declared by AppSearchAdapter)",
                            alias in setOf("youtube", "youtube_revanced"),
                        )
                    }
                    if (action == "web_search") {
                        assertTrue(
                            "${file.name}: web_search($alias) is not a web-searchable alias " +
                                "(web-searchable: ${AndroidAppAliases.webSearchable})",
                            alias in AndroidAppAliases.webSearchable,
                        )
                    }
                }
            }
        }
    }

    @Test
    fun `documented plan names are defined by docs or the app catalog`() {
        val reference = Regex("""automation\(([a-z][a-z0-9_]*)\s*,\s*(?:Result|Plan|Actions)\s*\)""")
        docFiles().forEach { file ->
            val blocks = prologBlocks(file.readText()).joinToString("\n")
            val defined = definedPlanNames(blocks) + definedPlanNames(catalogSource)
            reference.findAll(blocks).forEach { match ->
                val name = match.groupValues[1]
                assertTrue(
                    "${file.name}: references automation($name, …) that is defined " +
                        "neither in the docs nor in the in-app example catalog",
                    name in defined,
                )
            }
        }
    }

    @Test
    fun `the in-app grammar reference stays complete`() {
        AndroidAutomationPlanParser.actionNames.forEach { action ->
            assertTrue(
                "AndroidAutomationCatalog.kt grammar comment no longer documents $action",
                catalogSource.contains("$action("),
            )
        }
        assertTrue(
            "AndroidAutomationCatalog.kt no longer ships the chrome_search_zara example",
            catalogSource.contains("automation(chrome_search_zara"),
        )
    }

    @Test
    fun `the gate itself rejects undocumented grammar and unreviewed aliases`() {
        assertTrue(
            actionTerms("ui_click(text('Play')), press_key('enter')")[1].startsWith("press_key"),
        )
        val bogus = """
            automation(bogus, actions([
                ui_press_key(enter)
            ])).
        """.trimIndent()
        val body = actionPlanBodies(bogus).single()
        val heads = actionTerms(body).map(::actionHead)
        assertTrue("validator must flag unknown actions", "ui_press_key" !in AndroidAutomationPlanParser.actionNames && heads.contains("ui_press_key"))

        val badAlias = Regex("""\b(web_search)\(\s*([a-z][a-z0-9_]*)""").find("web_search(tinder, 'x')")
        assertTrue(
            "validator must flag unreviewed aliases",
            badAlias != null && badAlias.groupValues[2] !in AndroidAppAliases.webSearchable,
        )
        assertTrue(
            "search URL builder must stay policy-normalized",
            WebSearchAdapter.searchUrl("a b") == "https://www.google.com/search?q=a%20b",
        )
    }

    private fun docFiles(): List<File> =
        docsDir.listFiles { file -> file.isFile && file.name.endsWith(".md") }
            ?.sortedBy(File::getName)
            ?: emptyList()

    /** Fenced prolog blocks only — prose and inline code may cite the
     *  fail-closed grammar (invalid examples) without violating the gate. */
    private fun prologBlocks(text: String): List<String> =
        Regex("""```prolog\n(.*?)```""", RegexOption.DOT_MATCHES_ALL)
            .findAll(text)
            .map { it.groupValues[1] }
            .toList()

    private fun definedPlanNames(text: String): Set<String> =
        Regex("""automation\(([a-z][a-z0-9_]*)\s*,\s*\n?\s*actions\(""")
            .findAll(text)
            .map { it.groupValues[1] }
            .toSet()

    private fun actionPlanBodies(text: String): List<String> =
        Regex("""actions\(\[(.*?)\]\)""", RegexOption.DOT_MATCHES_ALL)
            .findAll(text)
            .map { it.groupValues[1] }
            .toList()

    private fun actionTerms(body: String): List<String> {
        val terms = mutableListOf<String>()
        val current = StringBuilder()
        var depth = 0
        var quote: Char? = null
        body.forEach { character ->
            when {
                quote != null -> {
                    current.append(character)
                    if (character == quote) quote = null
                }
                character == '\'' || character == '"' -> {
                    quote = character
                    current.append(character)
                }
                character == '(' -> {
                    depth += 1
                    current.append(character)
                }
                character == ')' -> {
                    depth -= 1
                    current.append(character)
                }
                character == ',' && depth == 0 -> {
                    terms += current.toString().trim()
                    current.clear()
                }
                else -> current.append(character)
            }
        }
        if (current.isNotBlank()) terms += current.toString().trim()
        return terms.filter(String::isNotEmpty)
    }

    private fun actionHead(term: String): String =
        term.trim().substringBefore('(').trim()
}
