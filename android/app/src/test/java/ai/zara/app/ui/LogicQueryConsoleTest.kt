package ai.zara.app.ui

import ai.zara.app.prolog.PrologClauseKind
import ai.zara.app.prolog.PrologSource
import ai.zara.app.runtime.LocalQueryResult
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class LogicQueryConsoleTest {

    @Test fun `console echoes the query and lists bounded solutions`() {
        val result = LocalQueryResult(
            query = "parent(alice, Result)",
            terms = (1..(QueryConsole.MAX_SOLUTIONS + 5)).map { "r$it" },
            generation = 1,
        )
        val lines = QueryConsole.lines(
            query = "parent(alice, Result)",
            result = result,
            busy = false,
            runtimeReady = true,
        )
        assertEquals("?- parent(alice, Result)", (lines.first() as QueryConsoleLine.QueryEcho).text)
        val solutions = lines.filterIsInstance<QueryConsoleLine.Solution>()
        assertEquals(QueryConsole.MAX_SOLUTIONS, solutions.size)
        assertEquals(1, solutions.first().index)
    }

    @Test fun `empty results and unready runtime speak honest notices`() {
        val noSolutions = QueryConsole.lines("x(Y)", LocalQueryResult("x(Y)", emptyList(), 1), busy = false, runtimeReady = true)
        assertTrue(noSolutions.last() is QueryConsoleLine.Notice)

        val notReady = QueryConsole.lines("x(Y)", null, busy = false, runtimeReady = false)
        assertTrue((notReady.last() as QueryConsoleLine.Notice).text.contains("not ready"))

        val blank = QueryConsole.lines("", null, busy = false, runtimeReady = true)
        assertTrue((blank.single() as QueryConsoleLine.Notice).text.contains("binds Result"))
    }

    @Test fun `busy state reports running instead of stale results`() {
        val lines = QueryConsole.lines("x(Y)", LocalQueryResult("x(Y)", listOf("old"), 1), busy = true, runtimeReady = true)
        assertTrue((lines.last() as QueryConsoleLine.Notice).text.contains("Running"))
    }
}

class LogicWorkspaceBrowserTest {

    private fun source(name: String, text: String) = PrologSource(name = name, text = text)

    @Test fun `browser summarizes sources and indexes unique predicates`() {
        val model = LogicWorkspace.browse(
            sources = listOf(
                source("family.pl", "parent(alice, bob).\nparent(bob, charlie).\nancestor(X, Y) :- parent(X, Y)."),
                source("config.pl", "config(theme, outrun)."),
            ),
            loadedSources = listOf("family.pl"),
        )
        assertEquals(2, model.sources.size)
        val family = model.sources.first()
        assertEquals(3, family.clauseCount)
        assertEquals(2, family.facts)
        assertEquals(1, family.rules)
        assertEquals(0, family.diagnostics)
        assertTrue(family.loaded)
        assertEquals(false, model.sources[1].loaded)

        assertEquals(3, model.predicates.size)
        assertTrue(model.predicates.map { it.indicator }.containsAll(listOf("parent/2", "ancestor/2", "config/2")))
        assertEquals(PrologClauseKind.RULE, model.predicates.first { it.indicator == "ancestor/2" }.kind)
        assertEquals("family.pl", model.predicates.first { it.indicator == "parent/2" }.sourceName)
    }

    @Test fun `duplicate predicates dedupe and entries stay bounded`() {
        val model = LogicWorkspace.browse(
            sources = listOf(
                source("a.pl", "same(X, Y).\nsame(X, Y)."),
            ),
            loadedSources = emptyList(),
        )
        assertEquals(1, model.predicates.count { it.indicator == "same/2" })
        assertTrue(model.predicates.size <= LogicWorkspace.MAX_PREDICATE_ENTRIES)
    }
}
