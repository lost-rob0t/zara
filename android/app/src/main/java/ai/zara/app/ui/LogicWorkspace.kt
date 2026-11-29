package ai.zara.app.ui

import ai.zara.app.prolog.PrologClauseKind
import ai.zara.app.prolog.PrologSource
import ai.zara.app.prolog.PrologSourceAnalyzer
import ai.zara.app.prolog.PrologSchemaValidator
import ai.zara.app.runtime.LocalQueryResult

/** One predicate row of the Logic workspace browser. */
data class PredicateEntry(
    val indicator: String,
    val kind: PrologClauseKind,
    val sourceName: String,
    val line: Int,
)

/** Per-source summary row with load state and provenance counts. */
data class SourceSummary(
    val name: String,
    val clauseCount: Int,
    val facts: Int,
    val rules: Int,
    val diagnostics: Int,
    val loaded: Boolean,
)

data class WorkspaceBrowserModel(
    val sources: List<SourceSummary>,
    val predicates: List<PredicateEntry>,
)

/**
 * Pure projection behind the Logic workspace browser: what sources exist,
 * whether the runtime loaded them, and which predicates they define.
 */
object LogicWorkspace {

    const val MAX_PREDICATE_ENTRIES = 128

    fun browse(sources: List<PrologSource>, loadedSources: List<String>): WorkspaceBrowserModel {
        val loaded = loadedSources.toSet()
        val summaries = mutableListOf<SourceSummary>()
        val predicates = mutableListOf<PredicateEntry>()
        val seen = mutableSetOf<String>()
        sources.forEach { source ->
            val document = PrologSourceAnalyzer.analyze(source.name, source.text)
            val withSchema = document.copy(
                diagnostics = document.diagnostics + PrologSchemaValidator.validate(document),
            )
            summaries += SourceSummary(
                name = source.name,
                clauseCount = withSchema.clauses.size,
                facts = withSchema.clauses.count { it.kind == PrologClauseKind.FACT },
                rules = withSchema.clauses.count { it.kind == PrologClauseKind.RULE },
                diagnostics = withSchema.diagnostics.size,
                loaded = source.name in loaded,
            )
            withSchema.clauses.forEach { clause ->
                if (predicates.size >= MAX_PREDICATE_ENTRIES) return@forEach
                if (seen.add(clause.predicate.indicator)) {
                    predicates += PredicateEntry(
                        indicator = clause.predicate.indicator,
                        kind = clause.kind,
                        sourceName = source.name,
                        line = clause.line,
                    )
                }
            }
        }
        return WorkspaceBrowserModel(sources = summaries, predicates = predicates)
    }
}

/** One rendered line of the query console. */
sealed interface QueryConsoleLine {
    data class QueryEcho(val text: String) : QueryConsoleLine
    data class Solution(val index: Int, val text: String) : QueryConsoleLine
    data class Notice(val text: String) : QueryConsoleLine
}

/**
 * Pure projection for the Logic query console: echo the query, list bounded
 * solutions, and speak honest empty/busy/error states.
 */
object QueryConsole {

    const val MAX_SOLUTIONS = 24

    fun lines(
        query: String?,
        result: LocalQueryResult?,
        busy: Boolean,
        runtimeReady: Boolean,
    ): List<QueryConsoleLine> {
        val echo = query?.trim().orEmpty()
        val lines = mutableListOf<QueryConsoleLine>()
        if (echo.isNotEmpty()) lines += QueryConsoleLine.QueryEcho("?- $echo")
        return when {
            !runtimeReady -> lines + QueryConsoleLine.Notice("Local runtime is not ready — start it to run queries.")
            busy -> lines + QueryConsoleLine.Notice("Running…")
            result == null ->
                if (echo.isEmpty()) {
                    lines + QueryConsoleLine.Notice("Ask a query that binds Result.")
                } else {
                    lines + QueryConsoleLine.Notice("Press run to evaluate this query.")
                }
            result.terms.isEmpty() -> lines + QueryConsoleLine.Notice("No solutions.")
            else -> lines + result.terms.take(MAX_SOLUTIONS).mapIndexed { index, term ->
                QueryConsoleLine.Solution(index = index + 1, text = term)
            }
        }
    }
}
