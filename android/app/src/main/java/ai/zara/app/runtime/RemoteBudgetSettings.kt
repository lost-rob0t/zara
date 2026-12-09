package ai.zara.app.runtime

import ai.zara.app.prolog.PrologWorkspace

/**
 * User-configured ZARA/1 wait budgets, stored as Prolog facts in the device's
 * Prolog workspace so the symbolic runtime and the connection surface read the
 * same source of truth.
 */
data class RemoteBudgetSettings(
    val requestTimeoutMillis: Int,
    val turnWaitMillis: Int,
) {
    init {
        require(requestTimeoutMillis > 0) { "request timeout must be positive" }
        require(turnWaitMillis > 0) { "turn wait must be positive" }
    }

    companion object {
        const val SOURCE_NAME = "zz-remote-budgets.pl"

        val DEFAULTS = RemoteBudgetSettings(
            requestTimeoutMillis = ZaraTextClientActor.DEFAULT_REQUEST_TIMEOUT_MILLIS,
            turnWaitMillis = ZaraTextClientActor.DEFAULT_TURN_EVENT_TIMEOUT_MILLIS,
        )

        private val REQUEST_LINE = Regex("""remote_request_timeout_ms\((\d{1,9})\)\.""")
        private val TURN_LINE = Regex("""remote_turn_wait_ms\((\d{1,9})\)\.""")

        fun fromWorkspace(workspace: PrologWorkspace): RemoteBudgetSettings? = try {
            parse(workspace.readSource(SOURCE_NAME).text)
        } catch (_: IllegalStateException) {
            null
        }

        fun parse(source: String): RemoteBudgetSettings? {
            val request = REQUEST_LINE.find(source)?.groupValues?.get(1)?.toIntOrNull() ?: return null
            val turn = TURN_LINE.find(source)?.groupValues?.get(1)?.toIntOrNull() ?: return null
            if (request <= 0 || turn <= 0) return null
            return RemoteBudgetSettings(request, turn)
        }
    }

    fun toPrologSource(): String = buildString {
        appendLine("% Zara Android remote connection budgets (Settings -> Connection).")
        appendLine("remote_request_timeout_ms($requestTimeoutMillis).")
        appendLine("remote_turn_wait_ms($turnWaitMillis).")
    }

    fun saveTo(workspace: PrologWorkspace): RemoteBudgetSettings {
        workspace.saveSource(SOURCE_NAME, toPrologSource())
        return this
    }
}
