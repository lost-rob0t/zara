package ai.zara.app.chatimport

import org.json.JSONArray
import org.json.JSONObject

/** One preview row from the chat-import plugin's dry-run report. */
data class ChatImportPreviewRow(
    val conversationId: String,
    val title: String,
    val memoryScope: String,
    val dated: Boolean,
    val doNotRemember: Boolean,
    val excluded: Boolean,
    val messageCount: Int,
)

/** Dry-run preview payload; the masked account email is rendered as-is, never reconstructed. */
data class ChatImportPreview(
    val provider: String,
    val path: String,
    val exportSha: String,
    val conversationCount: Int,
    val earliest: String?,
    val latest: String?,
    val undated: Int,
    val modelEras: Map<String, Int>,
    val personalCount: Int,
    val socialCount: Int,
    val maskedEmail: String?,
    val doNotRememberIds: List<String>,
    val rows: List<ChatImportPreviewRow>,
    val truncated: Boolean,
    val consentHint: String?,
)

/** Stored counts for one routed half of a real import run. */
data class ChatImportStoredCounts(
    val stored: Int,
    val skippedExcluded: Int,
    val skippedDoNotRemember: Int,
)

/** Terminal result of chat_import.import; the plugin's structured shape is the source of truth. */
sealed interface ChatImportReport {
    /** Which provider id the report belongs to, when the result carries one. */
    val source: String?

    data class Imported(
        override val source: String,
        val exportSha: String,
        val personal: ChatImportStoredCounts,
        val social: ChatImportStoredCounts?,
        val forgetHint: String,
    ) : ChatImportReport

    /** A real ingest that failed after storing at least one half; rendered distinctly with a forget affordance. */
    data class Partial(
        override val source: String,
        val message: String,
        val personal: ChatImportStoredCounts?,
        val social: ChatImportStoredCounts?,
        val recoveryHint: String,
    ) : ChatImportReport

    data class Failure(
        override val source: String? = null,
        val message: String,
        val recoveryHint: String? = null,
    ) : ChatImportReport
}

/** Result of chat_import.forget: a consent preview or a completed purge. */
data class ChatImportForget(
    val kind: Kind,
    val wouldPurgeRecords: Int?,
    val deleted: Int?,
    val consentHint: String?,
) {
    enum class Kind { PREVIEW, PURGED }
}

/**
 * Bounded decode of the merged zara-chat-import plugin's JSON results.
 * Unknown keys are tolerated (the plugin may add fields) but known fields
 * are size-bounded; the decode exists so the Compose surface stays
 * parsing-free and works identically in JVM unit tests.
 */
object ChatImportPayloads {
    const val MAX_PREVIEW_ROWS = 200
    private const val MAX_TEXT = 4096
    private const val MAX_ERAS = 32

    fun parsePreview(json: String): ChatImportPreview {
        val body = JSONObject(json)
        require(body.optString("status") == "preview") { "payload is not a preview" }
        return ChatImportPreview(
            provider = body.optString("provider"),
            path = bounded(body.optString("path")),
            exportSha = bounded(body.optString("export_sha")),
            conversationCount = body.optInt("conversation_count", 0),
            earliest = body.optJSONObject("date_window")?.optString("earliest")?.takeIf { it.isNotEmpty() },
            latest = body.optJSONObject("date_window")?.optString("latest")?.takeIf { it.isNotEmpty() },
            undated = body.optJSONObject("date_window")?.optInt("undated", 0) ?: 0,
            modelEras = decodeEras(body.optJSONObject("model_eras")),
            personalCount = body.optJSONObject("scopes")?.optInt("personal", 0) ?: 0,
            socialCount = body.optJSONObject("scopes")?.optInt("social", 0) ?: 0,
            maskedEmail = body.optString("account_email_masked", "").takeIf { it.isNotEmpty() },
            doNotRememberIds = body.optJSONArray("do_not_remember")?.let(::boundedIds) ?: emptyList(),
            rows = decodeRows(body.optJSONArray("conversations")),
            truncated = body.optBoolean("conversations_truncated", false),
            consentHint = optionalText(body, "consent_hint"),
        )
    }

    fun parseReport(json: String): ChatImportReport {
        val body = JSONObject(json)
        return when (body.optString("status")) {
            "imported" -> ChatImportReport.Imported(
                source = requireSource(body),
                exportSha = bounded(body.optString("export_sha")),
                personal = requireCounts(body.optJSONObject("personal"), "personal"),
                social = body.optJSONObject("social")?.let { decodeCounts(it) },
                forgetHint = bounded(body.optString("forget_hint")),
            )
            "error" -> {
                val partial = body.optJSONObject("partial_state")
                if (partial != null) {
                    ChatImportReport.Partial(
                        source = requireSource(body),
                        message = bounded(body.optString("error")),
                        personal = partial.optJSONObject("personal")?.let { decodeCounts(it) },
                        social = partial.optJSONObject("social")?.let { decodeCounts(it) },
                        recoveryHint = bounded(body.optString("recovery_hint")),
                    )
                } else {
                    ChatImportReport.Failure(
                        source = body.optString("source", "").takeIf { it.isNotEmpty() },
                        message = bounded(body.optString("error")),
                    )
                }
            }
            else -> ChatImportReport.Failure(
                message = bounded(body.optString("error", "").ifEmpty { "unrecognized import result" }),
            )
        }
    }

    fun parseForget(json: String): ChatImportForget {
        val body = JSONObject(json)
        return when (body.optString("status")) {
            "preview" -> ChatImportForget(
                kind = ChatImportForget.Kind.PREVIEW,
                wouldPurgeRecords = body.optJSONObject("would_purge")?.optInt("records", 0),
                deleted = null,
                consentHint = optionalText(body, "consent_hint"),
            )
            "purged" -> ChatImportForget(
                kind = ChatImportForget.Kind.PURGED,
                wouldPurgeRecords = null,
                deleted = body.optInt("deleted", 0),
                consentHint = null,
            )
            else -> throw IllegalArgumentException("payload is not a forget result")
        }
    }

    private fun requireSource(body: JSONObject): String {
        val source = body.optString("source", "")
        require(source.isNotEmpty()) { "import result is missing source" }
        return source
    }

    private fun requireCounts(body: JSONObject?, field: String): ChatImportStoredCounts {
        require(body != null) { "import result is missing $field" }
        return decodeCounts(body)
    }

    private fun decodeCounts(body: JSONObject): ChatImportStoredCounts = ChatImportStoredCounts(
        stored = body.optInt("stored", 0),
        skippedExcluded = body.optInt("skipped_excluded", 0),
        skippedDoNotRemember = body.optInt("skipped_do_not_remember", 0),
    )

    private fun decodeEras(body: JSONObject?): Map<String, Int> {
        if (body == null) return emptyMap()
        val eras = linkedMapOf<String, Int>()
        for (key in body.keys()) {
            if (eras.size >= MAX_ERAS) break
            eras[key] = body.optInt(key, 0)
        }
        return eras
    }

    private fun decodeRows(rows: JSONArray?): List<ChatImportPreviewRow> {
        if (rows == null) return emptyList()
        val decoded = mutableListOf<ChatImportPreviewRow>()
        val limit = minOf(rows.length(), MAX_PREVIEW_ROWS)
        for (index in 0 until limit) {
            val row = rows.optJSONObject(index) ?: continue
            val counts = row.optJSONObject("msg_counts")
            var messageCount = 0
            if (counts != null) {
                for (key in counts.keys()) messageCount += counts.optInt(key, 0)
            }
            decoded += ChatImportPreviewRow(
                conversationId = row.optString("conversation_id"),
                title = bounded(row.optString("title")),
                memoryScope = row.optString("memory_scope", "personal"),
                dated = row.optBoolean("dated", false),
                doNotRemember = row.optBoolean("is_do_not_remember", false),
                excluded = row.optBoolean("excluded", false),
                messageCount = messageCount,
            )
        }
        return decoded
    }

    private fun boundedIds(ids: JSONArray): List<String> {
        val decoded = mutableListOf<String>()
        val limit = minOf(ids.length(), MAX_PREVIEW_ROWS)
        for (index in 0 until limit) {
            val id = ids.optString(index, "")
            if (id.isNotEmpty()) decoded += id
        }
        return decoded
    }

    private fun optionalText(body: JSONObject, key: String): String? =
        if (body.has(key) && !body.isNull(key)) bounded(body.optString(key))
        else null

    private fun bounded(text: String): String = text.take(MAX_TEXT)
}
