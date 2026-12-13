package ai.zara.app.chatimport

/**
 * The android chat-history import flow state machine (issue #539).
 *
 * The stage wire strings are the desktop parity contract (#542) and must
 * stay exactly: detect, preview, consent, exclusions, progress, report,
 * forget. This file is pure Kotlin: no Android and no parsing — payloads
 * arrive already decoded by [ChatImportPayloads].
 */
enum class ChatImportStage(val wire: String) {
    Detect("detect"),
    Preview("preview"),
    Consent("consent"),
    Exclusions("exclusions"),
    Progress("progress"),
    Report("report"),
    Forget("forget"),
}

/** The picked SAF archive; [uri] is the persistable content:// uri string. */
data class ChatImportArchiveRef(
    val uri: String,
    val displayName: String,
    val sizeBytes: Long?,
)

/** Actionable failure surface: every error names what happened and what to do. */
data class ChatImportError(
    val title: String,
    val message: String,
    val retryable: Boolean,
)

sealed interface ChatImportIntent {
    data class ArchivePicked(val archive: ChatImportArchiveRef) : ChatImportIntent
    data class UploadProgressed(val sentBytes: Long, val totalBytes: Long?) : ChatImportIntent
    data class PreviewArrived(val preview: ChatImportPreview) : ChatImportIntent
    data object ConsentOpened : ChatImportIntent
    data class ConsentAcknowledged(val acknowledged: Boolean) : ChatImportIntent
    data object ExclusionsOpened : ChatImportIntent
    data class ExclusionToggled(val conversationId: String, val excluded: Boolean) : ChatImportIntent
    data object BackRequested : ChatImportIntent
    data object ImportStarted : ChatImportIntent
    data class RunArrived(val report: ChatImportReport) : ChatImportIntent

    /** The dry-run probe returned the plugin's refusal (wrong file type, corrupt archive) verbatim. */
    data class PreviewRefused(val report: ChatImportReport) : ChatImportIntent
    data class Failed(val error: ChatImportError) : ChatImportIntent
    data object CancelRequested : ChatImportIntent
    data object ForgetRequested : ChatImportIntent
    data class ForgetArrived(val forget: ChatImportForget) : ChatImportIntent

    /** Second forget gesture: the previewed purge is confirmed for real (consent=true). */
    data object ForgetConfirmed : ChatImportIntent
    data object Dismissed : ChatImportIntent
}

data class ChatImportFlowState(
    val stage: ChatImportStage? = null,
    val archive: ChatImportArchiveRef? = null,
    val uploadSentBytes: Long = 0,
    val uploadTotalBytes: Long? = null,
    val preview: ChatImportPreview? = null,
    val consentAcknowledged: Boolean = false,
    val excludedIds: Set<String> = emptySet(),
    val report: ChatImportReport? = null,
    val forget: ChatImportForget? = null,
    val error: ChatImportError? = null,
    val busy: Boolean = false,
) {
    companion object {
        fun idle(): ChatImportFlowState = ChatImportFlowState()

        /**
         * Fail-clean restore after process death: a real ingest started but
         * never reported. It is reported as failed with a recovery_hint
         * forget affordance — never as success, never half-indexed.
         */
        fun interrupted(source: String?): ChatImportFlowState = ChatImportFlowState(
            stage = ChatImportStage.Report,
            report = ChatImportReport.Failure(
                source = source,
                message = "The previous import was interrupted before completion and may be partially stored.",
                recoveryHint = "Forget this source to remove any partially stored records, then re-run the import.",
            ),
        )
    }

    /** Dual-flag gate: consent acknowledged AND an explicit start on the exclusions stage. */
    val canStartImport: Boolean
        get() = stage == ChatImportStage.Exclusions && consentAcknowledged && !busy

    /** The report offers a forget affordance for imported, partial, and interrupted outcomes. */
    val canForget: Boolean
        get() = stage == ChatImportStage.Report && !busy && report.let {
            it is ChatImportReport.Imported || it is ChatImportReport.Partial ||
                (it as? ChatImportReport.Failure)?.recoveryHint != null
        }
}

fun reduceChatImport(state: ChatImportFlowState, intent: ChatImportIntent): ChatImportFlowState {
    val stage = state.stage
    return when (intent) {
        is ChatImportIntent.ArchivePicked -> ChatImportFlowState(
            stage = ChatImportStage.Detect,
            archive = intent.archive,
            busy = true,
        )
        is ChatImportIntent.UploadProgressed ->
            if (stage == ChatImportStage.Detect && state.busy) {
                state.copy(uploadSentBytes = intent.sentBytes, uploadTotalBytes = intent.totalBytes)
            } else {
                state
            }
        is ChatImportIntent.PreviewArrived ->
            if (stage == ChatImportStage.Detect && state.busy) {
                state.copy(
                    stage = ChatImportStage.Preview,
                    preview = intent.preview,
                    busy = false,
                    error = null,
                    excludedIds = intent.preview.doNotRememberIds.toSet(),
                )
            } else {
                state
            }
        ChatImportIntent.ConsentOpened ->
            if (stage == ChatImportStage.Preview) state.copy(stage = ChatImportStage.Consent) else state
        is ChatImportIntent.ConsentAcknowledged ->
            if (stage == ChatImportStage.Consent) state.copy(consentAcknowledged = intent.acknowledged) else state
        ChatImportIntent.ExclusionsOpened ->
            if (stage == ChatImportStage.Consent && state.consentAcknowledged) {
                state.copy(stage = ChatImportStage.Exclusions)
            } else {
                state
            }
        is ChatImportIntent.ExclusionToggled ->
            if (stage == ChatImportStage.Exclusions) {
                val updated = state.excludedIds.toMutableSet()
                if (intent.excluded) updated += intent.conversationId else updated -= intent.conversationId
                state.copy(excludedIds = updated)
            } else {
                state
            }
        ChatImportIntent.BackRequested -> when (stage) {
            ChatImportStage.Exclusions -> state.copy(stage = ChatImportStage.Consent)
            ChatImportStage.Consent -> state.copy(stage = ChatImportStage.Preview)
            ChatImportStage.Forget -> state.copy(stage = ChatImportStage.Report)
            else -> state
        }
        ChatImportIntent.ImportStarted ->
            if (state.canStartImport) {
                state.copy(stage = ChatImportStage.Progress, busy = true, error = null)
            } else {
                state
            }
        is ChatImportIntent.RunArrived ->
            if (stage == ChatImportStage.Progress && state.busy) {
                state.copy(stage = ChatImportStage.Report, report = intent.report, busy = false)
            } else {
                state
            }
        is ChatImportIntent.PreviewRefused ->
            if (stage == ChatImportStage.Detect && state.busy) {
                state.copy(stage = ChatImportStage.Report, report = intent.report, busy = false)
            } else {
                state
            }
        is ChatImportIntent.Failed ->
            if (stage != null) state.copy(error = intent.error, busy = false) else state
        ChatImportIntent.CancelRequested ->
            if (stage == ChatImportStage.Detect && state.busy) {
                state.copy(
                    busy = false,
                    error = ChatImportError(
                        title = "Import cancelled",
                        message = "Import cancelled before any data was stored: nothing was stored. " +
                            "Pick the archive again to restart the import.",
                        retryable = true,
                    ),
                )
            } else {
                state
            }
        ChatImportIntent.ForgetRequested ->
            if (state.canForget) {
                state.copy(stage = ChatImportStage.Forget, forget = null, busy = true)
            } else {
                state
            }
        is ChatImportIntent.ForgetArrived ->
            if (stage == ChatImportStage.Forget && state.busy) {
                state.copy(forget = intent.forget, busy = false)
            } else {
                state
            }
        ChatImportIntent.ForgetConfirmed ->
            if (stage == ChatImportStage.Forget && !state.busy && state.forget?.kind == ChatImportForget.Kind.PREVIEW) {
                state.copy(busy = true)
            } else {
                state
            }
        ChatImportIntent.Dismissed -> ChatImportFlowState.idle()
    }
}
