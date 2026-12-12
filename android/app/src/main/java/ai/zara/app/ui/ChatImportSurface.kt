package ai.zara.app.ui

import ai.zara.app.chatimport.ChatImportForget
import ai.zara.app.chatimport.ChatImportIntent
import ai.zara.app.chatimport.ChatImportPreviewRow
import ai.zara.app.chatimport.ChatImportReport
import ai.zara.app.chatimport.ChatImportStage
import ai.zara.app.chatimport.ChatImportFlowState
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.padding
import androidx.compose.material3.Checkbox
import androidx.compose.material3.LinearProgressIndicator
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.runtime.Composable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.unit.dp

/**
 * Chat-history import flow (issue #539): SAF pick -> streaming detect ->
 * preview -> consent gate -> per-conversation exclusions -> progress ->
 * report -> consent-gated forget. The surface renders the [ChatImportFlowState]
 * projection only; parsing lives in ChatImportPayloads and transport in the
 * session driver. The stage strings are the desktop parity contract (#542).
 */
@Composable
internal fun ChatImportSurface(
    state: ChatImportFlowState?,
    onPickArchive: () -> Unit,
    onAction: (ChatImportIntent) -> Unit,
    onStartImport: () -> Unit,
    onConfirmForget: () -> Unit,
    padding: PaddingValues,
) {
    ScreenBody(padding) {
        ScreenTitle("Chat import", "Bring chat exports into the desktop runtime")
        val flow = state
        when {
            flow == null || flow.stage == null -> SectionCard("ARCHIVE") {
                MutedNotice(
                    "Pick a chat export archive (ChatGPT, Claude, Discord, opencode). " +
                        "It streams straight through to the desktop runtime — nothing is copied onto this device.",
                )
                androidx.compose.material3.Button(
                    modifier = Modifier.testTag("zara.chatimport.pick"),
                    enabled = true,
                    onClick = onPickArchive,
                ) { Text("Pick archive…") }
            }
            flow.error != null -> SectionCard("IMPORT PROBLEM") {
                Text(
                    flow.error.title,
                    color = LocalZaraTokens.current.error,
                    style = MaterialTheme.typography.titleSmall,
                )
                MutedNotice(flow.error.message)
                TextButton(
                    modifier = Modifier.testTag("zara.chatimport.dismiss"),
                    enabled = !flow.busy,
                    onClick = { onAction(ChatImportIntent.Dismissed) },
                ) { Text("Back to archive pick") }
            }
            else -> StageBody(
                stage = flow.stage,
                state = flow,
                onPickArchive = onPickArchive,
                onAction = onAction,
                onStartImport = onStartImport,
                onConfirmForget = onConfirmForget,
            )
        }
    }
}

@Composable
private fun StageBody(
    stage: ChatImportStage,
    state: ChatImportFlowState,
    onPickArchive: () -> Unit,
    onAction: (ChatImportIntent) -> Unit,
    onStartImport: () -> Unit,
    onConfirmForget: () -> Unit,
) {
    Column(modifier = Modifier.fillMaxWidth().testTag("zara.chatimport.stage.${stageLabel(stage)}")) {
        when (stage) {
            ChatImportStage.Detect -> SectionCard("DETECT") {
                MutedNotice("Streaming the archive to the desktop runtime; the provider is detected there.")
                state.archive?.let { KeyValueRow("file", it.displayName) }
                UploadProgress(state)
                TextButton(enabled = state.busy, onClick = { onAction(ChatImportIntent.CancelRequested) }) {
                    Text("Cancel transfer")
                }
            }
            ChatImportStage.Preview -> SectionCard("PREVIEW") {
                state.preview?.let { preview ->
                    KeyValueRow("provider", preview.provider)
                    KeyValueRow("conversations", preview.conversationCount.toString())
                    KeyValueRow("window", previewWindowLabel(preview.earliest, preview.latest, preview.undated))
                    KeyValueRow("model eras", preview.modelEras.entries.joinToString { "${it.key}: ${it.value}" })
                    preview.maskedEmail?.let { KeyValueRow("account", it) }
                    if (preview.consentHint != null) MutedNotice(preview.consentHint)
                    preview.rows.forEachIndexed { index, row -> PreviewRow(row, index) }
                    if (preview.truncated) {
                        MutedNotice("The preview lists the first ${preview.rows.size} conversations.")
                    }
                }
                TextButton(enabled = !state.busy, onClick = { onAction(ChatImportIntent.ConsentOpened) }) {
                    Text("Review consent")
                }
            }
            ChatImportStage.Consent -> SectionCard("CONSENT") {
                MutedNotice(
                    "Importing stores the previewed conversations into the desktop runtime's memory " +
                        "and the consented social corpus. Nothing is stored until you confirm twice.",
                )
                Row(
                    modifier = Modifier.fillMaxWidth().testTag("zara.chatimport.consent.ack"),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    Checkbox(
                        checked = state.consentAcknowledged,
                        onCheckedChange = { onAction(ChatImportIntent.ConsentAcknowledged(it)) },
                    )
                    Text("I reviewed the preview and consent to storing it", style = MaterialTheme.typography.bodyMedium)
                }
                TextButton(
                    enabled = state.consentAcknowledged,
                    onClick = { onAction(ChatImportIntent.ExclusionsOpened) },
                ) { Text("Choose exclusions") }
                TextButton(onClick = { onAction(ChatImportIntent.BackRequested) }) { Text("‹ Preview") }
            }
            ChatImportStage.Exclusions -> SectionCard("EXCLUSIONS") {
                MutedNotice(
                    "Deselected conversations are skipped. Conversations flagged " +
                        "do-not-remember are excluded by default.",
                )
                state.preview?.rows?.forEachIndexed { index, row ->
                    ExclusionRow(row, index, row.conversationId in state.excludedIds, onAction)
                }
                if (state.preview?.truncated == true) {
                    MutedNotice("Conversations beyond the preview window cannot be toggled individually.")
                }
                androidx.compose.material3.Button(
                    modifier = Modifier
                        .fillMaxWidth()
                        .padding(top = 8.dp)
                        .testTag("zara.chatimport.start"),
                    enabled = state.canStartImport,
                    onClick = onStartImport,
                ) {
                    Text("Start import (stores the kept conversations)")
                }
                TextButton(onClick = { onAction(ChatImportIntent.BackRequested) }) { Text("‹ Consent") }
            }
            ChatImportStage.Progress -> SectionCard("PROGRESS") {
                LinearProgressIndicator(modifier = Modifier.fillMaxWidth())
                MutedNotice("The desktop runtime is parsing and storing the archive. This can take a while.")
            }
            ChatImportStage.Report -> SectionCard("REPORT") {
                when (val report = state.report) {
                    is ChatImportReport.Imported -> {
                        KeyValueRow("provider", report.source)
                        KeyValueRow(
                            "stored",
                            "${report.personal.stored} personal" + (report.social?.let { ", ${it.stored} social" } ?: ""),
                        )
                        KeyValueRow("skipped", "${report.personal.skippedExcluded} excluded, ${report.personal.skippedDoNotRemember} do-not-remember")
                        MutedNotice(report.forgetHint)
                        ForgetAction(state, onAction)
                    }
                    is ChatImportReport.Partial -> Column(
                        modifier = Modifier.fillMaxWidth().testTag("zara.chatimport.partial"),
                    ) {
                        Text(
                            "Import failed before completion",
                            color = LocalZaraTokens.current.error,
                            style = MaterialTheme.typography.titleSmall,
                        )
                        MutedNotice(report.message)
                        KeyValueRow("partial state", partialStateLabel(report))
                        MutedNotice(report.recoveryHint)
                        ForgetAction(state, onAction)
                    }
                    is ChatImportReport.Failure -> {
                        Text(
                            "Import failed",
                            color = LocalZaraTokens.current.error,
                            style = MaterialTheme.typography.titleSmall,
                        )
                        MutedNotice(report.message)
                        if (report.recoveryHint != null) {
                            MutedNotice(report.recoveryHint)
                            ForgetAction(state, onAction)
                        }
                    }
                    null -> MutedNotice("No report yet.")
                }
                TextButton(enabled = !state.busy, onClick = { onAction(ChatImportIntent.Dismissed) }) {
                    Text("Import another archive")
                }
            }
            ChatImportStage.Forget -> SectionCard("FORGET") {
                state.forget?.let { forget ->
                    when (forget.kind) {
                        ChatImportForget.Kind.PREVIEW -> {
                            forget.wouldPurgeRecords?.let { KeyValueRow("would purge", "$it records") }
                            forget.consentHint?.let { MutedNotice(it) }
                            androidx.compose.material3.Button(
                                modifier = Modifier
                                    .fillMaxWidth()
                                    .padding(top = 8.dp)
                                    .testTag("zara.chatimport.forget.confirm"),
                                enabled = !state.busy,
                                onClick = onConfirmForget,
                            ) { Text("Confirm forget (removes imported data)") }
                            TextButton(onClick = { onAction(ChatImportIntent.BackRequested) }) { Text("‹ Report") }
                        }
                        ChatImportForget.Kind.PURGED -> {
                            KeyValueRow("deleted", forget.deleted?.toString() ?: "0")
                            MutedNotice("The import was purged from the imported stores and the plugin manifest.")
                            TextButton(enabled = !state.busy, onClick = { onAction(ChatImportIntent.Dismissed) }) {
                                Text("Done")
                            }
                        }
                    }
                } ?: MutedNotice("Preparing the forget preview…")
            }
        }
    }
}

@Composable
private fun UploadProgress(state: ChatImportFlowState) {
    val total = state.uploadTotalBytes
    when {
        total != null && total > 0 -> {
            LinearProgressIndicator(
                progress = { (state.uploadSentBytes.toFloat() / total.toFloat()).coerceIn(0f, 1f) },
                modifier = Modifier.fillMaxWidth(),
            )
            KeyValueRow("transferred", "${state.uploadSentBytes} / $total bytes")
        }
        else -> KeyValueRow("transferred", "${state.uploadSentBytes} bytes")
    }
}

@Composable
private fun PreviewRow(row: ChatImportPreviewRow, index: Int) {
    Column(modifier = Modifier.fillMaxWidth().padding(vertical = 2.dp).testTag("zara.chatimport.preview.$index")) {
        Row(verticalAlignment = Alignment.CenterVertically) {
            Text(
                row.title.ifBlank { "(untitled)" },
                modifier = Modifier.weight(1f),
                style = MaterialTheme.typography.bodyMedium,
            )
            if (row.doNotRemember) {
                Text(
                    "do-not-remember",
                    color = LocalZaraTokens.current.warning,
                    style = MaterialTheme.typography.labelSmall,
                )
            }
        }
        MutedNotice(
            listOfNotNull(
                row.memoryScope,
                if (row.dated) null else "undated",
                "${row.messageCount} messages",
            ).joinToString(" · "),
        )
    }
}

@Composable
private fun ExclusionRow(
    row: ChatImportPreviewRow,
    index: Int,
    excluded: Boolean,
    onAction: (ChatImportIntent) -> Unit,
) {
    Row(
        modifier = Modifier.fillMaxWidth().testTag("zara.chatimport.row"),
        verticalAlignment = Alignment.CenterVertically,
    ) {
        Checkbox(
            checked = excluded,
            onCheckedChange = { onAction(ChatImportIntent.ExclusionToggled(row.conversationId, it)) },
        )
        Column(modifier = Modifier.weight(1f)) {
            Text(row.title.ifBlank { "(untitled)" }, style = MaterialTheme.typography.bodyMedium)
            Text(
                row.conversationId,
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.labelSmall,
            )
        }
        if (row.doNotRemember) {
            Text(
                "do-not-remember",
                color = LocalZaraTokens.current.warning,
                style = MaterialTheme.typography.labelSmall,
            )
        }
    }
}

@Composable
private fun ForgetAction(state: ChatImportFlowState, onAction: (ChatImportIntent) -> Unit) {
    TextButton(
        modifier = Modifier.testTag("zara.chatimport.forget"),
        enabled = state.canForget,
        onClick = { onAction(ChatImportIntent.ForgetRequested) },
    ) { Text("Forget this import") }
}

private fun previewWindowLabel(earliest: String?, latest: String?, undated: Int): String =
    buildString {
        append(earliest ?: "unknown")
        append(" → ")
        append(latest ?: "unknown")
        if (undated > 0) append(" ($undated undated)")
    }

private fun partialStateLabel(report: ChatImportReport.Partial): String = buildString {
    report.social?.let { append("${it.stored} social stored") }
    report.personal?.let {
        if (isNotEmpty()) append("; ")
        append("${it.stored} personal stored")
    }
    if (isEmpty()) append("nothing was stored")
}

/** The exact parity strings (#542 pins the set) rendered as the stage tag and label. */
internal fun stageLabel(stage: ChatImportStage): String = when (stage) {
    ChatImportStage.Detect -> "detect"
    ChatImportStage.Preview -> "preview"
    ChatImportStage.Consent -> "consent"
    ChatImportStage.Exclusions -> "exclusions"
    ChatImportStage.Progress -> "progress"
    ChatImportStage.Report -> "report"
    ChatImportStage.Forget -> "forget"
}
