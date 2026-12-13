package ai.zara.app.chatimport

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * The chat-import flow state machine (issue #539). Stage wire strings are the
 * desktop parity contract (#542) and must stay exactly: detect, preview,
 * consent, exclusions, progress, report, forget.
 */
class ChatImportStagesTest {

    private fun preview(flaggedId: String = "id-3") = ChatImportPreview(
        provider = "chatgpt",
        path = "/scratch/threads.zip",
        exportSha = "abc",
        conversationCount = 3,
        earliest = "2024-11-15",
        latest = "2026-12-09",
        undated = 1,
        modelEras = mapOf("gpt-4o" to 3),
        personalCount = 2,
        socialCount = 1,
        maskedEmail = "u***@e***",
        doNotRememberIds = listOf(flaggedId),
        rows = listOf(
            ChatImportPreviewRow("id-1", "First", "personal", dated = true, doNotRemember = false, excluded = false, messageCount = 4),
            ChatImportPreviewRow("id-2", "Second", "personal", dated = true, doNotRemember = false, excluded = false, messageCount = 2),
            ChatImportPreviewRow(flaggedId, "Third", "social", dated = false, doNotRemember = true, excluded = false, messageCount = 0),
        ),
        truncated = false,
        consentHint = "dry-run preview: nothing was stored.",
    )

    private fun picked() = reduceChatImport(
        ChatImportFlowState.idle(),
        ChatImportIntent.ArchivePicked(ChatImportArchiveRef("content://archive/threads.zip", "threads.zip", 1024L)),
    )

    private fun previewed() = reduceChatImport(picked(), ChatImportIntent.PreviewArrived(preview()))
    private fun consented(acknowledged: Boolean = true) =
        reduceChatImport(reduceChatImport(previewed(), ChatImportIntent.ConsentOpened), ChatImportIntent.ConsentAcknowledged(acknowledged))
    private fun exclusions(acknowledged: Boolean = true) =
        reduceChatImport(consented(acknowledged), ChatImportIntent.ExclusionsOpened)

    @Test fun `stage wire strings are exactly the parity set in order`() {
        assertEquals(
            listOf("detect", "preview", "consent", "exclusions", "progress", "report", "forget"),
            ChatImportStage.entries.map(ChatImportStage::wire),
        )
    }

    @Test fun `picked archive moves to detect with a clean slate`() {
        val state = picked()
        assertEquals(ChatImportStage.Detect, state.stage)
        assertEquals("threads.zip", state.archive!!.displayName)
        assertEquals(true, state.busy)
        assertNull(state.preview)
        assertNull(state.report)
        assertEquals(true, state.excludedIds.isEmpty())
    }

    @Test fun `upload progress updates only during detect`() {
        val progressing = reduceChatImport(picked(), ChatImportIntent.UploadProgressed(512L, 1024L))
        assertEquals(512L, progressing.uploadSentBytes)
        assertEquals(1024L, progressing.uploadTotalBytes)
        val ignored = reduceChatImport(previewed(), ChatImportIntent.UploadProgressed(9L, 9L))
        assertEquals(0L, ignored.uploadSentBytes)
    }

    @Test fun `preview arrival defaults do-not-remember rows to excluded`() {
        val state = previewed()
        assertEquals(ChatImportStage.Preview, state.stage)
        assertEquals(false, state.busy)
        assertEquals(setOf("id-3"), state.excludedIds)
        assertEquals("u***@e***", state.preview!!.maskedEmail)
    }

    @Test fun `consent opens from preview and acknowledgement toggles there`() {
        val consent = reduceChatImport(previewed(), ChatImportIntent.ConsentOpened)
        assertEquals(ChatImportStage.Consent, consent.stage)
        assertEquals(false, consent.consentAcknowledged)
        assertEquals(true, reduceChatImport(consent, ChatImportIntent.ConsentAcknowledged(true)).consentAcknowledged)
        assertEquals(false, reduceChatImport(consent, ChatImportIntent.ConsentAcknowledged(true)).let {
            reduceChatImport(it, ChatImportIntent.ConsentAcknowledged(false))
        }.consentAcknowledged)
        assertEquals(
            false,
            reduceChatImport(previewed(), ChatImportIntent.ConsentAcknowledged(true)).consentAcknowledged,
        )
    }

    @Test fun `exclusions require the consent acknowledgement`() {
        val refused = reduceChatImport(consented(acknowledged = false), ChatImportIntent.ExclusionsOpened)
        assertEquals(ChatImportStage.Consent, refused.stage)
        val opened = reduceChatImport(consented(), ChatImportIntent.ExclusionsOpened)
        assertEquals(ChatImportStage.Exclusions, opened.stage)
    }

    @Test fun `exclusion toggles work only in the exclusions stage`() {
        val toggled = reduceChatImport(exclusions(), ChatImportIntent.ExclusionToggled("id-1", true))
        assertEquals(setOf("id-1", "id-3"), toggled.excludedIds)
        val untoggled = reduceChatImport(toggled, ChatImportIntent.ExclusionToggled("id-3", false))
        assertEquals(setOf("id-1"), untoggled.excludedIds)
        assertEquals(
            setOf("id-3"),
            reduceChatImport(previewed(), ChatImportIntent.ExclusionToggled("id-1", true)).excludedIds,
        )
    }

    @Test fun `import start requires the dual gate of consent and explicit start`() {
        val withoutAck = reduceChatImport(exclusions(acknowledged = false), ChatImportIntent.ImportStarted)
        assertEquals(ChatImportStage.Consent, withoutAck.stage)
        val started = reduceChatImport(exclusions(), ChatImportIntent.ImportStarted)
        assertEquals(ChatImportStage.Progress, started.stage)
        assertEquals(true, started.busy)
        assertEquals(false, started.canStartImport)
    }

    @Test fun `run result lands in report and clears busy`() {
        val report = ChatImportReport.Imported(
            source = "chatgpt",
            exportSha = "abc",
            personal = ChatImportStoredCounts(9, 2, 1),
            social = ChatImportStoredCounts(4, 0, 0),
            forgetHint = "forget_chat_import(source='chatgpt')",
        )
        val state = reduceChatImport(exclusions(), ChatImportIntent.ImportStarted).let {
            reduceChatImport(it, ChatImportIntent.RunArrived(report))
        }
        assertEquals(ChatImportStage.Report, state.stage)
        assertEquals(false, state.busy)
        assertEquals(report, state.report)
    }

    @Test fun `back navigation walks exclusions to consent to preview`() {
        val toConsent = reduceChatImport(exclusions(), ChatImportIntent.BackRequested)
        assertEquals(ChatImportStage.Consent, toConsent.stage)
        val toPreview = reduceChatImport(toConsent, ChatImportIntent.BackRequested)
        assertEquals(ChatImportStage.Preview, toPreview.stage)
        val stays = reduceChatImport(toPreview, ChatImportIntent.BackRequested)
        assertEquals(ChatImportStage.Preview, stays.stage)
    }

    @Test fun `cancel during detect fails clean with nothing stored`() {
        val cancelled = reduceChatImport(picked(), ChatImportIntent.CancelRequested)
        assertEquals(ChatImportStage.Detect, cancelled.stage)
        assertEquals(false, cancelled.busy)
        assertEquals(true, cancelled.error!!.message.contains("cancelled"))
        assertTrue(cancelled.error!!.message.contains("nothing was stored"))
    }

    @Test fun `failures set an actionable error without discarding the stage`() {
        val failed = reduceChatImport(
            picked(),
            ChatImportIntent.Failed(ChatImportError("Transfer failed", "The desktop runtime refused chunk 12. Check the connection and pick the archive again.", retryable = true)),
        )
        assertEquals(ChatImportStage.Detect, failed.stage)
        assertEquals(false, failed.busy)
        assertTrue(failed.error!!.message.contains("pick the archive again"))
    }

    @Test fun `forget opens from report and lands its result`() {
        val reported = reduceChatImport(exclusions(), ChatImportIntent.ImportStarted).let {
            reduceChatImport(
                it,
                ChatImportIntent.RunArrived(
                    ChatImportReport.Imported("chatgpt", "abc", ChatImportStoredCounts(9, 0, 0), null, "forget_chat_import(source='chatgpt')"),
                ),
            )
        }
        val opening = reduceChatImport(reported, ChatImportIntent.ForgetRequested)
        assertEquals(ChatImportStage.Forget, opening.stage)
        assertEquals(true, opening.busy)
        val arrived = reduceChatImport(
            opening,
            ChatImportIntent.ForgetArrived(ChatImportForget(ChatImportForget.Kind.PREVIEW, wouldPurgeRecords = 13, deleted = null, consentHint = "pass consent=true to purge.")),
        )
        assertEquals(ChatImportForget.Kind.PREVIEW, arrived.forget!!.kind)
        assertEquals(false, arrived.busy)
        assertEquals(
            ChatImportStage.Preview,
            reduceChatImport(previewed(), ChatImportIntent.ForgetRequested).stage,
        )
    }

    @Test fun `dismiss resets to idle from any stage`() {
        assertEquals(
            ChatImportFlowState.idle(),
            reduceChatImport(previewed(), ChatImportIntent.Dismissed),
        )
        assertNull(reduceChatImport(previewed(), ChatImportIntent.Dismissed).stage)
    }

    @Test fun `interrupted restore reports failed with a forget affordance`() {
        val restored = ChatImportFlowState.interrupted("chatgpt")
        assertEquals(ChatImportStage.Report, restored.stage)
        val report = restored.report as ChatImportReport.Failure
        assertTrue(report.message.contains("interrupted"))
        assertTrue(report.message.contains("may be partially stored"))
        assertTrue(report.recoveryHint!!.contains("Forget"))
        assertEquals("chatgpt", report.source)
    }

    @Test fun `dry-run refusal lands in report with the plugin's verbatim message`() {
        val refused = ChatImportReport.Failure(
            source = null,
            message = "could not detect a provider for the export: unsupported archive",
        )
        val state = reduceChatImport(picked(), ChatImportIntent.PreviewRefused(refused))
        assertEquals(ChatImportStage.Report, state.stage)
        assertEquals(false, state.busy)
        assertEquals(refused, state.report)
        assertEquals(
            ChatImportStage.Preview,
            reduceChatImport(previewed(), ChatImportIntent.PreviewRefused(refused)).stage,
        )
    }

    @Test fun `forget confirmed re-enters busy for the consented purge`() {
        val forget = ChatImportForget(ChatImportForget.Kind.PREVIEW, wouldPurgeRecords = 13, deleted = null, consentHint = "pass consent=true to purge.")
        val previewed = reduceChatImport(picked(), ChatImportIntent.PreviewArrived(preview())).let {
            reduceChatImport(it, ChatImportIntent.ConsentOpened)
        }.let {
            reduceChatImport(it, ChatImportIntent.ConsentAcknowledged(true))
        }.let {
            reduceChatImport(it, ChatImportIntent.ExclusionsOpened)
        }.let {
            reduceChatImport(it, ChatImportIntent.ImportStarted)
        }.let {
            reduceChatImport(
                it,
                ChatImportIntent.RunArrived(
                    ChatImportReport.Imported("chatgpt", "abc", ChatImportStoredCounts(9, 0, 0), null, "forget_chat_import(source='chatgpt')"),
                ),
            )
        }.let {
            reduceChatImport(it, ChatImportIntent.ForgetRequested)
        }.let {
            reduceChatImport(it, ChatImportIntent.ForgetArrived(forget))
        }
        assertEquals(ChatImportForget.Kind.PREVIEW, previewed.forget!!.kind)
        val confirmed = reduceChatImport(previewed, ChatImportIntent.ForgetConfirmed)
        assertEquals(true, confirmed.busy)
        val purged = reduceChatImport(
            confirmed,
            ChatImportIntent.ForgetArrived(ChatImportForget(ChatImportForget.Kind.PURGED, wouldPurgeRecords = null, deleted = 13, consentHint = null)),
        )
        assertEquals(ChatImportForget.Kind.PURGED, purged.forget!!.kind)
        assertEquals(false, purged.busy)
    }

    @Test fun `canStartImport reflects the full dual gate`() {
        assertEquals(false, ChatImportFlowState.idle().canStartImport)
        assertEquals(false, exclusions(acknowledged = false).canStartImport)
        assertEquals(true, exclusions().canStartImport)
        val busyStart = reduceChatImport(exclusions(), ChatImportIntent.ImportStarted)
        assertEquals(false, busyStart.canStartImport)
    }

    @Test fun `permission revocation during detect fails clean with an actionable message`() {
        val revoked = reduceChatImport(
            picked(),
            ChatImportIntent.Failed(
                ChatImportError(
                    "Archive access revoked",
                    "Android revoked access to the selected archive (it may have moved or been deleted). Pick the archive again.",
                    retryable = true,
                ),
            ),
        )
        assertEquals(ChatImportStage.Detect, revoked.stage)
        assertEquals(true, revoked.error!!.retryable)
    }
}
