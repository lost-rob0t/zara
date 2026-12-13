"""Chat-history import flow contract (issue #539): android source-level pins.

Second layer behind the JVM contract tests (ChatImportSurfaceContractTest,
ChatImportStagesTest): pins the exact parity stage strings (#542 will build
on this set), the SAF streaming invariants, the dual-flag consent gate, the
proper excluded-ids list, the distinct partial-failure rendering with a
forget affordance, and the interrupted-run fail-clean restore.
"""
from __future__ import annotations

from pathlib import Path
import unittest

ROOT = Path(__file__).resolve().parents[1]
ANDROID = ROOT / "android/app/src/main/java/ai/zara/app"

# The parity stage set (#542 pins these exact strings, in flow order).
PARITY_STAGES = ("detect", "preview", "consent", "exclusions", "progress", "report", "forget")


def read(*parts: str) -> str:
    return (ANDROID.joinpath(*parts)).read_text(encoding="utf-8")


class ChatImportStageParityTest(unittest.TestCase):
    def test_state_machine_declares_exactly_the_parity_stage_set(self) -> None:
        source = read("chatimport/ChatImportStages.kt")
        for stage in PARITY_STAGES:
            self.assertIn(f'("{stage}")', source, stage)
        self.assertIn(
            'Detect("detect"),', source,
            "detect must come first: the transfer and provider detection precede the preview",
        )

    def test_the_surface_renders_every_parity_stage_string(self) -> None:
        surface = read("ui/ChatImportSurface.kt")
        for stage in PARITY_STAGES:
            self.assertIn(f'"{stage}"', surface, stage)


class ChatImportSafStreamingTest(unittest.TestCase):
    def test_the_archive_is_picked_through_saf_with_a_persistable_read_permission(self) -> None:
        activity = read("MainActivity.kt")
        self.assertIn("ActivityResultContracts.OpenDocument()", activity)
        self.assertIn("takePersistableUriPermission", activity)
        self.assertIn("FLAG_GRANT_READ_URI_PERMISSION", activity)
        self.assertIn('"application/zip"', activity)

    def test_the_archive_is_never_copied_or_fully_buffered(self) -> None:
        stream = read("chatimport/SafArchiveStream.kt")
        self.assertNotIn("readBytes()", stream)
        self.assertNotIn("readAllBytes", stream)
        self.assertIn("input.close()", stream, "the resolver stream must close in a finally block")
        self.assertIn("MessageDigest.getInstance", stream, "sha256 is computed incrementally")
        activity = read("MainActivity.kt")
        self.assertNotIn("openInputStream(uri).readBytes()", activity)
        session = read("AndroidAppSession.kt")
        self.assertIn("contentResolver.openInputStream", session)
        self.assertNotIn("openInputStream(uri).readBytes()", session)

    def test_the_uploader_is_stop_and_wait_with_a_bounded_chunk(self) -> None:
        uploader = read("chatimport/ChatImportUploader.kt")
        chunking = read("chatimport/SafArchiveStream.kt")
        self.assertIn("minOf(chunkSize, accepted.chunkSize)", uploader)
        self.assertIn("PREFERRED_CHUNK_SIZE = 512 * 1024", chunking)
        self.assertIn("MAX_CHUNK_SIZE = 1024 * 1024", chunking)


class ChatImportConsentGateTest(unittest.TestCase):
    def test_the_real_run_sends_both_consent_flags_explicitly(self) -> None:
        session = read("AndroidAppSession.kt")
        self.assertIn("dryRun = true,", session, "the preview call must stay a dry run")
        self.assertIn("dryRun = false,", session, "the real run flips dry_run explicitly")
        self.assertIn("consent = true,", session, "the real run flips consent explicitly")
        self.assertIn("consent = false,", session, "the preview call never consents")

    def test_start_is_refused_until_the_dual_gate_passes(self) -> None:
        stages = read("chatimport/ChatImportStages.kt")
        self.assertIn("stage == ChatImportStage.Exclusions && consentAcknowledged && !busy", stages)
        surface = read("ui/ChatImportSurface.kt")
        self.assertIn("state.canStartImport", surface)

    def test_excluded_ids_travel_as_a_proper_list(self) -> None:
        session = read("AndroidAppSession.kt")
        self.assertIn("excludeConversationIds = started.excludedIds.toList(),", session)
        wire = read("runtime/ZaraImportWire.kt")
        self.assertIn("exclude_conversation_ids", wire)
        self.assertNotIn("excludeConversationIds: String,", wire)


class ChatImportReportRenderingTest(unittest.TestCase):
    def test_partial_failures_render_distinctly_with_a_forget_affordance(self) -> None:
        surface = read("ui/ChatImportSurface.kt")
        self.assertIn("is ChatImportReport.Partial", surface)
        self.assertIn('testTag("zara.chatimport.partial")', surface)
        self.assertIn('testTag("zara.chatimport.forget")', surface)

    def test_the_masked_email_is_rendered_never_reconstructed(self) -> None:
        models = read("chatimport/ChatImportModels.kt")
        surface = read("ui/ChatImportSurface.kt")
        self.assertIn("account_email_masked", models)
        self.assertIn("maskedEmail", surface)
        self.assertNotIn("unmask", models.lower())
        self.assertNotIn("unmask", surface.lower())

    def test_do_not_remember_rows_are_excluded_by_default(self) -> None:
        stages = read("chatimport/ChatImportStages.kt")
        self.assertIn("excludedIds = intent.preview.doNotRememberIds.toSet(),", stages)

    def test_dry_run_refusals_reach_the_report_with_the_plugin_message(self) -> None:
        stages = read("chatimport/ChatImportStages.kt")
        session = read("AndroidAppSession.kt")
        self.assertIn("data class PreviewRefused", stages)
        self.assertIn("ChatImportIntent.PreviewRefused", session)
        self.assertIn("parseReport(resultJson)", session)


class ChatImportLifecycleContractTest(unittest.TestCase):
    def test_process_death_restores_a_fail_clean_report(self) -> None:
        session = read("AndroidAppSession.kt")
        stages = read("chatimport/ChatImportStages.kt")
        self.assertIn("ChatImportRunJournal", session)
        self.assertIn("ChatImportFlowState.interrupted(", session)
        self.assertIn("may be partially stored", stages)
        self.assertIn("Forget", stages)

    def test_permission_revocation_fails_clean_with_an_actionable_message(self) -> None:
        session = read("AndroidAppSession.kt")
        self.assertIn("Archive access revoked", session)
        self.assertIn("Pick the archive again", session)

    def test_daemon_and_plugin_gaps_are_actionable(self) -> None:
        session = read("AndroidAppSession.kt")
        self.assertIn("desktop runtime does not support chat-history import", session)
        self.assertIn("chat-import plugin", session)
        self.assertIn("Connect to the paired desktop runtime", session)

    def test_the_ui_holds_no_parsing_logic(self) -> None:
        surface = read("ui/ChatImportSurface.kt")
        self.assertNotIn("JSONObject", surface)
        self.assertNotIn("org.json", surface)


class ChatImportNavigationEntryTest(unittest.TestCase):
    def test_the_flow_is_a_settings_route_entered_from_the_plugin_card(self) -> None:
        navigation = read("ui/AppNavigation.kt")
        shell = read("ui/ZaraApp.kt")
        plugins = read("ui/PluginsSurface.kt")
        self.assertIn('ChatImport(AppMenu.Settings, "Chat import")', navigation)
        self.assertIn("AppRoute.ChatImport -> AppSurface.ChatImport", shell)
        self.assertIn("AppSurface.ChatImport -> ChatImportSurface(", shell)
        self.assertIn("onImportChatHistory", plugins)
        self.assertIn("Import chat history", plugins)
        self.assertIn('"zara-chat-import"', plugins)


if __name__ == "__main__":
    unittest.main()
