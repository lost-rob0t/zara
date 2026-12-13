package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Chat-history import flow contract (issue #539): the plugins/settings
 * surface entry, the seven parity stage strings (#542 pins the set), SAF
 * streaming without app-storage copies, the dual-flag consent gate, the
 * distinct partial-failure rendering with a forget affordance, and the
 * lifecycle-safe interrupted-report restore. Mirrors
 * t/test_android_chat_import_contract.py.
 */
class ChatImportSurfaceContractTest {

    private val chatImportSurface =
        File("src/main/java/ai/zara/app/ui/ChatImportSurface.kt").readText()
    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val pluginsSurface =
        File("src/main/java/ai/zara/app/ui/PluginsSurface.kt").readText()
    private val appNavigation =
        File("src/main/java/ai/zara/app/ui/AppNavigation.kt").readText()
    private val mainActivity =
        File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val appSession =
        File("src/main/java/ai/zara/app/AndroidAppSession.kt").readText()

    @Test fun `chat import is a real settings route wired into the app shell`() {
        assertTrue(appNavigation.contains("ChatImport(AppMenu.Settings, \"Chat import\")"))
        assertTrue(zaraApp.contains("ChatImport(\"Chat import\", \"⇪\")"))
        assertTrue(zaraApp.contains("AppRoute.ChatImport -> AppSurface.ChatImport"))
        assertTrue(zaraApp.contains("AppSurface.ChatImport -> ChatImportSurface("))
    }

    @Test fun `the plugins surface offers the entry on the chat-import plugin card`() {
        assertTrue(pluginsSurface.contains("onImportChatHistory: () -> Unit"))
        assertTrue(pluginsSurface.contains("Import chat history"))
    }

    @Test fun `all seven parity stages render their exact wire strings`() {
        for (stage in listOf("detect", "preview", "consent", "exclusions", "progress", "report", "forget")) {
            assertTrue(
                "stage $stage must render its wire string",
                chatImportSurface.contains("\"$stage\""),
            )
        }
    }

    @Test fun `the archive is picked through SAF and never copied into app storage`() {
        assertTrue(mainActivity.contains("ActivityResultContracts.OpenDocument()"))
        assertTrue(mainActivity.contains("takePersistableUriPermission"))
        assertTrue(mainActivity.contains("\"application/zip\""))
        // The URI travels to the session; the activity never buffers the archive.
        assertFalse(mainActivity.contains("importArchivePicker") && mainActivity.contains("openInputStream(uri).readBytes()"))
        assertTrue(appSession.contains("contentResolver.openInputStream"))
    }

    @Test fun `start is gated on the explicit consent acknowledgement`() {
        assertTrue(chatImportSurface.contains("state.canStartImport"))
        assertTrue(chatImportSurface.contains("testTag(\"zara.chatimport.consent.ack\")"))
        assertTrue(chatImportSurface.contains("testTag(\"zara.chatimport.start\")"))
    }

    @Test fun `partial failures render distinctly with a forget affordance`() {
        assertTrue(chatImportSurface.contains("is ChatImportReport.Partial"))
        assertTrue(chatImportSurface.contains("testTag(\"zara.chatimport.partial\")"))
        assertTrue(chatImportSurface.contains("testTag(\"zara.chatimport.forget\")"))
    }

    @Test fun `the preview renders the masked email and bounded rows`() {
        assertTrue(chatImportSurface.contains("maskedEmail"))
        assertTrue(chatImportSurface.contains("testTag(\"zara.chatimport.row\")"))
    }

    @Test fun `interrupted runs restore as failed reports with the forget affordance`() {
        assertTrue(appSession.contains("ChatImportFlowState.interrupted("))
        assertTrue(appSession.contains("ChatImportRunJournal"))
    }

    @Test fun `an import-capable daemon absence maps to actionable errors`() {
        assertTrue(appSession.contains("desktop runtime does not support chat-history import"))
        assertTrue(appSession.contains("Connect to the paired desktop runtime"))
        assertTrue(appSession.contains("Pick the archive again"))
    }
}
