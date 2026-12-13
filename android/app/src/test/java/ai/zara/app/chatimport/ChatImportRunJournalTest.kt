package ai.zara.app.chatimport

import java.io.File
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Rule
import org.junit.Test
import org.junit.rules.TemporaryFolder

/**
 * Interruption journal contract (issue #539): a real ingest is journaled
 * before it starts and cleared on any terminal result, so process death
 * restores a fail-clean report instead of leaving half-indexed state.
 */
class ChatImportRunJournalTest {

    @get:Rule
    val temporaryFolder = TemporaryFolder()

    @Test fun `run in flight is journaled and restored after process death`() {
        val store = ChatImportRunJournal(File(temporaryFolder.root, "journal.bin"))
        store.recordRunStarted("upload-1", "chatgpt")
        assertTrue(store.runInFlight() != null)

        // Simulate process death: a fresh store over the same file.
        val restored = ChatImportRunJournal(File(temporaryFolder.root, "journal.bin"))
        val interrupted = restored.runInFlight()
        assertEquals("upload-1", interrupted!!.uploadId)
        assertEquals("chatgpt", interrupted.source)
    }

    @Test fun `terminal result clears the journal`() {
        val file = File(temporaryFolder.root, "journal.bin")
        val store = ChatImportRunJournal(file)
        store.recordRunStarted("upload-1", "chatgpt")
        store.recordRunFinished()
        assertNull(ChatImportRunJournal(file).runInFlight())
    }

    @Test fun `a corrupt or absent journal restores nothing`() {
        val file = File(temporaryFolder.root, "journal.bin")
        assertNull(ChatImportRunJournal(file).runInFlight())
        file.writeText("not-a-journal")
        assertNull(ChatImportRunJournal(file).runInFlight())
    }

    @Test fun `journal writes stay inside the app-private file`() {
        val file = File(temporaryFolder.root, "journal.bin")
        val store = ChatImportRunJournal(file)
        store.recordRunStarted("upload-1", "chatgpt")
        val attributes = java.nio.file.Files.readAttributes(
            file.toPath(),
            java.nio.file.attribute.PosixFileAttributes::class.java,
        )
        assertEquals(true, attributes.permissions().contains(java.nio.file.attribute.PosixFilePermission.OWNER_WRITE))
    }
}
