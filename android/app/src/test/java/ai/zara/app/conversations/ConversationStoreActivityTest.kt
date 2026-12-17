package ai.zara.app.conversations

import java.io.ByteArrayOutputStream
import java.io.DataOutputStream
import java.io.File
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class ConversationStoreActivityTest {

    private val maxConversationIdChars = 128
    private val maxTitleChars = 120
    private val maxProjectIdChars = 128
    private val maxRemoteConversationIdChars = 256
    private val maxTextChars = 64 * 1024

    @Test fun `completed turn keeps activity and persists across store instances`() {
        val file = tempFile()
        val store = ConversationStore(file)
        store.create()
        val id = store.state().conversations.single().id
        store.beginTurn(id, "search the web")
        val activity = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Let me look that up")),
            TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
            TurnActivityBlock(2, TurnActivityBlock.Kind.Command("run-2", "run_shell", TurnActivityBlock.CommandState.Failed, "timeout")),
        )
        store.completeTurn(id, "Here is the answer", success = true, activity = activity)

        val reloaded = ConversationStore(file)
        val turn = reloaded.state().conversation(id)!!.turns.single()
        assertEquals(activity, turn.activity)
        assertEquals("Here is the answer", turn.assistantText)
    }

    @Test fun `turns without activity read as empty and persist compactly`() {
        val file = tempFile()
        val store = ConversationStore(file)
        store.create()
        val id = store.state().conversations.single().id
        store.beginTurn(id, "hello")
        store.completeTurn(id, "hi", success = true)

        val reloaded = ConversationStore(file)
        assertEquals(emptyList<TurnActivityBlock>(), reloaded.state().conversation(id)!!.turns.single().activity)
    }

    @Test fun `v4 round trip keeps command inputs output and diff verbatim`() {
        val file = tempFile()
        val store = ConversationStore(file)
        store.create()
        val id = store.state().conversations.single().id
        store.beginTurn(id, "edit the notes")
        val diff = "--- a/notes.org\n+++ b/notes.org\n@@ -1,2 +1,2 @@\n-old line\n+new line\n   context"
        val activity = listOf(
            TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Let me restructure this")),
            TurnActivityBlock(
                1,
                TurnActivityBlock.Kind.Command(
                    "run-1",
                    "edit_file",
                    TurnActivityBlock.CommandState.Succeeded,
                    null,
                    inputs = "path=notes.org",
                    output = "notes.org saved",
                    diff = diff,
                ),
            ),
        )
        store.completeTurn(id, "Done", success = true, activity = activity)

        val reloaded = ConversationStore(file)
        val turn = reloaded.state().conversation(id)!!.turns.single()
        assertEquals(activity, turn.activity)
    }

    @Test fun `v4 command fields are bounded on persist`() {
        val file = tempFile()
        val store = ConversationStore(file)
        store.create()
        val id = store.state().conversations.single().id
        store.beginTurn(id, "hello")
        val activity = listOf(
            TurnActivityBlock(
                0,
                TurnActivityBlock.Kind.Command(
                    "run-1",
                    "web_search",
                    TurnActivityBlock.CommandState.Failed,
                    null,
                    inputs = "x".repeat(1_025),
                    output = "y".repeat(281),
                    diff = "z".repeat(4_097),
                ),
            ),
        )
        val error = org.junit.Assert.assertThrows(IllegalArgumentException::class.java) {
            store.completeTurn(id, "hi", success = true, activity = activity)
        }
        assertTrue(error.message!!.contains("too long"))
    }

    @Test fun `v3 archives with activity still load without the new command fields`() {
        val file = tempFile()
        file.writeBytes(v3ArchiveWithActivity())

        val reloaded = ConversationStore(file)
        val conversation = reloaded.state().conversations.single()
        assertEquals("v3 chat", conversation.title)
        val turn = conversation.turns.single()
        assertEquals(
            listOf(
                TurnActivityBlock(0, TurnActivityBlock.Kind.Thought("Looking around")),
                TurnActivityBlock(1, TurnActivityBlock.Kind.Command("run-1", "web_search", TurnActivityBlock.CommandState.Succeeded)),
            ),
            turn.activity,
        )
    }

    @Test fun `oversized v4 command fields degrade instead of loading`() {
        val file = tempFile()
        file.writeBytes(v4ArchiveWithOversizedDiff())

        val reloaded = ConversationStore(file)
        assertTrue(reloaded.state().loadFailure != null)
        assertTrue(reloaded.state().conversations.isEmpty())
    }

    @Test fun `v2 archives still load with empty activity`() {
        val file = tempFile()
        file.writeBytes(v2Archive())

        val reloaded = ConversationStore(file)
        val conversation = reloaded.state().conversations.single()
        assertEquals("v2 chat", conversation.title)
        assertEquals(emptyList<TurnActivityBlock>(), conversation.turns.single().activity)
        assertEquals("legacy answer", conversation.turns.single().assistantText)
    }

    @Test fun `corrupt activity records degrade instead of inventing data`() {
        val file = tempFile()
        file.writeBytes(corruptV3Archive())

        val reloaded = ConversationStore(file)
        assertTrue(reloaded.state().loadFailure != null)
        assertTrue(reloaded.state().conversations.isEmpty())
    }

    private fun tempFile(): File {
        val file = File.createTempFile("zara-conversations", ".bin")
        check(file.delete())
        return file
    }

    private fun corruptV3Archive(): ByteArray {
        val out = ByteArrayOutputStream()
        DataOutputStream(out).use { output ->
            output.writeUTF("ZARA-CONVERSATIONS/3")
            writeBounded(output, "", maxConversationIdChars)
            output.writeInt(1)
            writeBounded(output, "conv-1", maxConversationIdChars)
            writeBounded(output, "chat", maxTitleChars)
            output.writeBoolean(false)
            writeBounded(output, "", maxProjectIdChars)
            writeBounded(output, "", maxRemoteConversationIdChars)
            writeBounded(output, "Success", 32)
            output.writeLong(1)
            output.writeLong(2)
            output.writeInt(1)
            writeBounded(output, "question", maxTextChars)
            output.writeBoolean(true)
            writeBounded(output, "answer", maxTextChars)
            output.writeByte(1)
            output.writeBoolean(false)
            output.writeInt(1)
            writeBounded(output, "bogus", 16)
        }
        return out.toByteArray()
    }

    private fun v3ArchiveWithActivity(): ByteArray {
        val out = ByteArrayOutputStream()
        DataOutputStream(out).use { output ->
            output.writeUTF("ZARA-CONVERSATIONS/3")
            writeBounded(output, "", maxConversationIdChars)
            output.writeInt(1)
            writeBounded(output, "conv-1", maxConversationIdChars)
            writeBounded(output, "v3 chat", maxTitleChars)
            output.writeBoolean(false)
            writeBounded(output, "", maxProjectIdChars)
            writeBounded(output, "", maxRemoteConversationIdChars)
            writeBounded(output, "Success", 32)
            output.writeLong(1)
            output.writeLong(2)
            output.writeInt(1)
            writeBounded(output, "question", maxTextChars)
            output.writeBoolean(true)
            writeBounded(output, "answer", maxTextChars)
            output.writeByte(1)
            output.writeBoolean(false)
            output.writeInt(2)
            writeBounded(output, "thought", 16)
            writeBounded(output, "Looking around", 4096)
            writeBounded(output, "command", 16)
            writeBounded(output, "run-1", 256)
            writeBounded(output, "web_search", 128)
            writeBounded(output, "Succeeded", 16)
            output.writeBoolean(false)
        }
        return out.toByteArray()
    }

    private fun v4ArchiveWithOversizedDiff(): ByteArray {
        val out = ByteArrayOutputStream()
        DataOutputStream(out).use { output ->
            output.writeUTF("ZARA-CONVERSATIONS/4")
            writeBounded(output, "", maxConversationIdChars)
            output.writeInt(1)
            writeBounded(output, "conv-1", maxConversationIdChars)
            writeBounded(output, "v4 chat", maxTitleChars)
            output.writeBoolean(false)
            writeBounded(output, "", maxProjectIdChars)
            writeBounded(output, "", maxRemoteConversationIdChars)
            writeBounded(output, "Success", 32)
            output.writeLong(1)
            output.writeLong(2)
            output.writeInt(1)
            writeBounded(output, "question", maxTextChars)
            output.writeBoolean(true)
            writeBounded(output, "answer", maxTextChars)
            output.writeByte(1)
            output.writeBoolean(false)
            output.writeInt(1)
            writeBounded(output, "command", 16)
            writeBounded(output, "run-1", 256)
            writeBounded(output, "edit_file", 128)
            writeBounded(output, "Succeeded", 16)
            output.writeBoolean(false)
            output.writeBoolean(false)
            output.writeBoolean(false)
            output.writeBoolean(true)
            writeBounded(output, "z".repeat(4097), 8192)
        }
        return out.toByteArray()
    }

    private fun v2Archive(): ByteArray {
        val out = ByteArrayOutputStream()
        DataOutputStream(out).use { output ->
            output.writeUTF("ZARA-CONVERSATIONS/2")
            writeBounded(output, "", maxConversationIdChars)
            output.writeInt(1)
            writeBounded(output, "conv-1", maxConversationIdChars)
            writeBounded(output, "v2 chat", maxTitleChars)
            output.writeBoolean(false)
            writeBounded(output, "", maxProjectIdChars)
            writeBounded(output, "", maxRemoteConversationIdChars)
            writeBounded(output, "Success", 32)
            output.writeLong(1)
            output.writeLong(2)
            output.writeInt(1)
            writeBounded(output, "legacy question", maxTextChars)
            output.writeBoolean(true)
            writeBounded(output, "legacy answer", maxTextChars)
            output.writeByte(1)
            output.writeBoolean(false)
        }
        return out.toByteArray()
    }

    private fun writeBounded(output: DataOutputStream, value: String, maxChars: Int) {
        val bytes = value.toByteArray(Charsets.UTF_8)
        check(bytes.size <= maxChars * 4)
        output.writeInt(bytes.size)
        output.write(bytes)
    }
}
