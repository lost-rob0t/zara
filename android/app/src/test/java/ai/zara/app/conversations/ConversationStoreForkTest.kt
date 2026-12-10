package ai.zara.app.conversations

import java.io.File
import java.nio.file.Files
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/** Fork semantics (#445 desktop parity): prefix copy, select, original untouched. */
class ConversationStoreForkTest {

    private fun tempStore(ids: ArrayDeque<String>) = ConversationStore(
        File(Files.createTempDirectory("zara-fork").toFile(), "conversations.bin"),
        { ids.removeFirst() },
    )

    private fun seededStore(): Pair<ConversationStore, ConversationRecord> {
        val store = tempStore(ArrayDeque(listOf("chat-1", "fork-1")))
        val created = store.create()
        store.beginTurn(created.id, "first question")
        store.completeTurn(created.id, "first answer", true)
        store.beginTurn(created.id, "second question")
        store.completeTurn(created.id, "second answer", true)
        store.beginTurn(created.id, "third question")
        store.completeTurn(created.id, "third answer", true)
        store.select(created.id)
        // Read the live record: create() returned a snapshot that predates
        // title derivation and the appended turns.
        val chat = store.state().conversation(created.id)!!
        return store to chat
    }

    @Test fun forkHoldsTheTurnPrefixAndSelectsTheFork() {
        val (store, chat) = seededStore()

        val state = store.forkConversation(chat.id, 1)
        val fork = state.selectedConversation!!

        assertEquals("fork-1", fork.id)
        assertEquals("Fork: ${chat.title}", fork.title)
        assertEquals(ConversationStatus.Success, fork.status)
        assertEquals(
            listOf("first question", "second question"),
            fork.turns.map { it.userText },
        )
        assertEquals(
            listOf("first answer", "second answer"),
            fork.turns.map { it.assistantText },
        )
        assertEquals(state.selectedConversationId, fork.id)

        // The original conversation is untouched and keeps its full history.
        val original = state.conversation(chat.id)!!
        assertEquals(3, original.turns.size)
        assertEquals(chat, original)
    }

    @Test fun forkOfTheLastTurnCopiesTheWholeHistory() {
        val (store, chat) = seededStore()

        val fork = store.forkConversation(chat.id, 2).selectedConversation!!

        assertEquals(3, fork.turns.size)
        assertEquals(chat.turns, fork.turns)
    }

    @Test fun forkSurvivesRoundTripPersistence() {
        val file = File(Files.createTempDirectory("zara-fork-roundtrip").toFile(), "conversations.bin")
        val ids = ArrayDeque(listOf("chat-1", "fork-1"))
        val store = ConversationStore(file, { ids.removeFirst() })
        val chat = store.create()
        store.beginTurn(chat.id, "first question")
        store.completeTurn(chat.id, "first answer", true)
        store.beginTurn(chat.id, "second question")
        store.completeTurn(chat.id, "second answer", true)
        store.beginTurn(chat.id, "third question")
        store.completeTurn(chat.id, "third answer", true)
        store.select(chat.id)
        val fork = store.forkConversation(chat.id, 1).selectedConversation!!

        val reloaded = ConversationStore(file).state()

        assertNull(reloaded.loadFailure)
        assertEquals(fork.id, reloaded.selectedConversationId)
        val restored = reloaded.selectedConversation!!
        assertEquals("Fork: ${reloaded.conversation(chat.id)!!.title}", restored.title)
        assertEquals(ConversationStatus.Success, restored.status)
        assertEquals(fork.turns, restored.turns)
        assertTrue(reloaded.conversation(chat.id)!!.turns.size == 3)
    }

    @Test fun forkRefusesUnfinishedTurnsAndOutOfRangeIndexes() {
        val store = tempStore(ArrayDeque(listOf("chat-2")))
        val chat = store.create()
        store.beginTurn(chat.id, "running question")

        assertThrows(IllegalArgumentException::class.java) {
            store.forkConversation(chat.id, 0)
        }
        assertThrows(IllegalArgumentException::class.java) {
            store.forkConversation(chat.id, 1)
        }
        assertThrows(IllegalArgumentException::class.java) {
            store.forkConversation(chat.id, -1)
        }
        assertThrows(IllegalArgumentException::class.java) {
            store.forkConversation("unknown-chat", 0)
        }

        // Nothing was written by the refused forks.
        assertEquals(1, store.state().conversations.size)
        assertEquals(chat.id, store.state().selectedConversationId)
    }

    @Test fun forkGetsAFreshIdentityAndKeepsTheProject() {
        val store = tempStore(ArrayDeque(listOf("chat-3", "fork-3")))
        val chat = store.create()
        store.beginTurn(chat.id, "hello")
        store.completeTurn(chat.id, "hi", true)

        val fork = store.forkConversation(chat.id, 0).selectedConversation!!

        assertNotEquals(chat.id, fork.id)
        assertNull(fork.remoteConversationId)
        assertEquals(chat.projectId, fork.projectId)
        assertEquals(1, fork.turns.size)
    }
}
