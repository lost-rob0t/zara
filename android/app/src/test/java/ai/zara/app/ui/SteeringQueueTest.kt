package ai.zara.app.ui

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class SteeringQueueTest {

    @Test fun `entries keep fifo order per conversation`() {
        val queue = SteeringQueue()
        queue.enqueue("chat-a", "first")
        queue.enqueue("chat-a", "second")
        queue.enqueue("chat-b", "other chat")

        assertEquals(listOf("first", "second"), queue.entries("chat-a").map { it.text })
        assertEquals(listOf("other chat"), queue.entries("chat-b").map { it.text })

        assertEquals("first", queue.drainFirst("chat-a")?.text)
        assertEquals(listOf("second"), queue.entries("chat-a").map { it.text })
    }

    @Test fun `blank text is rejected`() {
        val queue = SteeringQueue()
        val error = runCatching { queue.enqueue("chat-a", "   ") }
        assertTrue(error.isFailure)
        assertTrue(queue.entries("chat-a").isEmpty())
    }

    @Test fun `draining an empty queue returns null`() {
        val queue = SteeringQueue()
        assertNull(queue.drainFirst("chat-a"))
    }

    @Test fun `remove drops only the matching entry`() {
        val queue = SteeringQueue()
        val kept = queue.enqueue("chat-a", "keep")
        val dropped = queue.enqueue("chat-a", "drop")

        assertTrue(queue.remove("chat-a", dropped.id))
        assertEquals(listOf(kept.id), queue.entries("chat-a").map { it.id })
        assertTrue(!queue.remove("chat-a", "missing"))
    }

    @Test fun `drain and remove leave other conversations untouched`() {
        val queue = SteeringQueue()
        queue.enqueue("chat-a", "a")
        queue.enqueue("chat-b", "b")

        queue.drainFirst("chat-a")
        assertEquals(listOf("b"), queue.entries("chat-b").map { it.text })
    }
}
