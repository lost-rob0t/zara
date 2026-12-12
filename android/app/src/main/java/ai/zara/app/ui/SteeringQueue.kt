package ai.zara.app.ui

/**
 * Per-conversation queue of messages sent while a reply was generating
 * (agent steering). Entries wait above the prompt and start their own turn
 * when the conversation goes idle. Mirrors the desktop ConversationService
 * steering queue; process-local input state, never persisted history.
 */
class SteeringQueue {

    data class Entry(val id: String, val text: String)

    private val queues = HashMap<String, MutableList<Entry>>()

    @Synchronized
    fun enqueue(conversationId: String, text: String): Entry {
        val clean = text.trim()
        require(clean.isNotEmpty()) { "steering text must not be empty" }
        val entry = Entry(id = java.util.UUID.randomUUID().toString(), text = clean)
        queues.getOrPut(conversationId) { mutableListOf() }.add(entry)
        return entry
    }

    @Synchronized
    fun entries(conversationId: String): List<Entry> =
        queues[conversationId].orEmpty().toList()

    @Synchronized
    fun remove(conversationId: String, entryId: String): Boolean {
        val queue = queues[conversationId] ?: return false
        return queue.removeAll { it.id == entryId }
    }

    @Synchronized
    fun prioritize(conversationId: String, entryId: String): Boolean {
        val queue = queues[conversationId] ?: return false
        val index = queue.indexOfFirst { it.id == entryId }
        if (index < 0) return false
        if (index > 0) queue.add(0, queue.removeAt(index))
        return true
    }

    @Synchronized
    fun drainFirst(conversationId: String): Entry? {
        val queue = queues[conversationId] ?: return null
        return if (queue.isEmpty()) null else queue.removeAt(0)
    }
}
