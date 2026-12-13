package ai.zara.app.peer

import ai.zara.app.runtime.ZaraWireException

/** Where the remote chat listing came from. Local runtimes hold no peer chats. */
enum class RemoteChatsOrigin {
    REMOTE,
    LOCAL_UNAVAILABLE,
}

/** One chat held by the connected peer, as the UI may render it. */
data class RemoteChatSummary(
    val conversationId: String,
    val title: String,
    val principalId: String,
    val deviceId: String,
    val startedAt: String,
    val updatedAt: String,
    val messageCount: Int,
)

data class RemoteChatMessage(
    val role: String,
    val text: String,
    val timestamp: String,
)

data class RemoteChatRecord(
    val conversationId: String,
    val title: String,
    val principalId: String,
    val deviceId: String,
    val startedAt: String,
    val updatedAt: String,
    val messages: List<RemoteChatMessage>,
)

data class RemoteChatsState(
    val origin: RemoteChatsOrigin,
    val chats: List<RemoteChatSummary>,
    val truncated: Boolean,
    val error: String?,
) {
    companion object {
        fun localUnavailable(): RemoteChatsState = RemoteChatsState(
            origin = RemoteChatsOrigin.LOCAL_UNAVAILABLE,
            chats = emptyList(),
            truncated = false,
            error = "Remote chats are unavailable: connect to a paired runtime " +
                "to browse the chats it holds.",
        )
    }
}

/**
 * Strict, bounded decoder for the ZARA/1 chats.list.completed and
 * chats.read.completed bodies. Field-for-field mirror of the Python codec
 * schema (zara/protocol.py, zara/chat_records.py): closed field sets, the
 * same 256/500/8192 bounds, and the message_count agreement check.
 */
object RemoteChatsWire {
    private const val MAX_CHAT_SUMMARIES = 256
    private const val MAX_CHAT_MESSAGES = 500
    private const val MAX_FIELD_BYTES = 256
    private const val MAX_TIMESTAMP_BYTES = 64
    private const val MAX_CHAT_MESSAGE_CHARS = 8192
    private const val MAX_CONVERSATION_ID_BYTES = 128
    private val CHAT_ID_REGEX = Regex("[A-Za-z0-9][A-Za-z0-9._-]{0,127}")
    private val CHAT_ROLES = setOf("user", "assistant", "tool", "system")
    private val SUMMARY_FIELDS = setOf(
        "conversation_id", "title", "principal_id", "device_id",
        "started_at", "updated_at", "message_count",
    )

    fun decodeSummaries(body: Map<String, Any?>): Pair<List<RemoteChatSummary>, Boolean> {
        val unknown = body.keys - setOf("chats", "truncated")
        if (unknown.isNotEmpty()) {
            throw ZaraWireException("chats.list.completed body is invalid")
        }
        val rawChats = body["chats"] as? List<*> ?: throw ZaraWireException(
            "chats.list.completed requires a chats list",
        )
        if (rawChats.size > MAX_CHAT_SUMMARIES) {
            throw ZaraWireException("chats.list.completed exceeds the chat limit")
        }
        val truncated = body["truncated"] as? Boolean
            ?: throw ZaraWireException("chats.list.completed truncated must be a boolean")
        val chats = rawChats.map { raw ->
            decodeSummary(
                raw as? Map<*, *> ?: throw ZaraWireException("chat summary must be an object"),
            )
        }
        return chats to truncated
    }

    fun decodeRecord(body: Map<String, Any?>): RemoteChatRecord {
        val unknown = body.keys - setOf("chat")
        if (unknown.isNotEmpty()) {
            throw ZaraWireException("chats.read.completed body is invalid")
        }
        val chat = body["chat"] as? Map<*, *> ?: throw ZaraWireException(
            "chats.read.completed requires a chat object",
        )
        val keys = chat.keys.map { it as? String ?: "" }.toSet()
        if (keys != SUMMARY_FIELDS + setOf("messages")) {
            throw ZaraWireException("chats.read.completed chat has invalid fields")
        }
        val summary = decodeSummaryFields(chat as Map<String, Any?>)
        val rawMessages = chat["messages"] as? List<*> ?: throw ZaraWireException(
            "chat messages must be a list",
        )
        if (rawMessages.size > MAX_CHAT_MESSAGES) {
            throw ZaraWireException("chat messages exceed the limit")
        }
        val messageCount = requireMessageCount(chat["message_count"])
        if (messageCount != rawMessages.size) {
            throw ZaraWireException("chat message_count disagrees with messages")
        }
        val messages = rawMessages.map { raw ->
            decodeMessage(raw as? Map<*, *> ?: throw ZaraWireException("chat message must be an object"))
        }
        return RemoteChatRecord(
            conversationId = summary.conversationId,
            title = summary.title,
            principalId = summary.principalId,
            deviceId = summary.deviceId,
            startedAt = summary.startedAt,
            updatedAt = summary.updatedAt,
            messages = messages,
        )
    }

    private fun decodeSummary(entry: Map<*, *>): RemoteChatSummary {
        val unknown = entry.keys.map { it as? String ?: "" }.toSet() - SUMMARY_FIELDS
        if (unknown.isNotEmpty()) {
            throw ZaraWireException("chat summary entry has invalid fields")
        }
        return decodeSummaryFields(entry as Map<String, Any?>)
    }

    private fun decodeSummaryFields(entry: Map<String, Any?>): RemoteChatSummary {
        val conversationId = boundedText(entry["conversation_id"], "conversation_id", MAX_CONVERSATION_ID_BYTES)
        if (CHAT_ID_REGEX.matches(conversationId).not()) {
            throw ZaraWireException("chat conversation_id is invalid")
        }
        return RemoteChatSummary(
            conversationId = conversationId,
            title = boundedText(entry["title"], "title", MAX_FIELD_BYTES),
            principalId = boundedText(entry["principal_id"], "principal_id", MAX_FIELD_BYTES),
            deviceId = boundedText(entry["device_id"], "device_id", MAX_FIELD_BYTES),
            startedAt = boundedText(entry["started_at"], "started_at", MAX_FIELD_BYTES),
            updatedAt = boundedText(entry["updated_at"], "updated_at", MAX_FIELD_BYTES),
            messageCount = requireMessageCount(entry["message_count"]),
        )
    }

    private fun decodeMessage(entry: Map<*, *>): RemoteChatMessage {
        val unknown = entry.keys.map { it as? String ?: "" }.toSet() - setOf("role", "text", "timestamp")
        if (unknown.isNotEmpty()) {
            throw ZaraWireException("chat message entry is invalid")
        }
        val role = boundedText(entry["role"], "role", MAX_FIELD_BYTES)
        if (role !in CHAT_ROLES) {
            throw ZaraWireException("chat message role is invalid")
        }
        val text = boundedText(entry["text"], "text", MAX_CHAT_MESSAGE_CHARS)
        if (text.isEmpty()) {
            throw ZaraWireException("chat message text must not be empty")
        }
        val timestamp = boundedText(entry["timestamp"], "timestamp", MAX_TIMESTAMP_BYTES)
        if (timestamp.isEmpty()) {
            throw ZaraWireException("chat message timestamp must not be empty")
        }
        return RemoteChatMessage(role = role, text = text, timestamp = timestamp)
    }

    private fun requireMessageCount(value: Any?): Int {
        val count = when (value) {
            is Int -> value
            is Long -> value.toInt()
            else -> throw ZaraWireException("chat summary message_count is invalid")
        }
        if (count < 0 || count > MAX_CHAT_MESSAGES) {
            throw ZaraWireException("chat summary message_count is invalid")
        }
        return count
    }

    private fun boundedText(value: Any?, field: String, maxBytes: Int): String {
        if (value !is String) throw ZaraWireException("chat $field must be a string")
        if (value.encodeToByteArray().size > maxBytes) {
            throw ZaraWireException("chat $field exceeds byte limit")
        }
        if (value.any { it.code < 0x20 || it.code == 0x7F }) {
            throw ZaraWireException("chat $field contains control characters")
        }
        return value
    }
}
