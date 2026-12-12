package ai.zara.app.runtime

/**
 * Android-side codec for the chunked chat-import transport (issue #539).
 *
 * This is the client half of a wire contract whose daemon half (validators in
 * zara/protocol.py + codec in zara/protocol_runtime.py + backend handlers) is
 * reported to the orchestrator for coordinated delivery — zara/ runtime files
 * are outside this slice's file ownership. Until the daemon side lands, the
 * runtime answers every one of these commands with protocol.error, which the
 * session driver maps to the actionable "desktop runtime update needed" error.
 *
 * Transport shape:
 * - begin/chunk/commit/cancel/stream under one upload_id; chunks are single
 *   payload frames with stream_id=upload_id and seq starting at 1;
 * - flow control is stop-and-wait: the next chunk is sent only after the
 *   previous chunk's ack, which keeps the memory ceiling at one chunk on
 *   both sides regardless of archive size (5.2 GB exports included);
 * - run/forget pass through to the merged zara-chat-import plugin tool and
 *   carry its full JSON result back in the body.
 */
object ZaraImportWire {
    private val marker = "ZARA/1".encodeToByteArray()
    private const val maxEnvelopeBytes = 64 * 1024
    private const val maxIdBytes = 128
    private const val maxUploadIdBytes = 64
    private const val maxArchiveNameBytes = 256
    private const val maxSourceBytes = 128
    private const val maxResultJsonBytes = 56_000
    private const val maxExcludeIds = 500
    private val tokenRegex = Regex("[A-Za-z0-9_.:-]+")
    private val sha256Regex = Regex("[0-9a-f]{64}")
    private val envelopeKeys = setOf(
        "type", "id", "reply_to", "session_id", "seq", "timestamp_ns",
        "content_type", "payload_count", "body",
    )

    /** Hard cap for one chunk; the negotiated size is clamped further by hello.ok. */
    const val MAX_CHUNK_BYTES = 1024 * 1024

    fun encodeUploadBegin(
        requestId: String,
        sessionId: String,
        uploadId: String,
        archiveName: String,
        sizeBytes: Long,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val upload = uploadToken(uploadId)
        require(archiveName.isNotEmpty() && archiveName.encodeToByteArray().size <= maxArchiveNameBytes) {
            "archive name must be 1..$maxArchiveNameBytes bytes"
        }
        require(sizeBytes >= 0) { "archive size must be non-negative" }
        requireTimestamp(timestampNs)
        return frames(
            "\"body\":{\"name\":" + jsonString(archiveName) + ",\"size_bytes\":" + sizeBytes + ",\"upload_id\":" + jsonString(upload) + "}," +
                "\"id\":" + jsonString(id) + "," +
                "\"payload_count\":0," +
                "\"session_id\":" + jsonString(session) + "," +
                "\"timestamp_ns\":" + timestampNs + "," +
                "\"type\":\"import.upload.begin\"",
        )
    }

    fun encodeUploadChunk(
        requestId: String,
        sessionId: String,
        uploadId: String,
        seq: Long,
        chunk: ByteArray,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val upload = uploadToken(uploadId)
        require(seq >= 1) { "chunk seq must start at 1" }
        require(chunk.isNotEmpty()) { "chunk must carry bytes" }
        require(chunk.size <= MAX_CHUNK_BYTES) { "chunk exceeds the byte limit" }
        requireTimestamp(timestampNs)
        return listOf(
            marker.copyOf(),
            (
                "{\"content_type\":\"application/octet-stream\"," +
                    "\"id\":" + jsonString(id) + "," +
                    "\"payload_count\":1," +
                    "\"seq\":" + seq + "," +
                    "\"session_id\":" + jsonString(session) + "," +
                    "\"stream_id\":" + jsonString(upload) + "," +
                    "\"timestamp_ns\":" + timestampNs + "," +
                    "\"type\":\"import.upload.chunk\"}"
                ).encodeToByteArray(),
            chunk.copyOf(),
        )
    }

    fun encodeUploadCommit(
        requestId: String,
        sessionId: String,
        uploadId: String,
        sha256: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val upload = uploadToken(uploadId)
        require(sha256Regex.matches(sha256)) { "sha256 must be 64 hex characters" }
        requireTimestamp(timestampNs)
        return frames(
            "\"body\":{\"sha256\":" + jsonString(sha256) + ",\"upload_id\":" + jsonString(upload) + "}," +
                "\"id\":" + jsonString(id) + "," +
                "\"payload_count\":0," +
                "\"session_id\":" + jsonString(session) + "," +
                "\"timestamp_ns\":" + timestampNs + "," +
                "\"type\":\"import.upload.commit\"",
        )
    }

    fun encodeUploadCancel(
        requestId: String,
        sessionId: String,
        uploadId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val upload = uploadToken(uploadId)
        requireTimestamp(timestampNs)
        return frames(
            "\"body\":{\"upload_id\":" + jsonString(upload) + "}," +
                "\"id\":" + jsonString(id) + "," +
                "\"payload_count\":0," +
                "\"session_id\":" + jsonString(session) + "," +
                "\"timestamp_ns\":" + timestampNs + "," +
                "\"type\":\"import.upload.cancel\"",
        )
    }

    fun encodeRun(
        requestId: String,
        sessionId: String,
        uploadId: String,
        provider: String,
        dryRun: Boolean,
        consent: Boolean,
        excludeConversationIds: List<String>,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val upload = uploadToken(uploadId)
        require(provider == "auto" || tokenRegex.matches(provider)) { "provider must be auto or a provider id" }
        require(excludeConversationIds.size <= maxExcludeIds) { "exclusion list exceeds the limit" }
        require(excludeConversationIds.all { it.isNotEmpty() && it.encodeToByteArray().size <= 256 }) {
            "excluded conversation ids must be 1..256 bytes"
        }
        requireTimestamp(timestampNs)
        val exclusions = excludeConversationIds.joinToString(",", "[", "]") { jsonString(it) }
        return frames(
            "\"body\":{\"consent\":" + consent + ",\"dry_run\":" + dryRun + ",\"exclude_conversation_ids\":" + exclusions +
                ",\"provider\":" + jsonString(provider) + ",\"upload_id\":" + jsonString(upload) + "}," +
                "\"id\":" + jsonString(id) + "," +
                "\"payload_count\":0," +
                "\"session_id\":" + jsonString(session) + "," +
                "\"timestamp_ns\":" + timestampNs + "," +
                "\"type\":\"import.run\"",
        )
    }

    fun encodeForget(
        requestId: String,
        sessionId: String,
        source: String,
        channelId: String?,
        consent: Boolean,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        require(source.isNotEmpty() && source.encodeToByteArray().size <= maxSourceBytes) {
            "source must be 1..$maxSourceBytes bytes"
        }
        requireTimestamp(timestampNs)
        val channel = channelId?.let {
            require(it.isNotEmpty() && it.encodeToByteArray().size <= 256) { "channel id must be 1..256 bytes" }
            ",\"channel_id\":" + jsonString(it)
        } ?: ""
        return frames(
            "\"body\":{\"consent\":" + consent + ",\"source\":" + jsonString(source) + channel + "}," +
                "\"id\":" + jsonString(id) + "," +
                "\"payload_count\":0," +
                "\"session_id\":" + jsonString(session) + "," +
                "\"timestamp_ns\":" + timestampNs + "," +
                "\"type\":\"import.forget\"",
        )
    }

    /** Decodes one of the six import reply types; anything else is not an import reply. */
    fun decodeReply(frames: List<ByteArray>): ImportReply {
        if (frames.size != 2 || !frames[0].contentEquals(marker)) {
            throw ZaraWireException("invalid ZARA/1 import frame")
        }
        if (frames[1].size > maxEnvelopeBytes) throw ZaraWireException("import envelope exceeds byte limit")
        val parsed = ImportJsonParser(frames[1].decodeToString()).parseObject()
        rejectUnknown(parsed, envelopeKeys, "import envelope")
        requireLong(parsed, "payload_count", minimum = 0, exact = 0)
        val type = requireString(parsed, "type", 64)
        val id = token("id", requireString(parsed, "id", maxIdBytes))
        val replyTo = token("reply_to", requireString(parsed, "reply_to", maxIdBytes))
        val session = token("session_id", requireString(parsed, "session_id", maxIdBytes))
        val body = parsed["body"] as? Map<String, Any?> ?: throw ZaraWireException("$type requires body")
        val uploadId = { uploadToken(requireString(body, "upload_id", maxUploadIdBytes)) }

        return when (type) {
            "import.upload.accepted" -> {
                rejectUnknown(body, setOf("chunk_size", "upload_id"), "$type body")
                ImportReply.UploadAccepted(
                    id = id,
                    replyTo = replyTo,
                    sessionId = session,
                    uploadId = uploadId(),
                    chunkSize = positiveInt(body, "chunk_size"),
                )
            }
            "import.upload.chunk.accepted" -> {
                rejectUnknown(body, setOf("received_bytes", "seq", "upload_id"), "$type body")
                ImportReply.ChunkAccepted(
                    id = id,
                    replyTo = replyTo,
                    sessionId = session,
                    uploadId = uploadId(),
                    seq = requireLong(body, "seq", minimum = 1),
                    receivedBytes = requireLong(body, "received_bytes", minimum = 0),
                )
            }
            "import.upload.committed" -> {
                rejectUnknown(body, setOf("received_bytes", "sha256_verified", "upload_id"), "$type body")
                ImportReply.UploadCommitted(
                    id = id,
                    replyTo = replyTo,
                    sessionId = session,
                    uploadId = uploadId(),
                    receivedBytes = requireLong(body, "received_bytes", minimum = 0),
                    sha256Verified = requireBoolean(body, "sha256_verified"),
                )
            }
            "import.upload.cancelled" -> {
                rejectUnknown(body, setOf("upload_id"), "$type body")
                ImportReply.UploadCancelled(
                    id = id,
                    replyTo = replyTo,
                    sessionId = session,
                    uploadId = uploadId(),
                )
            }
            "import.run.completed" -> ImportReply.RunCompleted(
                id = id,
                replyTo = replyTo,
                sessionId = session,
                resultJson = resultJson(body),
            )
            "import.forget.completed" -> ImportReply.ForgetCompleted(
                id = id,
                replyTo = replyTo,
                sessionId = session,
                resultJson = resultJson(body),
            )
            else -> throw ZaraWireException("unsupported import message type")
        }
    }

    private fun resultJson(body: Map<String, Any?>): String {
        rejectUnknown(body, setOf("result"), "import result body")
        val result = body["result"] ?: throw ZaraWireException("import result requires result")
        val json = encodeJsonValue(result)
        if (json.encodeToByteArray().size > maxResultJsonBytes) {
            throw ZaraWireException("import result exceeds byte limit")
        }
        return json
    }

    private fun frames(body: String): List<ByteArray> =
        listOf(marker.copyOf(), "{$body}".encodeToByteArray())

    private fun token(name: String, value: String): String {
        require(value.isNotEmpty() && value.encodeToByteArray().size <= maxIdBytes) { "$name must be 1..$maxIdBytes bytes" }
        require(tokenRegex.matches(value)) { "$name has invalid characters" }
        return value
    }

    private fun uploadToken(value: String): String {
        require(value.isNotEmpty() && value.encodeToByteArray().size <= maxUploadIdBytes) {
            "upload_id must be 1..$maxUploadIdBytes bytes"
        }
        require(tokenRegex.matches(value)) { "upload_id has invalid characters" }
        return value
    }

    private fun requireTimestamp(value: Long) {
        require(value >= 0) { "timestamp must be non-negative" }
    }

    private fun rejectUnknown(objectValue: Map<String, Any?>, allowed: Set<String>, name: String) {
        val unknown = objectValue.keys - allowed
        if (unknown.isNotEmpty()) throw ZaraWireException("$name has invalid fields: ${unknown.sorted().joinToString()}")
    }

    private fun requireString(objectValue: Map<String, Any?>, key: String, maximumBytes: Int): String {
        val value = objectValue[key] as? String ?: throw ZaraWireException("$key must be a string")
        if (value.encodeToByteArray().size > maximumBytes) throw ZaraWireException("$key exceeds byte limit")
        return value
    }

    private fun requireLong(objectValue: Map<String, Any?>, key: String, minimum: Long, exact: Long? = null): Long {
        val value = (objectValue[key] as? Number)?.toLong()
            ?: throw ZaraWireException("$key must be an integer")
        if (exact != null && value != exact) throw ZaraWireException("$key must be exactly $exact")
        if (value < minimum) throw ZaraWireException("$key must be at least $minimum")
        return value
    }

    private fun requireBoolean(objectValue: Map<String, Any?>, key: String): Boolean =
        objectValue[key] as? Boolean ?: throw ZaraWireException("$key must be a boolean")

    private fun positiveInt(objectValue: Map<String, Any?>, key: String): Int {
        val value = (objectValue[key] as? Number)?.toLong()
            ?: throw ZaraWireException("$key must be an integer")
        if (value <= 0 || value > Int.MAX_VALUE) throw ZaraWireException("$key must be a positive integer")
        return value.toInt()
    }

    private fun jsonString(value: String): String = buildString {
        append('"')
        for (character in value) {
            when (character) {
                '"' -> append("\\\"")
                '\\' -> append("\\\\")
                '\b' -> append("\\b")
                '\u000C' -> append("\\f")
                '\n' -> append("\\n")
                '\r' -> append("\\r")
                '\t' -> append("\\t")
                else -> {
                    if (character < ' ') append("\\u%04x".format(character.code)) else append(character)
                }
            }
        }
        append('"')
    }

    private fun encodeJsonValue(value: Any?): String = when (value) {
        null -> "null"
        is String -> jsonString(value)
        is Boolean -> value.toString()
        is Int, is Long -> value.toString()
        is Map<*, *> -> value.entries.joinToString(",", "{", "}") { (key, item) ->
            jsonString(key.toString()) + ":" + encodeJsonValue(item)
        }
        is List<*> -> value.joinToString(",", "[", "]") { encodeJsonValue(it) }
        else -> throw ZaraWireException("import result carries an unsupported value")
    }
}

/** Replies to the chunked import transport; the dedicated import loop decodes these before the shared text codec. */
sealed interface ImportReply {
    val id: String
    val replyTo: String
    val sessionId: String
    data class UploadAccepted(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val uploadId: String,
        val chunkSize: Int,
    ) : ImportReply

    data class ChunkAccepted(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val uploadId: String,
        val seq: Long,
        val receivedBytes: Long,
    ) : ImportReply

    data class UploadCommitted(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val uploadId: String,
        val receivedBytes: Long,
        val sha256Verified: Boolean,
    ) : ImportReply

    data class UploadCancelled(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val uploadId: String,
    ) : ImportReply

    data class RunCompleted(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val resultJson: String,
    ) : ImportReply

    data class ForgetCompleted(
        override val id: String,
        override val replyTo: String,
        override val sessionId: String,
        val resultJson: String,
    ) : ImportReply
}

private class ImportJsonParser(private val source: String) {
    private var index = 0
    private var containerDepth = 0

    fun parseObject(): Map<String, Any?> {
        skipWhitespace()
        val value = parseValue()
        skipWhitespace()
        if (index != source.length) fail("trailing JSON data")
        @Suppress("UNCHECKED_CAST")
        return value as? Map<String, Any?> ?: fail("envelope must be object")
    }

    private fun parseValue(): Any? {
        skipWhitespace()
        if (index >= source.length) fail("unexpected end of JSON")
        return when (source[index]) {
            '{' -> parseObjectValue()
            '[' -> parseArray()
            '"' -> parseString()
            't' -> parseLiteral("true", true)
            'f' -> parseLiteral("false", false)
            'n' -> parseLiteral("null", null)
            '-', in '0'..'9' -> parseInteger()
            else -> fail("invalid JSON token")
        }
    }

    private fun parseObjectValue(): Map<String, Any?> {
        enterContainer()
        try {
            expect('{')
            val result = LinkedHashMap<String, Any?>()
            skipWhitespace()
            if (consume('}')) return result
            while (true) {
                skipWhitespace()
                if (index >= source.length || source[index] != '"') fail("object key must be string")
                val key = parseString()
                if (result.containsKey(key)) fail("duplicate JSON key")
                skipWhitespace()
                expect(':')
                result[key] = parseValue()
                skipWhitespace()
                if (consume('}')) return result
                expect(',')
            }
        } finally {
            leaveContainer()
        }
    }

    private fun parseArray(): List<Any?> {
        enterContainer()
        try {
            expect('[')
            val result = ArrayList<Any?>()
            skipWhitespace()
            if (consume(']')) return result
            while (true) {
                result += parseValue()
                skipWhitespace()
                if (consume(']')) return result
                expect(',')
            }
        } finally {
            leaveContainer()
        }
    }

    private fun enterContainer() {
        if (containerDepth >= 16) fail("JSON nesting exceeds depth limit")
        containerDepth += 1
    }

    private fun leaveContainer() {
        containerDepth -= 1
    }

    private fun parseString(): String {
        expect('"')
        val result = StringBuilder()
        while (true) {
            if (index >= source.length) fail("unterminated JSON string")
            when (val character = source[index]) {
                '"' -> {
                    index += 1
                    return result.toString()
                }
                '\\' -> {
                    index += 1
                    if (index >= source.length) fail("unterminated JSON escape")
                    when (val escape = source[index]) {
                        '"' -> result.append('"')
                        '\\' -> result.append('\\')
                        '/' -> result.append('/')
                        'b' -> result.append('\b')
                        'f' -> result.append('\u000C')
                        'n' -> result.append('\n')
                        'r' -> result.append('\r')
                        't' -> result.append('\t')
                        'u' -> {
                            if (index + 4 >= source.length) fail("truncated unicode escape")
                            val hex = source.substring(index + 1, index + 5)
                            result.append(hex.toIntOrNull(16)?.toChar() ?: fail("invalid unicode escape"))
                            index += 4
                        }
                        else -> fail("invalid JSON escape: $escape")
                    }
                    index += 1
                }
                else -> {
                    if (character < ' ') fail("control character in JSON string")
                    result.append(character)
                    index += 1
                }
            }
        }
    }

    private fun parseInteger(): Long {
        val start = index
        if (source[index] == '-') index += 1
        if (index >= source.length || source[index] !in '0'..'9') fail("invalid integer")
        while (index < source.length && source[index] in '0'..'9') index += 1
        return source.substring(start, index).toLongOrNull() ?: fail("integer out of range")
    }

    private fun parseLiteral(text: String, value: Any?): Any? {
        if (!source.startsWith(text, index)) fail("invalid JSON literal")
        index += text.length
        return value
    }

    private fun skipWhitespace() {
        while (index < source.length && source[index] in ' ' .. ' ') index += 1
    }

    private fun consume(expected: Char): Boolean {
        if (index < source.length && source[index] == expected) {
            index += 1
            return true
        }
        return false
    }

    private fun expect(expected: Char) {
        if (!consume(expected)) fail("expected $expected")
    }

    private fun fail(message: String): Nothing = throw ZaraWireException(message)
}
