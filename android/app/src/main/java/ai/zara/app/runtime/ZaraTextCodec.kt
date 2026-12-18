package ai.zara.app.runtime

import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets

class ZaraWireException(
    message: String,
    cause: Throwable? = null,
    val code: String = "protocol.malformed",
    val serverCode: String? = null,
    val retryable: Boolean? = null,
) : IllegalArgumentException(message, cause)

/** Bounded context-usage numbers from the runtime; never transcript text. */
data class ContextUsageSnapshot(
    val usedTokens: Long,
    val budgetTokens: Long,
    val autoCompact: Boolean,
    val autoCompactThresholdPct: Int,
    val compactionSupported: Boolean,
    val activeConversationId: String,
)

sealed interface TextServerMessage {
    val id: String
    val sessionId: String?

    data class HelloOk(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val version: Int,
        val maxPayloadFrames: Int,
        val maxPayloadFrameBytes: Int,
        val maxPayloadBytes: Int,
        val turnEventWaitMillis: Int? = null,
    ) : TextServerMessage

    data class TurnAccepted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
    ) : TextServerMessage

    data class Progress(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val type: String,
    ) : TextServerMessage

    data class ToolEvent(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val kind: Kind,
        val toolRunId: String,
        val toolName: String,
    ) : TextServerMessage {
        sealed interface Kind {
            val wireType: String

            data object Queued : Kind {
                override val wireType: String = "tool.queued"
            }

            data class WaitingForUser(val kind: String, val prompt: String) : Kind {
                override val wireType: String = "tool.waiting"
            }

            data class Started(
                val inputs: String = "",
            ) : Kind {
                override val wireType: String = "tool.started"
            }

            data class Completed(
                val success: Boolean,
                val result: String = "",
                val diff: String = "",
            ) : Kind {
                override val wireType: String = "tool.completed"
            }

            data class Failed(
                val reason: String,
                val result: String = "",
            ) : Kind {
                override val wireType: String = "tool.failed"
            }

            data class Cancelled(val reason: String) : Kind {
                override val wireType: String = "tool.cancelled"
            }
        }
    }


    data class AssistantDelta(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val text: String,
    ) : TextServerMessage

    /** One bounded hidden-reasoning delta (`assistant.thought`, v3 vocabulary). */
    data class ThoughtDelta(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val text: String,
    ) : TextServerMessage

    data class AssistantCompleted(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val text: String,
        val success: Boolean,
    ) : TextServerMessage

    data class TurnCompleted(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val success: Boolean,
        val reason: String? = null,
    ) : TextServerMessage

    data class AssistantResponse(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String?,
        val sequence: Long?,
        val text: String,
        val truncated: Boolean,
    ) : TextServerMessage

    data class ProtocolError(
        override val id: String,
        val replyTo: String?,
        override val sessionId: String?,
        val code: String,
        val message: String,
        val retryable: Boolean,
    ) : TextServerMessage

    data class TurnCancelled(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String,
        val sequence: Long,
        val reason: String,
    ) : TextServerMessage

    data class RuntimeError(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String?,
        val sequence: Long?,
        val reason: String,
        val fatal: Boolean,
    ) : TextServerMessage

    data class RuntimeStopped(
        override val id: String,
        override val sessionId: String,
        val conversationId: String?,
        val turnId: String?,
        val sequence: Long?,
        val reason: String,
    ) : TextServerMessage

    data class PluginCatalogCompleted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val entries: List<ai.zara.app.plugins.PluginCatalogEntry>,
        val truncated: Boolean,
    ) : TextServerMessage

    data class ChatsListCompleted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val chats: List<ai.zara.app.peer.RemoteChatSummary>,
        val truncated: Boolean,
    ) : TextServerMessage

    data class ChatsReadCompleted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val chat: ai.zara.app.peer.RemoteChatRecord,
    ) : TextServerMessage

    /** Plain acknowledgement for `tool.approve` and `approval.always`. */
    data class CommandAcknowledged(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
    ) : TextServerMessage

    data class ApprovalPolicyAccepted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val policy: String,
        val allowedTools: List<String>,
    ) : TextServerMessage

    /** Receipt for `approval.always.clear`; `revoked=false` means there was no grant. */
    data class ApprovalAlwaysCleared(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val policy: String,
        val allowedTools: List<String>,
        val revoked: Boolean,
    ) : TextServerMessage

    data class ApprovalInputsAccepted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val toolName: String,
        val inputs: String,
    ) : TextServerMessage

    data class FileAccessAccepted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val mode: String,
        val revision: Long,
    ) : TextServerMessage

    data class ContextUsage(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String?,
        val snapshot: ContextUsageSnapshot,
        val changed: Boolean?,
        val beforeTokens: Long?,
        val afterTokens: Long?,
    ) : TextServerMessage

    data class ProviderSelected(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val provider: String,
        val model: String,
        val applied: Boolean,
        val error: String,
    ) : TextServerMessage

    data class ProviderCatalogCompleted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val providers: List<ProviderCatalogEntryWire>,
        val active: ActiveProviderSelection?,
    ) : TextServerMessage

    /** Receipt for `conversation.pin`: the frozen snapshot for one chat only. */
    data class ConversationPinned(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val provider: String,
        val model: String,
        val endpoint: String,
        val keySource: String,
        val applied: Boolean,
        val error: String,
    ) : TextServerMessage

    /** Receipt for `conversation.pin.fetch`: read-only pin snapshot for one chat. */
    data class ConversationPinSnapshot(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val provider: String,
        val model: String,
        val endpoint: String,
        val keySource: String,
    ) : TextServerMessage

    /** Receipt for `conversation.skills`; empty `skills` inherits the default selection. */
    data class ConversationSkillsAccepted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val conversationId: String,
        val skills: List<String>,
        val applied: Boolean,
        val error: String,
    ) : TextServerMessage

    /** Receipt for `skill.catalog`: bounded discovered-skill entries for the picker. */
    data class SkillCatalogCompleted(
        override val id: String,
        val replyTo: String,
        override val sessionId: String,
        val skills: List<SkillCatalogEntryWire>,
    ) : TextServerMessage
}

/** One discovered skill on the ZARA/1 skill catalog (settings_providers_pages). */
data class SkillCatalogEntryWire(
    val name: String,
    val description: String,
)

/** One supported LLM provider on the ZARA/1 provider catalog (issue #619). */
data class ProviderCatalogEntryWire(
    val id: String,
    val requiresKey: Boolean,
    val models: List<String>,
)

data class ActiveProviderSelection(
    val provider: String,
    val model: String,
)

/** Provider vocabulary mirrored from zara/llm.py; the codec validates against it. */
object ZaraProviders {
    val SUPPORTED: List<String> = listOf("anthropic", "openai", "openrouter", "ollama")
    val LABELS: Map<String, String> = mapOf(
        "anthropic" to "Anthropic",
        "openai" to "OpenAI",
        "openrouter" to "OpenRouter",
        "ollama" to "Ollama",
    )
    val REQUIRES_KEY: Map<String, Boolean> = mapOf(
        "anthropic" to true,
        "openai" to true,
        "openrouter" to true,
        "ollama" to false,
    )
}

object ZaraTextCodec {
    private val marker = "ZARA/1".encodeToByteArray()
    private const val maxEnvelopeBytes = 64 * 1024
    private const val maxIdBytes = 128
    private const val maxTextBytes = 1024 * 1024

    // The daemon caps tool results at MAX_TOOL_RESULT_CHARS (280) before
    // they ride the wire; decode mirrors that bound (bytes allow UTF-8).
    private const val maxToolResultChars = 280
    private const val maxToolResultBytes = 280 * 4
    // The daemon bounds reasoning deltas at MAX_THOUGHT_CHARS (4096) before
    // they ride the wire; decode mirrors that bound (desktop client parity).
    private const val maxThoughtChars = 4096
    // Protocol v4 (issue #643): the daemon bounds tool.started inputs at
    // MAX_TOOL_INPUTS_CHARS (1024) and tool.completed diffs at
    // MAX_TOOL_DIFF_CHARS (4096); decode mirrors both bounds (bytes allow UTF-8).
    private const val maxToolInputsChars = 1024
    private const val maxToolInputsBytes = 1024 * 4
    private const val maxToolDiffChars = 4096
    private const val maxToolDiffBytes = 4096 * 4
    private const val maxApprovalTextBytes = 256
    private const val maxApprovalInputsBytes = 1024
    private const val maxConversationIdBytes = 128
    private const val maxProviderModelBytes = 128
    private const val maxSkillSelection = 64
    private const val maxSkillNameBytes = 128
    private val TOOL_NAME_REGEX = Regex("[A-Za-z0-9_.:-]+")
    private val envelopeKeys = setOf(
        "type", "id", "reply_to", "session_id", "conversation_id", "turn_id",
        "stream_id", "seq", "timestamp_ns", "trace_id", "content_type",
        "payload_count", "flags", "body",
    )

    fun encodeHello(requestId: String, timestampNs: Long, turnEventWaitMillis: Int): List<ByteArray> {
        val id = token("id", requestId)
        requireTimestamp(timestampNs)
        require(turnEventWaitMillis > 0) { "turn event wait must be positive" }
        return frames(
            linkedMapOf(
                "body" to linkedMapOf(
                    "turn_event_wait_ms" to turnEventWaitMillis.toLong(),
                    "versions" to listOf(1L, 2L, 3L, 4L),
                ),
                "id" to id,
                "payload_count" to 0L,
                "timestamp_ns" to timestampNs,
                "type" to "hello",
            )
        )
    }

    fun encodeTurnSubmit(
        requestId: String,
        sessionId: String,
        conversationId: String?,
        text: String,
        timestampNs: Long,
        regenerateOfTurn: String? = null,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = conversationId?.let { token("conversation_id", it) }
        requireTimestamp(timestampNs)
        require(text.isNotBlank()) { "turn text is required" }
        require(text.encodeToByteArray().size <= maxTextBytes) { "turn text exceeds byte limit" }
        val body = linkedMapOf<String, Any?>("text" to text)
        if (!regenerateOfTurn.isNullOrBlank()) body["regenerate_of_turn"] = regenerateOfTurn
        val envelope = linkedMapOf<String, Any?>("body" to body)
        if (conversation != null) envelope["conversation_id"] = conversation
        envelope["id"] = id
        envelope["payload_count"] = 0L
        envelope["session_id"] = session
        envelope["timestamp_ns"] = timestampNs
        envelope["type"] = "turn.submit"
        return frames(envelope)
    }

    fun encodePluginCatalog(
        requestId: String,
        sessionId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to emptyMap<String, Any?>(),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "plugin.catalog",
            )
        )
    }

    fun encodeChatsList(
        requestId: String,
        sessionId: String,
        timestampNs: Long,
        deviceId: String? = null,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        val body = if (deviceId == null) {
            emptyMap<String, Any?>()
        } else {
            linkedMapOf<String, Any?>("device_id" to token("device_id", deviceId))
        }
        return frames(
            linkedMapOf(
                "body" to body,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "chats.list",
            )
        )
    }

    fun encodeChatsRead(
        requestId: String,
        sessionId: String,
        conversationId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = token("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>("conversation_id" to conversation),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "chats.read",
            )
        )
    }

    fun encodeToolApprove(
        requestId: String,
        sessionId: String,
        toolRunId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val run = token("tool_run_id", toolRunId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>("tool_run_id" to run),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "tool.approve",
            )
        )
    }

    /** `policy == null` fetches the effective per-chat policy; otherwise it must be ask or allow_all. */
    fun encodeApprovalPolicy(
        requestId: String,
        sessionId: String,
        conversationId: String,
        policy: String?,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = token("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        val body: Map<String, Any?> = if (policy == null) {
            emptyMap()
        } else {
            requireApprovalPolicy(policy)
            linkedMapOf<String, Any?>("policy" to policy)
        }
        return frames(
            linkedMapOf(
                "body" to body,
                "conversation_id" to conversation,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "approval.policy",
            )
        )
    }

    fun encodeApprovalAlways(
        requestId: String,
        sessionId: String,
        conversationId: String,
        toolName: String,
        toolRunId: String?,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = token("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        require(toolName.isNotBlank()) { "tool_name is required" }
        requireBoundedSafeText("tool_name", toolName, maxApprovalTextBytes)
        val body = linkedMapOf<String, Any?>("tool_name" to toolName)
        if (!toolRunId.isNullOrBlank()) body["tool_run_id"] = token("tool_run_id", toolRunId)
        return frames(
            linkedMapOf(
                "body" to body,
                "conversation_id" to conversation,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "approval.always",
            )
        )
    }

    /** `approval.always.clear` — body is closed to `tool_name` (revocation is memory-scoped). */
    fun encodeApprovalAlwaysClear(
        requestId: String,
        sessionId: String,
        conversationId: String,
        toolName: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = token("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        require(toolName.isNotBlank()) { "tool_name is required" }
        requireBoundedSafeText("tool_name", toolName, maxApprovalTextBytes)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>("tool_name" to toolName),
                "conversation_id" to conversation,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "approval.always.clear",
            )
        )
    }

    fun encodeApprovalInputs(
        requestId: String,
        sessionId: String,
        toolRunId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val run = token("tool_run_id", toolRunId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>("tool_run_id" to run),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "approval.inputs",
            )
        )
    }

    /** `mode == null` fetches the effective per-chat mode; otherwise it must be a known mode. */
    fun encodeFileAccess(
        requestId: String,
        sessionId: String,
        conversationId: String,
        mode: String?,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = token("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        val body: Map<String, Any?> = if (mode == null) {
            emptyMap()
        } else {
            requireFileMode(mode)
            linkedMapOf<String, Any?>("mode" to mode)
        }
        return frames(
            linkedMapOf(
                "body" to body,
                "conversation_id" to conversation,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "file.access",
            )
        )
    }

    fun encodeContextUsage(
        requestId: String,
        sessionId: String,
        conversationId: String?,
        timestampNs: Long,
    ): List<ByteArray> = encodeContextCommand(
        requestId = requestId,
        sessionId = sessionId,
        conversationId = conversationId,
        wireType = "context.usage",
        body = null,
        timestampNs = timestampNs,
    )

    fun encodeContextCompact(
        requestId: String,
        sessionId: String,
        conversationId: String,
        timestampNs: Long,
    ): List<ByteArray> = encodeContextCommand(
        requestId = requestId,
        sessionId = sessionId,
        conversationId = conversationId,
        wireType = "context.compact",
        body = null,
        timestampNs = timestampNs,
    )

    fun encodeContextCompaction(
        requestId: String,
        sessionId: String,
        autoCompact: Boolean,
        timestampNs: Long,
    ): List<ByteArray> = encodeContextCommand(
        requestId = requestId,
        sessionId = sessionId,
        conversationId = null,
        wireType = "context.compaction",
        body = linkedMapOf<String, Any?>("auto_compact" to autoCompact),
        timestampNs = timestampNs,
    )

    private fun encodeContextCommand(
        requestId: String,
        sessionId: String,
        conversationId: String?,
        wireType: String,
        body: Map<String, Any?>?,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        require(wireType != "context.compact" || !conversationId.isNullOrBlank()) {
            "context.compact requires a conversation id"
        }
        val envelope = linkedMapOf<String, Any?>(
            "id" to id,
            "payload_count" to 0L,
            "session_id" to session,
            "timestamp_ns" to timestampNs,
            "type" to wireType,
        )
        if (body != null) {
            envelope["body"] = body
        }
        if (conversationId != null) {
            envelope["conversation_id"] = token("conversation_id", conversationId)
        }
        return frames(envelope)
    }

    fun encodeProviderCatalog(
        requestId: String,
        sessionId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>(),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "provider.catalog",
            )
        )
    }

    /** `model == null` selects the provider default. */
    fun encodeProviderSelect(
        requestId: String,
        sessionId: String,
        provider: String,
        model: String?,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        if (provider !in ZaraProviders.SUPPORTED) {
            throw ZaraWireException("provider.select provider is unsupported")
        }
        val body = linkedMapOf<String, Any?>("provider" to provider)
        if (!model.isNullOrBlank()) {
            body["model"] = requireBoundedSafeText("model", model, maxProviderModelBytes)
        }
        return frames(
            linkedMapOf(
                "body" to body,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "provider.select",
            )
        )
    }

    /** Pin a provider/model snapshot onto one conversation only. */
    fun encodeConversationPin(
        requestId: String,
        sessionId: String,
        conversationId: String,
        provider: String,
        model: String?,
        timestampNs: Long,
    ): List<ByteArray> = encodeConversationCommand(
        requestId = requestId,
        sessionId = sessionId,
        conversationId = conversationId,
        wireType = "conversation.pin",
        body = providerModelBody(provider, model),
        timestampNs = timestampNs,
    )

    /** Read-only pin snapshot request for one conversation. */
    fun encodeConversationPinFetch(
        requestId: String,
        sessionId: String,
        conversationId: String,
        timestampNs: Long,
    ): List<ByteArray> = encodeConversationCommand(
        requestId = requestId,
        sessionId = sessionId,
        conversationId = conversationId,
        wireType = "conversation.pin.fetch",
        body = linkedMapOf(),
        timestampNs = timestampNs,
    )

    /**
     * Scope one conversation's loaded skills; `null` inherits the default
     * selection, an empty list is rejected the same way the daemon rejects it.
     */
    fun encodeConversationSkills(
        requestId: String,
        sessionId: String,
        conversationId: String,
        skills: List<String>?,
        timestampNs: Long,
    ): List<ByteArray> {
        if (skills != null) {
            if (skills.isEmpty()) throw ZaraWireException("skills must be non-empty or null")
            if (skills.size > maxSkillSelection) throw ZaraWireException("skills exceeds the entry limit")
            skills.forEach { requireBoundedSafeText("skill name", it, maxSkillNameBytes) }
        }
        val body: Map<String, Any?> = if (skills == null) {
            linkedMapOf()
        } else {
            linkedMapOf("skills" to skills.toList())
        }
        return encodeConversationCommand(
            requestId = requestId,
            sessionId = sessionId,
            conversationId = conversationId,
            wireType = "conversation.skills",
            body = body,
            timestampNs = timestampNs,
        )
    }

    /** Read-only discovered-skill catalog request. */
    fun encodeSkillCatalog(
        requestId: String,
        sessionId: String,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to linkedMapOf<String, Any?>(),
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to "skill.catalog",
            )
        )
    }

    private fun providerModelBody(provider: String, model: String?): Map<String, Any?> {
        if (provider !in ZaraProviders.SUPPORTED) {
            throw ZaraWireException("conversation.pin provider is unsupported")
        }
        val body = linkedMapOf<String, Any?>("provider" to provider)
        if (!model.isNullOrBlank()) {
            body["model"] = requireBoundedSafeText("model", model, maxProviderModelBytes)
        }
        return body
    }

    private fun encodeConversationCommand(
        requestId: String,
        sessionId: String,
        conversationId: String,
        wireType: String,
        body: Map<String, Any?>,
        timestampNs: Long,
    ): List<ByteArray> {
        val id = token("id", requestId)
        val session = token("session_id", sessionId)
        val conversation = wireToken("conversation_id", conversationId)
        requireTimestamp(timestampNs)
        return frames(
            linkedMapOf(
                "body" to body,
                "conversation_id" to conversation,
                "id" to id,
                "payload_count" to 0L,
                "session_id" to session,
                "timestamp_ns" to timestampNs,
                "type" to wireType,
            )
        )
    }

    fun decode(frames: List<ByteArray>): TextServerMessage {
        if (frames.size != 2 || !frames[0].contentEquals(marker)) {
            throw ZaraWireException("invalid ZARA/1 text frame")
        }
        if (frames[1].size > maxEnvelopeBytes) throw ZaraWireException("envelope exceeds byte limit")
        val parsed = StrictJsonParser(decodeUtf8(frames[1])).parseObject()
        rejectUnknown(parsed, envelopeKeys, "envelope")
        requireLong(parsed, "payload_count", exact = 0)
        requireLong(parsed, "timestamp_ns", minimum = 0)
        val type = requireString(parsed, "type", 64)
        val id = wireToken("id", requireString(parsed, "id", maxIdBytes))
        val sessionId = optionalToken(parsed, "session_id")
        val replyTo = optionalToken(parsed, "reply_to")
        val conversationId = optionalToken(parsed, "conversation_id")
        val turnId = optionalToken(parsed, "turn_id")
        val sequence = optionalLong(parsed, "seq")
        val body = optionalObject(parsed, "body")

        return when (type) {
            "hello.ok" -> {
                val negotiatedVersion = requireProtocolVersion(body)
                val allowedHelloKeys = if (negotiatedVersion >= 2) {
                    setOf(
                        "version", "max_payload_frames", "max_payload_frame_bytes",
                        "max_payload_bytes", "audio_output_format", "turn_event_wait_ms",
                    )
                } else {
                    setOf(
                        "version", "max_payload_frames", "max_payload_frame_bytes",
                        "max_payload_bytes", "audio_output_format",
                    )
                }
                rejectUnknown(body, allowedHelloKeys, "hello.ok body")
                val turnEventWaitMillis = if (negotiatedVersion >= 2) {
                    optionalPositiveInt(body, "turn_event_wait_ms")
                } else {
                    null
                }
                TextServerMessage.HelloOk(
                    id = id,
                    replyTo = wireRequired(replyTo, "hello.ok requires reply_to"),
                    sessionId = wireRequired(sessionId, "hello.ok requires session_id"),
                    version = negotiatedVersion,
                    maxPayloadFrames = requirePositiveInt(body, "max_payload_frames"),
                    maxPayloadFrameBytes = requirePositiveInt(body, "max_payload_frame_bytes"),
                    maxPayloadBytes = requirePositiveInt(body, "max_payload_bytes"),
                    turnEventWaitMillis = turnEventWaitMillis,
                )
            }
            "turn.accepted" -> {
                rejectUnknown(body, emptySet(), "turn.accepted body")
                TextServerMessage.TurnAccepted(
                    id = id,
                    replyTo = wireRequired(replyTo, "turn.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "turn.accepted requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "turn.accepted requires turn_id"),
                )
            }
            "turn.started", "assistant.started" -> {
                rejectUnknown(body, emptySet(), "$type body")
                TextServerMessage.Progress(
                    id = id,
                    sessionId = wireRequired(sessionId, "$type requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "$type requires turn_id"),
                    sequence = wireRequired(sequence, "$type requires seq"),
                    type = type,
                )
            }
            "tool.queued", "tool.started", "tool.waiting", "tool.completed", "tool.failed", "tool.cancelled" -> {
                decodeToolEvent(type, id, sessionId, conversationId, turnId, sequence, body)
            }
            "assistant.delta" -> {
                rejectUnknown(body, setOf("text"), "assistant.delta body")
                TextServerMessage.AssistantDelta(
                    id = id,
                    sessionId = wireRequired(sessionId, "assistant.delta requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "assistant.delta requires turn_id"),
                    sequence = wireRequired(sequence, "assistant.delta requires seq"),
                    text = requireBoundedText(body, "text"),
                )
            }
            "assistant.thought" -> {
                rejectUnknown(body, setOf("text"), "assistant.thought body")
                TextServerMessage.ThoughtDelta(
                    id = id,
                    sessionId = wireRequired(sessionId, "assistant.thought requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "assistant.thought requires turn_id"),
                    sequence = wireRequired(sequence, "assistant.thought requires seq"),
                    text = requireBoundedThoughtText(body),
                )
            }
            "assistant.completed" -> {
                rejectUnknown(body, setOf("text", "success"), "assistant.completed body")
                TextServerMessage.AssistantCompleted(
                    id = id,
                    sessionId = wireRequired(sessionId, "assistant.completed requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "assistant.completed requires turn_id"),
                    sequence = wireRequired(sequence, "assistant.completed requires seq"),
                    text = requireBoundedText(body, "text"),
                    success = requireBoolean(body, "success"),
                )
            }
            "turn.completed" -> {
                rejectUnknown(body, setOf("success", "reason"), "turn.completed body")
                TextServerMessage.TurnCompleted(
                    id = id,
                    sessionId = wireRequired(sessionId, "turn.completed requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "turn.completed requires turn_id"),
                    sequence = wireRequired(sequence, "turn.completed requires seq"),
                    success = requireBoolean(body, "success"),
                    reason = body["reason"]?.let { requireBoundedText(body, "reason") },
                )
            }
            "assistant.response" -> {
                rejectUnknown(body, setOf("text", "truncated"), "assistant.response body")
                TextServerMessage.AssistantResponse(
                    id = id,
                    sessionId = wireRequired(sessionId, "assistant.response requires session_id"),
                    conversationId = conversationId,
                    turnId = turnId,
                    sequence = sequence,
                    text = requireBoundedText(body, "text"),
                    truncated = requireBoolean(body, "truncated"),
                )
            }
            "protocol.error" -> {
                rejectUnknown(body, setOf("code", "message", "retryable"), "protocol.error body")
                TextServerMessage.ProtocolError(
                    id = id,
                    replyTo = replyTo,
                    sessionId = sessionId,
                    code = requireString(body, "code", 128),
                    message = requireString(body, "message", 1024),
                    retryable = requireBoolean(body, "retryable"),
                )
            }
            "context.usage.ok", "context.compaction.ok", "context.compact.ok" -> {
                decodeContextUsage(
                    type = type,
                    id = id,
                    replyTo = wireRequired(replyTo, "$type requires reply_to"),
                    sessionId = wireRequired(sessionId, "$type requires session_id"),
                    conversationId = conversationId,
                    body = wireRequired(body, "$type requires a body"),
                )
            }
            "turn.cancelled" -> {
                rejectUnknown(body, setOf("reason"), "turn.cancelled body")
                TextServerMessage.TurnCancelled(
                    id = id,
                    sessionId = wireRequired(sessionId, "turn.cancelled requires session_id"),
                    conversationId = conversationId,
                    turnId = wireRequired(turnId, "turn.cancelled requires turn_id"),
                    sequence = wireRequired(sequence, "turn.cancelled requires seq"),
                    reason = requireBoundedText(body, "reason"),
                )
            }
            "runtime.error" -> {
                rejectUnknown(body, setOf("reason", "fatal"), "runtime.error body")
                TextServerMessage.RuntimeError(
                    id = id,
                    sessionId = wireRequired(sessionId, "runtime.error requires session_id"),
                    conversationId = conversationId,
                    turnId = turnId,
                    sequence = sequence,
                    reason = requireBoundedText(body, "reason"),
                    fatal = requireBoolean(body, "fatal"),
                )
            }
            "runtime.stopped" -> {
                if (sequence != null) throw ZaraWireException("runtime.stopped must not carry seq")
                rejectUnknown(body, setOf("reason"), "runtime.stopped body")
                TextServerMessage.RuntimeStopped(
                    id = id,
                    sessionId = wireRequired(sessionId, "runtime.stopped requires session_id"),
                    conversationId = conversationId,
                    turnId = turnId,
                    sequence = sequence,
                    reason = requireBoundedText(body, "reason"),
                )
            }
            "plugin.catalog.completed" -> {
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("plugin.catalog.completed has invalid fields")
                }
                val (entries, truncated) = ai.zara.app.plugins.PluginCatalogWire.decodeEntries(body)
                TextServerMessage.PluginCatalogCompleted(
                    id = id,
                    replyTo = wireRequired(replyTo, "plugin.catalog.completed requires reply_to"),
                    sessionId = wireRequired(sessionId, "plugin.catalog.completed requires session_id"),
                    entries = entries,
                    truncated = truncated,
                )
            }
            "chats.list.completed" -> {
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("chats.list.completed has invalid fields")
                }
                val (chats, truncated) = ai.zara.app.peer.RemoteChatsWire.decodeSummaries(body)
                TextServerMessage.ChatsListCompleted(
                    id = id,
                    replyTo = wireRequired(replyTo, "chats.list.completed requires reply_to"),
                    sessionId = wireRequired(sessionId, "chats.list.completed requires session_id"),
                    chats = chats,
                    truncated = truncated,
                )
            }
            "chats.read.completed" -> {
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("chats.read.completed has invalid fields")
                }
                val chat = ai.zara.app.peer.RemoteChatsWire.decodeRecord(body)
                TextServerMessage.ChatsReadCompleted(
                    id = id,
                    replyTo = wireRequired(replyTo, "chats.read.completed requires reply_to"),
                    sessionId = wireRequired(sessionId, "chats.read.completed requires session_id"),
                    chat = chat,
                )
            }
            "tool.approve.accepted" -> {
                rejectUnknown(body, emptySet(), "tool.approve.accepted body")
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("tool.approve.accepted has invalid fields")
                }
                TextServerMessage.CommandAcknowledged(
                    id = id,
                    replyTo = wireRequired(replyTo, "tool.approve.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "tool.approve.accepted requires session_id"),
                )
            }
            "approval.always.accepted" -> {
                rejectUnknown(body, emptySet(), "approval.always.accepted body")
                if (turnId != null || sequence != null) {
                    throw ZaraWireException("approval.always.accepted has invalid fields")
                }
                TextServerMessage.CommandAcknowledged(
                    id = id,
                    replyTo = wireRequired(replyTo, "approval.always.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "approval.always.accepted requires session_id"),
                )
            }
            "approval.always.clear.accepted" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "policy", "allowed_tools", "revoked"),
                    "approval.always.clear.accepted body",
                )
                if (turnId != null || sequence != null) {
                    throw ZaraWireException("approval.always.clear.accepted has invalid fields")
                }
                val policy = requireString(body, "policy", 16)
                requireApprovalPolicy(policy)
                TextServerMessage.ApprovalAlwaysCleared(
                    id = id,
                    replyTo = wireRequired(replyTo, "approval.always.clear.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "approval.always.clear.accepted requires session_id"),
                    conversationId = wireApprovalConversation(body, "approval.always.clear.accepted", conversationId),
                    policy = policy,
                    allowedTools = requireBoundedStringList(body, "allowed_tools", 64, maxApprovalTextBytes),
                    revoked = requireBoolean(body, "revoked"),
                )
            }
            "approval.policy.accepted" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "policy", "allowed_tools"),
                    "approval.policy.accepted body",
                )
                if (turnId != null || sequence != null) {
                    throw ZaraWireException("approval.policy.accepted has invalid fields")
                }
                val policy = requireString(body, "policy", 16)
                requireApprovalPolicy(policy)
                TextServerMessage.ApprovalPolicyAccepted(
                    id = id,
                    replyTo = wireRequired(replyTo, "approval.policy.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "approval.policy.accepted requires session_id"),
                    conversationId = wireApprovalConversation(body, "approval.policy.accepted", conversationId),
                    policy = policy,
                    allowedTools = requireBoundedStringList(body, "allowed_tools", 64, maxApprovalTextBytes),
                )
            }
            "approval.inputs.accepted" -> {
                rejectUnknown(body, setOf("tool_name", "inputs"), "approval.inputs.accepted body")
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("approval.inputs.accepted has invalid fields")
                }
                TextServerMessage.ApprovalInputsAccepted(
                    id = id,
                    replyTo = wireRequired(replyTo, "approval.inputs.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "approval.inputs.accepted requires session_id"),
                    toolName = requireBoundedSafeText(body, "tool_name", maxApprovalTextBytes),
                    inputs = requireBoundedSafeText(body, "inputs", maxApprovalInputsBytes),
                )
            }
            "file.access.accepted" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "mode", "revision"),
                    "file.access.accepted body",
                )
                if (turnId != null || sequence != null) {
                    throw ZaraWireException("file.access.accepted has invalid fields")
                }
                val mode = requireString(body, "mode", 16)
                requireFileMode(mode)
                TextServerMessage.FileAccessAccepted(
                    id = id,
                    replyTo = wireRequired(replyTo, "file.access.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "file.access.accepted requires session_id"),
                    conversationId = requireBoundedConversationId(body, "file.access.accepted"),
                    mode = mode,
                    revision = requireLong(body, "revision", minimum = 0),
                )
            }
            "provider.selected" -> {
                rejectUnknown(
                    body,
                    setOf("provider", "model", "applied", "error"),
                    "provider.selected body",
                )
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("provider.selected has invalid fields")
                }
                val provider = requireString(body, "provider", 64)
                if (provider !in ZaraProviders.SUPPORTED) {
                    throw ZaraWireException("provider.selected provider is unsupported")
                }
                TextServerMessage.ProviderSelected(
                    id = id,
                    replyTo = wireRequired(replyTo, "provider.selected requires reply_to"),
                    sessionId = wireRequired(sessionId, "provider.selected requires session_id"),
                    provider = provider,
                    model = requireBoundedSafeText(body, "model", maxProviderModelBytes),
                    applied = requireBoolean(body, "applied"),
                    error = requireBoundedSafeText(body, "error", maxApprovalTextBytes),
                )
            }
            "provider.catalog.completed" -> {
                rejectUnknown(body, setOf("providers", "active"), "provider.catalog.completed body")
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("provider.catalog.completed has invalid fields")
                }
                TextServerMessage.ProviderCatalogCompleted(
                    id = id,
                    replyTo = wireRequired(replyTo, "provider.catalog.completed requires reply_to"),
                    sessionId = wireRequired(sessionId, "provider.catalog.completed requires session_id"),
                    providers = decodeProviderCatalogEntries(body),
                    active = decodeActiveProviderSelection(body),
                )
            }
            "conversation.pinned" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "endpoint", "error", "key_source", "model", "provider", "applied"),
                    "conversation.pinned body",
                )
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("conversation.pinned has invalid fields")
                }
                TextServerMessage.ConversationPinned(
                    id = id,
                    replyTo = wireRequired(replyTo, "conversation.pinned requires reply_to"),
                    sessionId = wireRequired(sessionId, "conversation.pinned requires session_id"),
                    conversationId = requireBoundedConversationId(body, "conversation.pinned"),
                    provider = requireString(body, "provider", 64),
                    model = requireBoundedSafeText(body, "model", maxProviderModelBytes),
                    endpoint = requireBoundedSafeText(body, "endpoint", maxApprovalInputsBytes),
                    keySource = requireBoundedSafeText(body, "key_source", maxApprovalTextBytes),
                    applied = requireBoolean(body, "applied"),
                    error = requireBoundedSafeText(body, "error", maxApprovalTextBytes),
                )
            }
            "conversation.pin.snapshot" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "endpoint", "key_source", "model", "provider"),
                    "conversation.pin.snapshot body",
                )
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("conversation.pin.snapshot has invalid fields")
                }
                TextServerMessage.ConversationPinSnapshot(
                    id = id,
                    replyTo = wireRequired(replyTo, "conversation.pin.snapshot requires reply_to"),
                    sessionId = wireRequired(sessionId, "conversation.pin.snapshot requires session_id"),
                    conversationId = requireBoundedConversationId(body, "conversation.pin.snapshot"),
                    provider = requireString(body, "provider", 64),
                    model = requireBoundedSafeText(body, "model", maxProviderModelBytes),
                    endpoint = requireBoundedSafeText(body, "endpoint", maxApprovalInputsBytes),
                    keySource = requireBoundedSafeText(body, "key_source", maxApprovalTextBytes),
                )
            }
            "conversation.skills.accepted" -> {
                rejectUnknown(
                    body,
                    setOf("conversation_id", "error", "skills", "applied"),
                    "conversation.skills.accepted body",
                )
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("conversation.skills.accepted has invalid fields")
                }
                TextServerMessage.ConversationSkillsAccepted(
                    id = id,
                    replyTo = wireRequired(replyTo, "conversation.skills.accepted requires reply_to"),
                    sessionId = wireRequired(sessionId, "conversation.skills.accepted requires session_id"),
                    conversationId = requireBoundedConversationId(body, "conversation.skills.accepted"),
                    skills = requireBoundedStringList(body, "skills", maxSkillSelection, maxSkillNameBytes),
                    applied = requireBoolean(body, "applied"),
                    error = requireBoundedSafeText(body, "error", maxApprovalTextBytes),
                )
            }
            "skill.catalog.completed" -> {
                rejectUnknown(body, setOf("skills"), "skill.catalog.completed body")
                if (conversationId != null || turnId != null || sequence != null) {
                    throw ZaraWireException("skill.catalog.completed has invalid fields")
                }
                val rawSkills = body["skills"] as? List<*>
                    ?: throw ZaraWireException("skill.catalog.completed skills must be a list")
                if (rawSkills.size > maxSkillSelection) {
                    throw ZaraWireException("skill.catalog.completed exceeds the entry limit")
                }
                val skills = rawSkills.map { entry ->
                    val raw = entry as? Map<*, *>
                        ?: throw ZaraWireException("skill catalog entry must be an object")
                    @Suppress("UNCHECKED_CAST")
                    val typed = raw as? Map<String, Any?>
                        ?: throw ZaraWireException("skill catalog entry must be an object")
                    rejectUnknown(typed, setOf("name", "description"), "skill catalog entry")
                    SkillCatalogEntryWire(
                        name = requireBoundedSafeText(typed, "name", maxSkillNameBytes),
                        description = requireBoundedSafeText(typed, "description", maxApprovalTextBytes),
                    )
                }
                TextServerMessage.SkillCatalogCompleted(
                    id = id,
                    replyTo = wireRequired(replyTo, "skill.catalog.completed requires reply_to"),
                    sessionId = wireRequired(sessionId, "skill.catalog.completed requires session_id"),
                    skills = skills,
                )
            }
            else -> throw ZaraWireException(
                "unsupported server text message type",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNSUPPORTED_MESSAGE,
            )
        }
    }

    private fun decodeContextUsage(
        type: String,
        id: String,
        replyTo: String,
        sessionId: String,
        conversationId: String?,
        body: Map<String, Any?>,
    ): TextServerMessage.ContextUsage {
        val allowed = if (type == "context.compact.ok") {
            setOf(
                "active_conversation_id", "auto_compact", "auto_compact_threshold_pct",
                "after_tokens", "before_tokens", "budget_tokens", "changed",
                "compaction_supported", "used_tokens",
            )
        } else {
            setOf(
                "active_conversation_id", "auto_compact", "auto_compact_threshold_pct",
                "budget_tokens", "compaction_supported", "used_tokens",
            )
        }
        rejectUnknown(body, allowed, "$type body")
        val snapshot = ContextUsageSnapshot(
            usedTokens = requireLong(body, "used_tokens", minimum = 0),
            budgetTokens = requireLong(body, "budget_tokens", minimum = 0),
            autoCompact = requireBoolean(body, "auto_compact"),
            autoCompactThresholdPct = requireLong(body, "auto_compact_threshold_pct", minimum = 0)
                .let { threshold ->
                    if (threshold > 100) throw ZaraWireException("auto_compact_threshold_pct exceeds 100")
                    threshold.toInt()
                },
            compactionSupported = requireBoolean(body, "compaction_supported"),
            activeConversationId = requireString(body, "active_conversation_id", maxConversationIdBytes),
        )
        var changed: Boolean? = null
        var beforeTokens: Long? = null
        var afterTokens: Long? = null
        if (type == "context.compact.ok") {
            changed = requireBoolean(body, "changed")
            beforeTokens = requireLong(body, "before_tokens", minimum = 0)
            afterTokens = requireLong(body, "after_tokens", minimum = 0)
            wireRequired(conversationId, "context.compact.ok requires conversation_id")
        }
        return TextServerMessage.ContextUsage(
            id = id,
            replyTo = replyTo,
            sessionId = sessionId,
            conversationId = conversationId,
            snapshot = snapshot,
            changed = changed,
            beforeTokens = beforeTokens,
            afterTokens = afterTokens,
        )
    }

    private fun decodeToolEvent(
        type: String,
        id: String,
        sessionId: String?,
        conversationId: String?,
        turnId: String?,
        sequence: Long?,
        body: Map<String, Any?>,
    ): TextServerMessage.ToolEvent {
        val toolRunId = wireToken("tool_run_id", requireString(body, "tool_run_id", 256))
        val toolName = requireString(body, "tool_name", 128)
        if (toolName.isEmpty() || TOOL_NAME_REGEX.matchEntire(toolName) == null) {
            throw ZaraWireException("tool_name is invalid")
        }
        val kind = when (type) {
            "tool.queued" -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name"), "tool.queued body")
                TextServerMessage.ToolEvent.Kind.Queued
            }
            "tool.started" -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name", "inputs"), "tool.started body")
                TextServerMessage.ToolEvent.Kind.Started(
                    inputs = optionalBoundedToolInputs(body),
                )
            }
            "tool.waiting" -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name", "kind", "prompt"), "tool.waiting body")
                val approvalKind = requireString(body, "kind", 64)
                if (approvalKind != "approval") throw ZaraWireException("tool.waiting kind must be approval")
                TextServerMessage.ToolEvent.Kind.WaitingForUser(
                    kind = approvalKind,
                    prompt = requireWireText(body, "prompt"),
                )
            }
            "tool.completed" -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name", "success", "result", "diff"), "tool.completed body")
                TextServerMessage.ToolEvent.Kind.Completed(
                    success = requireBoolean(body, "success"),
                    result = optionalBoundedToolResult(body),
                    diff = optionalBoundedToolDiff(body),
                )
            }
            "tool.failed" -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name", "reason", "result"), "tool.failed body")
                TextServerMessage.ToolEvent.Kind.Failed(
                    reason = requireWireText(body, "reason"),
                    result = optionalBoundedToolResult(body),
                )
            }
            else -> {
                rejectUnknown(body, setOf("tool_run_id", "tool_name", "reason"), "tool.cancelled body")
                TextServerMessage.ToolEvent.Kind.Cancelled(reason = requireWireText(body, "reason"))
            }
        }
        return TextServerMessage.ToolEvent(
            id = id,
            sessionId = wireRequired(sessionId, "$type requires session_id"),
            conversationId = conversationId,
            turnId = wireRequired(turnId, "$type requires turn_id"),
            sequence = wireRequired(sequence, "$type requires seq"),
            kind = kind,
            toolRunId = toolRunId,
            toolName = toolName,
        )
    }

    private fun requireWireText(objectValue: Map<String, Any?>, key: String): String {
        val value = requireString(objectValue, key, 256)
        if (value.any { it.code < 0x20 || it.code == 0x7F }) {
            throw ZaraWireException("$key contains control characters")
        }
        return value
    }

    private fun requireApprovalPolicy(policy: String) {
        if (policy != "ask" && policy != "allow_all") {
            throw ZaraWireException("policy must be ask or allow_all")
        }
    }

    private fun requireFileMode(mode: String) {
        if (mode !in setOf("readonly", "ask", "sandbox", "full")) {
            throw ZaraWireException("mode must be one of: readonly, ask, sandbox, full")
        }
    }

    private fun requireBoundedSafeText(objectValue: Map<String, Any?>, key: String, maximumBytes: Int): String {
        val value = requireString(objectValue, key, maximumBytes)
        if (value.any { it.code < 0x20 || it.code == 0x7F }) {
            throw ZaraWireException("$key contains control characters")
        }
        return value
    }

    private fun requireBoundedSafeText(key: String, value: String, maximumBytes: Int): String {
        if (value.encodeToByteArray().size > maximumBytes) throw ZaraWireException("$key exceeds byte limit")
        if (value.any { it.code < 0x20 || it.code == 0x7F }) {
            throw ZaraWireException("$key contains control characters")
        }
        return value
    }

    private fun requireBoundedStringList(
        objectValue: Map<String, Any?>,
        key: String,
        maxEntries: Int,
        maxEntryBytes: Int,
    ): List<String> {
        val value = objectValue[key] as? List<*> ?: throw ZaraWireException("$key must be a list")
        if (value.size > maxEntries) throw ZaraWireException("$key exceeds the entry limit")
        return value.map { entry ->
            val text = entry as? String ?: throw ZaraWireException("$key entries must be strings")
            if (text.isEmpty() || text.encodeToByteArray().size > maxEntryBytes) {
                throw ZaraWireException("$key entry is invalid")
            }
            if (text.any { it.code < 0x20 || it.code == 0x7F }) {
                throw ZaraWireException("$key entry contains control characters")
            }
            text
        }
    }

    /** The receipt body conversation id wins; the envelope echo is the desktop-compatible fallback. */
    private fun wireApprovalConversation(
        body: Map<String, Any?>,
        messageType: String,
        envelopeConversationId: String?,
    ): String {
        val bodyValue = body["conversation_id"]
        if (bodyValue == null) {
            if (envelopeConversationId.isNullOrBlank()) {
                throw ZaraWireException("$messageType requires conversation_id")
            }
            return envelopeConversationId
        }
        return requireBoundedConversationId(body, messageType)
    }

    private fun requireBoundedConversationId(objectValue: Map<String, Any?>, messageType: String): String {
        val value = requireString(objectValue, "conversation_id", maxConversationIdBytes)
        if (value.isEmpty()) {
            throw ZaraWireException("$messageType conversation_id must not be empty")
        }
        return value
    }

    private fun requireProtocolVersion(body: Map<String, Any?>): Int {
        val raw = body["version"] as? Long
            ?: throw ZaraWireException("version must be integer", code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_VERSION_MISMATCH)
        if (raw != 1L && raw != 2L && raw != 3L && raw != 4L) {
            throw ZaraWireException(
                "server protocol version $raw is not supported",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_VERSION_MISMATCH,
            )
        }
        return raw.toInt()
    }

    private fun optionalPositiveInt(body: Map<String, Any?>, key: String): Int? {
        val raw = body[key] ?: return null
        if (raw !is Long) throw ZaraWireException("$key must be integer")
        if (raw < 1 || raw > Int.MAX_VALUE) throw ZaraWireException("$key is out of range")
        return raw.toInt()
    }

    private fun frames(envelope: Map<String, Any?>): List<ByteArray> =
        listOf(marker.copyOf(), encodeJson(envelope).encodeToByteArray())

    private fun encodeJson(value: Any?): String = when (value) {
        null -> "null"
        is String -> buildString {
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
                    else -> if (character.code < 0x20) {
                        append("\\u%04x".format(character.code))
                    } else {
                        append(character)
                    }
                }
            }
            append('"')
        }
        is Boolean -> value.toString()
        is Byte, is Short, is Int, is Long -> value.toString()
        is List<*> -> value.joinToString(separator = ",", prefix = "[", postfix = "]") { encodeJson(it) }
        is Map<*, *> -> value.entries
            .map { (key, item) ->
                (key as? String ?: throw ZaraWireException("JSON object key must be string")) to item
            }
            .sortedBy { it.first }
            .joinToString(separator = ",", prefix = "{", postfix = "}") { (key, item) ->
                "${encodeJson(key)}:${encodeJson(item)}"
            }
        else -> throw ZaraWireException("unsupported JSON value")
    }

    private fun decodeUtf8(bytes: ByteArray): String = try {
        StandardCharsets.UTF_8.newDecoder()
            .onMalformedInput(CodingErrorAction.REPORT)
            .onUnmappableCharacter(CodingErrorAction.REPORT)
            .decode(ByteBuffer.wrap(bytes))
            .toString()
    } catch (error: Exception) {
        throw ZaraWireException("envelope is not valid UTF-8", error)
    }

    private fun token(name: String, value: String): String {
        val bytes = value.encodeToByteArray()
        require(value.isNotBlank() && bytes.size <= maxIdBytes) { "$name is invalid" }
        require(value.all { it.code in 0x21..0x7e }) { "$name must be printable ASCII" }
        return value
    }

    private fun wireToken(name: String, value: String): String = try {
        token(name, value)
    } catch (error: IllegalArgumentException) {
        throw ZaraWireException("$name is invalid", error)
    }

    private fun optionalToken(objectValue: Map<String, Any?>, key: String): String? {
        val value = objectValue[key] ?: return null
        if (value !is String) throw ZaraWireException("$key must be a string")
        return wireToken(key, value)
    }

    private fun requireTimestamp(value: Long) {
        require(value >= 0) { "timestamp must be non-negative" }
    }

    private fun decodeProviderCatalogEntries(body: Map<String, Any?>): List<ProviderCatalogEntryWire> {
        val entries = body["providers"] as? List<*>
            ?: throw ZaraWireException("provider.catalog.completed providers must be a list")
        if (entries.size > 8) throw ZaraWireException("provider.catalog.completed exceeds the provider limit")
        val seen = mutableSetOf<String>()
        return entries.map { entry ->
            val raw = entry as? Map<*, *> ?: throw ZaraWireException("provider catalog entry must be an object")
            val unknown = raw.keys.map { it as? String ?: "" }.toSet() - setOf("id", "requires_key", "models")
            if (unknown.isNotEmpty()) throw ZaraWireException("provider catalog entry has invalid fields")
            val providerId = raw["id"] as? String ?: throw ZaraWireException("provider catalog id is invalid")
            if (providerId !in ZaraProviders.SUPPORTED) {
                throw ZaraWireException("provider catalog id is unsupported")
            }
            if (!seen.add(providerId)) throw ZaraWireException("provider catalog id is duplicated")
            val requiresKey = raw["requires_key"] as? Boolean
                ?: throw ZaraWireException("provider catalog requires_key must be boolean")
            if (requiresKey != ZaraProviders.REQUIRES_KEY[providerId]) {
                throw ZaraWireException("provider catalog requires_key does not match the provider vocabulary")
            }
            val models = raw["models"] as? List<*> ?: throw ZaraWireException("provider catalog models must be a list")
            if (models.isEmpty() || models.size > 16) {
                throw ZaraWireException("provider catalog models are invalid")
            }
            val boundedModels = models.map { model ->
                val text = model as? String ?: throw ZaraWireException("provider catalog models entries must be strings")
                if (text.isEmpty() || text.encodeToByteArray().size > maxProviderModelBytes) {
                    throw ZaraWireException("provider catalog model entry is invalid")
                }
                if (text.any { it.code < 0x20 || it.code == 0x7F }) {
                    throw ZaraWireException("provider catalog model entry contains control characters")
                }
                text
            }
            ProviderCatalogEntryWire(providerId, requiresKey, boundedModels)
        }
    }

    private fun decodeActiveProviderSelection(body: Map<String, Any?>): ActiveProviderSelection? {
        val raw = body["active"] ?: return null
        if (raw !is Map<*, *>) throw ZaraWireException("provider catalog active must be an object")
        val unknown = raw.keys.filterIsInstance<String>().toSet() - setOf("provider", "model")
        if (unknown.isNotEmpty()) throw ZaraWireException("provider catalog active has invalid fields")
        val provider = raw["provider"] as? String ?: throw ZaraWireException("provider catalog active provider is invalid")
        if (provider !in ZaraProviders.SUPPORTED) {
            throw ZaraWireException("provider catalog active provider is unsupported")
        }
        val model = raw["model"] as? String ?: throw ZaraWireException("provider catalog active model is invalid")
        if (model.isEmpty() || model.encodeToByteArray().size > maxProviderModelBytes) {
            throw ZaraWireException("provider catalog active model is invalid")
        }
        return ActiveProviderSelection(provider, model)
    }

    private fun rejectUnknown(objectValue: Map<String, Any?>, allowed: Set<String>, name: String) {
        if ((objectValue.keys - allowed).isNotEmpty()) {
            throw ZaraWireException("$name contains unknown fields")
        }
    }

    private fun optionalObject(objectValue: Map<String, Any?>, key: String): Map<String, Any?> {
        val value = objectValue[key] ?: return emptyMap()
        @Suppress("UNCHECKED_CAST")
        return value as? Map<String, Any?> ?: throw ZaraWireException("$key must be an object")
    }

    private fun requireString(objectValue: Map<String, Any?>, key: String, maximumBytes: Int): String {
        val value = objectValue[key] as? String ?: throw ZaraWireException("$key must be a string")
        if (value.encodeToByteArray().size > maximumBytes) throw ZaraWireException("$key exceeds byte limit")
        return value
    }

    private fun requireBoundedText(objectValue: Map<String, Any?>, key: String): String =
        requireString(objectValue, key, maxTextBytes)

    private fun requireBoundedThoughtText(objectValue: Map<String, Any?>): String {
        val text = requireBoundedText(objectValue, "text")
        if (text.length > maxThoughtChars) throw ZaraWireException("text exceeds character limit")
        return text
    }

    private fun optionalBoundedToolResult(objectValue: Map<String, Any?>): String {
        val value = objectValue["result"] ?: return ""
        if (value !is String) throw ZaraWireException("result must be a string")
        if (value.length > maxToolResultChars) throw ZaraWireException("result exceeds character limit")
        if (value.encodeToByteArray().size > maxToolResultBytes) throw ZaraWireException("result exceeds byte limit")
        return value
    }

    private fun optionalBoundedToolInputs(objectValue: Map<String, Any?>): String {
        val value = objectValue["inputs"] ?: return ""
        if (value !is String) throw ZaraWireException("inputs must be a string")
        if (value.length > maxToolInputsChars) throw ZaraWireException("inputs exceeds character limit")
        if (value.encodeToByteArray().size > maxToolInputsBytes) throw ZaraWireException("inputs exceeds byte limit")
        return value
    }

    private fun optionalBoundedToolDiff(objectValue: Map<String, Any?>): String {
        val value = objectValue["diff"] ?: return ""
        if (value !is String) throw ZaraWireException("diff must be a string")
        if (value.length > maxToolDiffChars) throw ZaraWireException("diff exceeds character limit")
        if (value.encodeToByteArray().size > maxToolDiffBytes) throw ZaraWireException("diff exceeds byte limit")
        return value
    }

    private fun requireBoolean(objectValue: Map<String, Any?>, key: String): Boolean =
        objectValue[key] as? Boolean ?: throw ZaraWireException("$key must be boolean")

    private fun requirePositiveInt(objectValue: Map<String, Any?>, key: String): Int {
        val value = requireLong(objectValue, key, minimum = 1)
        if (value > Int.MAX_VALUE) throw ZaraWireException("$key is too large")
        return value.toInt()
    }

    private fun requireLong(
        objectValue: Map<String, Any?>,
        key: String,
        minimum: Long? = null,
        exact: Long? = null,
    ): Long {
        val value = objectValue[key] as? Long ?: throw ZaraWireException("$key must be integer")
        if (minimum != null && value < minimum) throw ZaraWireException("$key is below minimum")
        if (exact != null && value != exact) throw ZaraWireException("$key has unsupported value")
        return value
    }

    private fun optionalLong(objectValue: Map<String, Any?>, key: String): Long? {
        val value = objectValue[key] ?: return null
        return value as? Long ?: throw ZaraWireException("$key must be integer")
    }

    private fun <T : Any> wireRequired(value: T?, message: String): T =
        value ?: throw ZaraWireException(message)
}

private class StrictJsonParser(private val source: String) {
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
        if (containerDepth >= maxContainerDepth) fail("JSON nesting exceeds depth limit")
        containerDepth += 1
    }

    private fun leaveContainer() {
        containerDepth -= 1
    }

    private fun parseString(): String {
        expect('"')
        val result = StringBuilder()
        while (index < source.length) {
            val character = source[index++]
            when (character) {
                '"' -> return result.toString()
                '\\' -> {
                    if (index >= source.length) fail("unterminated escape")
                    when (val escaped = source[index++]) {
                        '"', '\\', '/' -> result.append(escaped)
                        'b' -> result.append('\b')
                        'f' -> result.append('\u000C')
                        'n' -> result.append('\n')
                        'r' -> result.append('\r')
                        't' -> result.append('\t')
                        'u' -> result.append(parseUnicodeEscape())
                        else -> fail("invalid JSON escape")
                    }
                }
                else -> {
                    if (character.code < 0x20) fail("control character in string")
                    result.append(character)
                }
            }
        }
        fail("unterminated string")
    }

    private fun parseUnicodeEscape(): Char {
        if (index + 4 > source.length) fail("truncated unicode escape")
        val text = source.substring(index, index + 4)
        val value = text.toIntOrNull(16) ?: fail("invalid unicode escape")
        index += 4
        return value.toChar()
    }

    private fun parseInteger(): Long {
        val start = index
        if (source[index] == '-') index++
        if (index >= source.length) fail("invalid number")
        if (source[index] == '0') {
            index++
            if (index < source.length && source[index].isDigit()) fail("leading zero")
        } else {
            if (source[index] !in '1'..'9') fail("invalid number")
            while (index < source.length && source[index].isDigit()) index++
        }
        if (index < source.length && source[index] in listOf('.', 'e', 'E')) fail("non-integer number")
        return source.substring(start, index).toLongOrNull() ?: fail("integer out of range")
    }

    private fun <T> parseLiteral(text: String, value: T): T {
        if (!source.startsWith(text, index)) fail("invalid literal")
        index += text.length
        return value
    }

    private fun skipWhitespace() {
        while (index < source.length && source[index] in listOf(' ', '\t', '\r', '\n')) index++
    }

    private fun expect(character: Char) {
        if (!consume(character)) fail("expected $character")
    }

    private fun consume(character: Char): Boolean {
        if (index < source.length && source[index] == character) {
            index++
            return true
        }
        return false
    }

    private fun fail(message: String): Nothing = throw ZaraWireException(message)

    private companion object {
        const val maxContainerDepth = 64
    }
}
