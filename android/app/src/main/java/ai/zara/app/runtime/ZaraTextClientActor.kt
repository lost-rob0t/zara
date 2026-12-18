package ai.zara.app.runtime

import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.conversations.TurnActivityEvent
import ai.zara.app.device.DeviceActionErrorCode
import ai.zara.app.device.DeviceActionResult
import ai.zara.app.diagnostics.ChatErrorDetails
import ai.zara.app.voice.VoiceCaptureContext
import ai.zara.app.voice.VoiceCommandClient
import ai.zara.app.voice.VoiceInboundMessage
import ai.zara.app.voice.VoiceServerReply
import ai.zara.app.voice.VoiceStreamEvent
import ai.zara.app.voice.ZaraVoiceInboundCodec
import ai.zara.app.voice.ZaraVoiceCodec
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors

fun interface TextDealerFactory {
    fun create(endpoint: String): TextDealer
}

interface TextDealer : AutoCloseable {
    fun send(frames: List<ByteArray>)
    fun receive(timeoutMillis: Int): List<ByteArray>?
    override fun close()
}

class StaleTextSessionException(message: String) : IllegalStateException(message)
class TextRequestTimeoutException(message: String) : IllegalStateException(message)

data class ConnectedTextSession(
    val generation: Long,
    val sessionId: String,
)

data class TextTurnResult(
    val conversationId: String?,
    val turnId: String,
    val text: String,
    val success: Boolean,
    val errorDetails: String? = null,
    val activity: List<TurnActivityBlock> = emptyList(),
)

/** Receipt for one approval/file-access/provider authority command (desktop parity). */
sealed interface ApprovalReceipt {
    val requestId: String

    /** `tool.approve.accepted` / `approval.always.accepted`. */
    data class Approved(override val requestId: String) : ApprovalReceipt

    data class Policy(
        override val requestId: String,
        val conversationId: String,
        val policy: String,
        val allowedTools: List<String>,
    ) : ApprovalReceipt

    data class Inputs(
        override val requestId: String,
        val toolName: String,
        val inputs: String,
    ) : ApprovalReceipt

    data class FileAccess(
        override val requestId: String,
        val conversationId: String,
        val mode: String,
        val revision: Long,
    ) : ApprovalReceipt

    /** `provider.selected`: applied=false carries a short actionable daemon error. */
    data class ProviderSelection(
        override val requestId: String,
        val provider: String,
        val model: String,
        val applied: Boolean,
        val error: String,
    ) : ApprovalReceipt

    /** `provider.catalog.completed`: bounded provider/model catalog + active selection. */
    data class ProviderCatalog(
        override val requestId: String,
        val providers: List<ProviderCatalogEntryWire>,
        val activeProvider: String?,
        val activeModel: String?,
    ) : ApprovalReceipt

    /** `conversation.pinned`: applied=false carries a short actionable daemon error. */
    data class ConversationPin(
        override val requestId: String,
        val conversationId: String,
        val provider: String,
        val model: String,
        val endpoint: String,
        val keySource: String,
        val applied: Boolean,
        val error: String,
    ) : ApprovalReceipt

    /** `conversation.pin.snapshot`: read-only pin snapshot for the open chat. */
    data class ConversationPinSnapshot(
        override val requestId: String,
        val conversationId: String,
        val provider: String,
        val model: String,
        val endpoint: String,
        val keySource: String,
    ) : ApprovalReceipt

    /** `conversation.skills.accepted`; empty `skills` inherits the default selection. */
    data class ConversationSkills(
        override val requestId: String,
        val conversationId: String,
        val skills: List<String>,
        val applied: Boolean,
        val error: String,
    ) : ApprovalReceipt

    /** `skill.catalog.completed`: bounded discovered-skill entries for the picker. */
    data class SkillCatalog(
        override val requestId: String,
        val skills: List<SkillCatalogEntryWire>,
    ) : ApprovalReceipt
}

/** Receipt for one context meter/compaction command (desktop parity). */
sealed interface ContextReceipt {
    val requestId: String

    data class Usage(
        override val requestId: String,
        val snapshot: ContextUsageSnapshot,
    ) : ContextReceipt

    data class Compacted(
        override val requestId: String,
        val snapshot: ContextUsageSnapshot,
        val changed: Boolean,
        val beforeTokens: Long,
        val afterTokens: Long,
    ) : ContextReceipt

    data class AutoCompact(
        override val requestId: String,
        val snapshot: ContextUsageSnapshot,
    ) : ContextReceipt
}

class ZaraTextClientActor(
    private val dealerFactory: TextDealerFactory,
    private val requestIds: Iterator<String> = generateSequence { java.util.UUID.randomUUID().toString().replace("-", "") }.iterator(),
    private val timestamps: Iterator<Long> = generateSequence { System.nanoTime() }.iterator(),
    requestTimeoutMillis: Int = DEFAULT_REQUEST_TIMEOUT_MILLIS,
    turnEventTimeoutMillis: Int = DEFAULT_TURN_EVENT_TIMEOUT_MILLIS,
    private val executor: ExecutorService = Executors.newSingleThreadExecutor { runnable ->
        Thread(runnable, "zara-android-text-client").apply { isDaemon = true }
    },
    private val audioOutputFormats: List<AudioOutputFormat> = emptyList(),
    private val deviceCapabilities: () -> Set<DeviceCapability> = { emptySet() },
    private val deviceActionHandler: DeviceActionHandler? = null,
    private val epochNanoseconds: () -> Long = { System.currentTimeMillis() * 1_000_000L },
) : TextSessionClient, VoiceCommandClient {
    companion object {
        private const val MAX_INTERLEAVED_VOICE_EVENTS = 256
        private const val MAX_TERMINAL_DEVICE_ACTIONS = 256

        /**
         * Upper bound for each blocking wait inside the turn event stream so
         * queued approval decisions are sent while the daemon holds the turn
         * open. The overall turn budget is unchanged.
         */
        private const val APPROVAL_COMMAND_POLL_MILLIS = 250

        /** Budget for hello, capability negotiation, turn acceptance, and voice acknowledgements. */
        const val DEFAULT_REQUEST_TIMEOUT_MILLIS = 15_000

        /**
         * Budget for each wait inside the open-ended turn event stream. Slow LLM
         * generations are normal; a silent stream window must not tear down a
         * healthy session.
         */
        const val DEFAULT_TURN_EVENT_TIMEOUT_MILLIS = 60_000

        /**
         * A consented daemon-side ingest of a multi-GB export parses and stores
         * for a long time; the run command waits a dedicated 30-minute budget.
         */
        const val IMPORT_RUN_BUDGET_MILLIS = 1_800_000

        /** Purges span both imported stores and can take minutes on big sources. */
        const val IMPORT_FORGET_BUDGET_MILLIS = 300_000
    }

    @Volatile
    private var requestBudgetMillis = validatedBudget(requestTimeoutMillis, "request timeout")

    @Volatile
    private var turnEventBudgetMillis = validatedBudget(turnEventTimeoutMillis, "turn event timeout")

    @Volatile
    private var negotiatedTurnEventBudgetMillis = turnEventBudgetMillis

    private var dealer: TextDealer? = null
    private var session: ConnectedTextSession? = null
    private val correlations = RequestCorrelations(limit = 256)
    private val approvalCommands = java.util.concurrent.ConcurrentLinkedQueue<ApprovalCommand>()
    private val pendingApprovalAcks = LinkedHashMap<String, ApprovalCommand>()
    private val contextCommands = java.util.concurrent.ConcurrentLinkedQueue<ContextCommand>()
    private val pendingContextAcks = LinkedHashMap<String, ContextCommand>()
    private val terminalDeviceActions = linkedSetOf<String>()
    private var voiceStreamObserver: ((VoiceStreamEvent) -> Unit)? = null
    private var voiceStreamFailureObserver: ((Throwable) -> Unit)? = null
    private var connectionFailureObserver: ((ai.zara.app.telemetry.ZaraFailure) -> Unit)? = null
    private var staleFrameObserver: ((messageType: String, currentGeneration: Long) -> Unit)? = null
    @Volatile
    private var turnStreamListener: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)? = null
    private var voicePumpActive = false
    private var selectedAudioOutputFormat: AudioOutputFormat? = null
    private var closed = false

    init {
        require(audioOutputFormats.size <= 8) { "audio output offer exceeds format limit" }
        require(audioOutputFormats.distinct() == audioOutputFormats) {
            "audio output offer contains duplicates"
        }
    }

    fun updateBudgets(requestTimeoutMillis: Int, turnEventTimeoutMillis: Int) {
        requestBudgetMillis = validatedBudget(requestTimeoutMillis, "request timeout")
        turnEventBudgetMillis = validatedBudget(turnEventTimeoutMillis, "turn event timeout")
        negotiatedTurnEventBudgetMillis = turnEventBudgetMillis
    }

    private fun validatedBudget(value: Int, name: String): Int {
        require(value > 0) { "$name must be positive" }
        return value
    }

    private fun applyNegotiatedTurnEventBudget(serverAcknowledgement: Int?) {
        negotiatedTurnEventBudgetMillis = when {
            serverAcknowledgement == null -> turnEventBudgetMillis
            serverAcknowledgement <= 0 -> turnEventBudgetMillis
            else -> minOf(turnEventBudgetMillis, serverAcknowledgement)
        }
    }

    /** Budget the current session negotiated for turn event stream waits. */
    fun negotiatedTurnEventBudgetMillis(): Int = negotiatedTurnEventBudgetMillis

    fun setVoiceStreamObserver(observer: ((VoiceStreamEvent) -> Unit)?) {
        voiceStreamObserver = observer
    }

    fun setVoiceStreamFailureObserver(observer: ((Throwable) -> Unit)?) {
        voiceStreamFailureObserver = observer
    }

    fun setConnectionFailureObserver(observer: ((ai.zara.app.telemetry.ZaraFailure) -> Unit)?) {
        connectionFailureObserver = observer
    }

    fun setStaleFrameObserver(observer: ((messageType: String, currentGeneration: Long) -> Unit)?) {
        staleFrameObserver = observer
    }

    override fun setTurnStreamListener(listener: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)?) {
        turnStreamListener = listener
    }

    fun negotiatedAudioOutputFormat(): AudioOutputFormat? = selectedAudioOutputFormat

    override fun connect(
        profile: ServerProfile,
        generation: Long,
    ): CompletableFuture<ConnectedTextSession> =
        submit {
            require(generation > 0) { "generation must be positive" }
            replaceDealer(profile)
            correlations.clear()
            terminalDeviceActions.clear()
            failPendingApprovalCommands(StaleTextSessionException("approval command belongs to a stale session"))
            session = null
            negotiatedTurnEventBudgetMillis = turnEventBudgetMillis
            val requestId = nextRequestId()
            val active = requireNotNull(dealer)
            val helloSessionId = if (audioOutputFormats.isEmpty()) {
                active.send(ZaraTextCodec.encodeHello(requestId, nextTimestamp(), turnEventBudgetMillis))
                val response = receiveMessage(active, requestBudgetMillis)
                if (response is TextServerMessage.ProtocolError) {
                    throw ZaraWireException(
                        "hello failed: ${response.code}",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                        serverCode = response.code,
                        retryable = response.retryable,
                    )
                }
                val hello = response as? TextServerMessage.HelloOk
                    ?: throw ZaraWireException(
                        "expected hello.ok",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                    )
                if (hello.replyTo != requestId) throw ZaraWireException("hello reply correlation mismatch")
                applyNegotiatedTurnEventBudget(hello.turnEventWaitMillis)
                selectedAudioOutputFormat = null
                hello.sessionId
            } else {
                active.send(
                    ZaraVoiceHelloCodec.encodeHello(
                        requestId = requestId,
                        timestampNs = nextTimestamp(),
                        audioOutputFormats = audioOutputFormats,
                        turnEventWaitMillis = turnEventBudgetMillis,
                    )
                )
                val helloFrames = active.receive(requestBudgetMillis)
                    ?: throw TextRequestTimeoutException("ZARA/1 voice hello timed out")
                val hello = ZaraVoiceHelloCodec.decodeHelloOk(helloFrames)
                if (hello.replyTo != requestId) throw ZaraWireException("voice hello reply correlation mismatch")
                if (hello.audioOutputFormat !in audioOutputFormats) {
                    throw ZaraWireException("server selected an unoffered audio output format")
                }
                applyNegotiatedTurnEventBudget(hello.turnEventWaitMillis)
                selectedAudioOutputFormat = hello.audioOutputFormat
                hello.sessionId
            }

            val advertisedCapabilities = deviceCapabilities()
            if (advertisedCapabilities.isNotEmpty() && deviceActionHandler == null) {
                throw ZaraWireException("executable device capabilities require an action handler")
            }
            val capabilityRequestId = nextRequestId()
            active.send(
                ZaraCapabilityCodec.encodeSnapshot(
                    requestId = capabilityRequestId,
                    sessionId = helloSessionId,
                    capabilities = advertisedCapabilities,
                    timestampNs = nextTimestamp(),
                )
            )
            val capabilityFrames = active.receive(requestBudgetMillis)
                ?: throw TextRequestTimeoutException("ZARA/1 capability negotiation timed out")
            val capabilityAck = ZaraCapabilityCodec.decodeSnapshotOk(capabilityFrames)
            if (capabilityAck.replyTo != capabilityRequestId) {
                throw ZaraWireException("capability snapshot reply correlation mismatch")
            }
            if (capabilityAck.sessionId != helloSessionId) {
                throw ZaraWireException("capability snapshot session is stale")
            }
            if (capabilityAck.capabilities != advertisedCapabilities) {
                throw ZaraWireException("server capability acknowledgement differs from advertisement")
            }

            val connected = ConnectedTextSession(generation, helloSessionId)
            session = connected
            connected
        }

    override fun submitText(
        generation: Long,
        sessionId: String,
        conversationId: String?,
        text: String,
        regenerateOfTurn: String?,
    ): CompletableFuture<TextTurnResult> = submit {
        val current = session
            ?: throw StaleTextSessionException("text client is not connected")
        if (current.generation != generation || current.sessionId != sessionId) {
            throw StaleTextSessionException("text request belongs to a stale session")
        }
        try {
            submitTextInternal(generation, sessionId, current, conversationId, text, regenerateOfTurn)
        } catch (error: Throwable) {
            reportConnectionFailureIfCurrent(error, current, ai.zara.app.telemetry.ZaraOperation.SUBMIT)
            throw error
        }
    }

    /**
     * Request the canonical plugin catalog from the remote runtime (issue #655).
     * Read-only projection: the wire reply carries no configuration values.
     * Failures are reported through the connection-failure observer like every
     * other queued request, so an abandoned catalog request cannot leave the
     * shared dealer queue poisoned for the next turn.
     */
    override fun pluginCatalog(
        generation: Long,
        sessionId: String,
    ): CompletableFuture<ai.zara.app.plugins.PluginCatalogState> = submit {
        val current = session
            ?: throw StaleTextSessionException("text client is not connected")
        if (current.generation != generation || current.sessionId != sessionId) {
            throw StaleTextSessionException("text request belongs to a stale session")
        }
        try {
            pluginCatalogInternal(current)
        } catch (error: Throwable) {
            reportConnectionFailureIfCurrent(error, current, ai.zara.app.telemetry.ZaraOperation.CATALOG)
            throw error
        }
    }

    private fun pluginCatalogInternal(
        connected: ConnectedTextSession,
    ): ai.zara.app.plugins.PluginCatalogState {
        val current = connected
        val active = dealer ?: throw StaleTextSessionException("text dealer is unavailable")
        val requestId = nextRequestId()
        active.send(
            ZaraTextCodec.encodePluginCatalog(requestId, current.sessionId, nextTimestamp())
        )
        while (true) {
            when (val reply = receiveMessage(active, requestBudgetMillis)) {
                is TextServerMessage.PluginCatalogCompleted -> {
                    if (reply.replyTo != requestId) {
                        throw ZaraWireException("plugin catalog reply correlation mismatch")
                    }
                    verifySession(reply.sessionId, current.sessionId)
                    return ai.zara.app.plugins.PluginCatalogState(
                        origin = ai.zara.app.plugins.PluginCatalogOrigin.REMOTE,
                        entries = reply.entries,
                        truncated = reply.truncated,
                        error = null,
                    )
                }
                is TextServerMessage.ProtocolError -> {
                    if (reply.replyTo != null && reply.replyTo != requestId) continue
                    throw ZaraWireException(
                        "plugin catalog request failed: ${reply.code}",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                        serverCode = reply.code,
                        retryable = reply.retryable,
                    )
                }
                is TextServerMessage.RuntimeStopped -> throw ZaraWireException(
                    "server runtime stopped during plugin catalog request: ${reply.reason}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                    retryable = true,
                )
                else -> Unit
            }
        }
        throw StaleTextSessionException("text session closed during plugin catalog request")
    }

    override fun remoteChats(
        generation: Long,
        sessionId: String,
        deviceId: String?,
    ): CompletableFuture<ai.zara.app.peer.RemoteChatsState> = submit {
        val current = session
            ?: throw StaleTextSessionException("text client is not connected")
        if (current.generation != generation || current.sessionId != sessionId) {
            throw StaleTextSessionException("text request belongs to a stale session")
        }
        val active = dealer ?: throw StaleTextSessionException("text dealer is unavailable")
        val requestId = nextRequestId()
        active.send(
            ZaraTextCodec.encodeChatsList(requestId, current.sessionId, nextTimestamp(), deviceId)
        )
        while (true) {
            when (val reply = receiveMessage(active, requestBudgetMillis)) {
                is TextServerMessage.ChatsListCompleted -> {
                    if (reply.replyTo != requestId) {
                        throw ZaraWireException("remote chats reply correlation mismatch")
                    }
                    verifySession(reply.sessionId, current.sessionId)
                    return@submit ai.zara.app.peer.RemoteChatsState(
                        origin = ai.zara.app.peer.RemoteChatsOrigin.REMOTE,
                        chats = reply.chats,
                        truncated = reply.truncated,
                        error = null,
                    )
                }
                is TextServerMessage.ProtocolError -> {
                    if (reply.replyTo != null && reply.replyTo != requestId) continue
                    throw ZaraWireException(
                        "remote chats request failed: ${reply.code}",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                        serverCode = reply.code,
                        retryable = reply.retryable,
                    )
                }
                is TextServerMessage.RuntimeStopped -> throw ZaraWireException(
                    "server runtime stopped during remote chats request: ${reply.reason}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                    retryable = true,
                )
                else -> Unit
            }
        }
        throw StaleTextSessionException("text session closed during remote chats request")
    }

    override fun readRemoteChat(
        generation: Long,
        sessionId: String,
        conversationId: String,
    ): CompletableFuture<ai.zara.app.peer.RemoteChatRecord> = submit {
        val current = session
            ?: throw StaleTextSessionException("text client is not connected")
        if (current.generation != generation || current.sessionId != sessionId) {
            throw StaleTextSessionException("text request belongs to a stale session")
        }
        val active = dealer ?: throw StaleTextSessionException("text dealer is unavailable")
        val requestId = nextRequestId()
        active.send(
            ZaraTextCodec.encodeChatsRead(requestId, current.sessionId, conversationId, nextTimestamp())
        )
        while (true) {
            when (val reply = receiveMessage(active, requestBudgetMillis)) {
                is TextServerMessage.ChatsReadCompleted -> {
                    if (reply.replyTo != requestId) {
                        throw ZaraWireException("remote chat reply correlation mismatch")
                    }
                    verifySession(reply.sessionId, current.sessionId)
                    return@submit reply.chat
                }
                is TextServerMessage.ProtocolError -> {
                    if (reply.replyTo != null && reply.replyTo != requestId) continue
                    throw ZaraWireException(
                        "remote chat request failed: ${reply.code}",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                        serverCode = reply.code,
                        retryable = reply.retryable,
                    )
                }
                is TextServerMessage.RuntimeStopped -> throw ZaraWireException(
                    "server runtime stopped during remote chat request: ${reply.reason}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                    retryable = true,
                )
                else -> Unit
            }
        }
        throw StaleTextSessionException("text session closed during remote chat request")
    }

    /**
     * Chunked chat-import transport (issue #539). These commands run on the
     * dedicated import connection this actor instance owns; the daemon-side
     * contract is coordinated separately. Budgets: per-chunk waits use the
     * request budget; a real ingest gets a long dedicated budget because
     * daemon-side parsing and storing of a 5.2 GB export is not instant.
     */
    fun importUploadBegin(
        generation: Long,
        sessionId: String,
        uploadId: String,
        archiveName: String,
        sizeBytes: Long,
    ): CompletableFuture<ImportReply.UploadAccepted> =
        importCommand(generation, sessionId) { active, requestId ->
            active.send(
                ZaraImportWire.encodeUploadBegin(
                    requestId, sessionId, uploadId, archiveName, sizeBytes, nextTimestamp(),
                )
            )
            receiveImportReply(active, requestBudgetMillis, requestId, sessionId)
        }.thenApply { it as ImportReply.UploadAccepted }

    fun importUploadChunk(
        generation: Long,
        sessionId: String,
        uploadId: String,
        seq: Long,
        chunk: ByteArray,
    ): CompletableFuture<ImportReply.ChunkAccepted> =
        importCommand(generation, sessionId) { active, requestId ->
            active.send(
                ZaraImportWire.encodeUploadChunk(requestId, sessionId, uploadId, seq, chunk, nextTimestamp())
            )
            receiveImportReply(active, requestBudgetMillis, requestId, sessionId)
        }.thenApply { it as ImportReply.ChunkAccepted }

    fun importUploadCommit(
        generation: Long,
        sessionId: String,
        uploadId: String,
        sha256: String,
    ): CompletableFuture<ImportReply.UploadCommitted> =
        importCommand(generation, sessionId) { active, requestId ->
            active.send(
                ZaraImportWire.encodeUploadCommit(requestId, sessionId, uploadId, sha256, nextTimestamp())
            )
            receiveImportReply(active, requestBudgetMillis, requestId, sessionId)
        }.thenApply { it as ImportReply.UploadCommitted }

    fun importUploadCancel(
        generation: Long,
        sessionId: String,
        uploadId: String,
    ): CompletableFuture<ImportReply.UploadCancelled> =
        importCommand(generation, sessionId) { active, requestId ->
            active.send(
                ZaraImportWire.encodeUploadCancel(requestId, sessionId, uploadId, nextTimestamp())
            )
            receiveImportReply(active, requestBudgetMillis, requestId, sessionId)
        }.thenApply { it as ImportReply.UploadCancelled }

    fun importRun(
        generation: Long,
        sessionId: String,
        uploadId: String,
        provider: String,
        dryRun: Boolean,
        consent: Boolean,
        excludeConversationIds: List<String>,
    ): CompletableFuture<String> =
        importCommand(generation, sessionId, budgetMillis = IMPORT_RUN_BUDGET_MILLIS) { active, requestId ->
            active.send(
                ZaraImportWire.encodeRun(
                    requestId, sessionId, uploadId, provider, dryRun, consent, excludeConversationIds, nextTimestamp(),
                )
            )
            receiveImportReply(active, IMPORT_RUN_BUDGET_MILLIS, requestId, sessionId)
        }.thenApply { (it as ImportReply.RunCompleted).resultJson }

    fun importForget(
        generation: Long,
        sessionId: String,
        source: String,
        channelId: String?,
        consent: Boolean,
    ): CompletableFuture<String> =
        importCommand(generation, sessionId, budgetMillis = IMPORT_FORGET_BUDGET_MILLIS) { active, requestId ->
            active.send(
                ZaraImportWire.encodeForget(requestId, sessionId, source, channelId, consent, nextTimestamp())
            )
            receiveImportReply(active, IMPORT_FORGET_BUDGET_MILLIS, requestId, sessionId)
        }.thenApply { (it as ImportReply.ForgetCompleted).resultJson }

    /** Snap the session, run one import command on the dedicated connection. */
    private fun importCommand(
        generation: Long,
        sessionId: String,
        budgetMillis: Int = requestBudgetMillis,
        command: (active: TextDealer, requestId: String) -> ImportReply,
    ): CompletableFuture<ImportReply> = submit {
        val current = session
            ?: throw StaleTextSessionException("text client is not connected")
        if (current.generation != generation || current.sessionId != sessionId) {
            throw StaleTextSessionException("import command belongs to a stale session")
        }
        val active = dealer ?: throw StaleTextSessionException("text dealer is unavailable")
        val requestId = nextRequestId()
        try {
            command(active, requestId)
        } catch (error: Throwable) {
            if (error is TextRequestTimeoutException && budgetMillis == requestBudgetMillis) {
                reportConnectionFailureIfCurrent(error, current, ai.zara.app.telemetry.ZaraOperation.SUBMIT)
            }
            throw error
        }
    }

    private fun receiveImportReply(
        active: TextDealer,
        timeoutMillis: Int,
        requestId: String,
        sessionId: String,
    ): ImportReply {
        while (true) {
            val frames = active.receive(timeoutMillis)
                ?: throw TextRequestTimeoutException("ZARA/1 import response timed out")
            val import = try {
                ZaraImportWire.decodeReply(frames)
            } catch (_: ZaraWireException) {
                null
            }
            if (import != null) {
                if (import.replyTo != requestId) {
                    throw ZaraWireException("import reply correlation mismatch")
                }
                verifySession(import.sessionId, sessionId)
                return import
            }
            when (val message = ZaraTextCodec.decode(frames)) {
                is TextServerMessage.ProtocolError -> throw ZaraWireException(
                    "import command failed: ${message.code}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                    serverCode = message.code,
                    retryable = message.retryable,
                )
                is TextServerMessage.RuntimeStopped -> throw ZaraWireException(
                    "server runtime stopped during import: ${message.reason}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                    retryable = true,
                )
                else -> Unit
            }
        }
    }

    /**
     * Approve the pending tool run once. Safe to call while a turn is open:
     * the daemon processes the decision mid-turn and publishes
     * `tool.approve.accepted` on the same stream.
     */
    override fun approveTool(
        generation: Long,
        sessionId: String,
        toolRunId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeToolApprove(requestId, sessionId, toolRunId, timestampNs)
    }

    /** Remember `toolName` as always-allowed for the chat and approve the pending run atomically. */
    override fun allowToolAlways(
        generation: Long,
        sessionId: String,
        conversationId: String,
        toolName: String,
        toolRunId: String?,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeApprovalAlways(
            requestId, sessionId, conversationId, toolName, toolRunId, timestampNs,
        )
    }

    override fun setApprovalPolicy(
        generation: Long,
        sessionId: String,
        conversationId: String,
        policy: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeApprovalPolicy(requestId, sessionId, conversationId, policy, timestampNs)
    }

    override fun fetchApprovalPolicy(
        generation: Long,
        sessionId: String,
        conversationId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeApprovalPolicy(requestId, sessionId, conversationId, null, timestampNs)
    }

    override fun fetchApprovalInputs(
        generation: Long,
        sessionId: String,
        toolRunId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeApprovalInputs(requestId, sessionId, toolRunId, timestampNs)
    }

    override fun fetchFileAccess(
        generation: Long,
        sessionId: String,
        conversationId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeFileAccess(requestId, sessionId, conversationId, null, timestampNs)
    }

    override fun setFileAccess(
        generation: Long,
        sessionId: String,
        conversationId: String,
        mode: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeFileAccess(requestId, sessionId, conversationId, mode, timestampNs)
    }

    override fun fetchContextUsage(
        generation: Long,
        sessionId: String,
        conversationId: String?,
    ): CompletableFuture<ContextReceipt> = submitContextCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeContextUsage(requestId, sessionId, conversationId, timestampNs)
    }

    override fun compactContext(
        generation: Long,
        sessionId: String,
        conversationId: String,
    ): CompletableFuture<ContextReceipt> = submitContextCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeContextCompact(requestId, sessionId, conversationId, timestampNs)
    }

    override fun setContextAutoCompact(
        generation: Long,
        sessionId: String,
        autoCompact: Boolean,
    ): CompletableFuture<ContextReceipt> = submitContextCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeContextCompaction(requestId, sessionId, autoCompact, timestampNs)
    }

    override fun providerCatalog(
        generation: Long,
        sessionId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeProviderCatalog(requestId, sessionId, timestampNs)
    }

    override fun providerSelect(
        generation: Long,
        sessionId: String,
        provider: String,
        model: String?,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeProviderSelect(requestId, sessionId, provider, model, timestampNs)
    }

    override fun conversationPin(
        generation: Long,
        sessionId: String,
        conversationId: String,
        provider: String,
        model: String?,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeConversationPin(requestId, sessionId, conversationId, provider, model, timestampNs)
    }

    override fun conversationPinFetch(
        generation: Long,
        sessionId: String,
        conversationId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeConversationPinFetch(requestId, sessionId, conversationId, timestampNs)
    }

    override fun conversationSkills(
        generation: Long,
        sessionId: String,
        conversationId: String,
        skills: List<String>?,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeConversationSkills(requestId, sessionId, conversationId, skills, timestampNs)
    }

    override fun skillCatalog(
        generation: Long,
        sessionId: String,
    ): CompletableFuture<ApprovalReceipt> = submitApprovalCommand(generation, sessionId) { requestId, timestampNs ->
        ZaraTextCodec.encodeSkillCatalog(requestId, sessionId, timestampNs)
    }

    /**
     * Queue one authority command. The frame is sent on the executor: either
     * by the open turn stream (which drains the queue between event polls) or
     * by a dedicated drain task when no turn is active. Receipts complete the
     * returned future from either path.
     */
    private fun submitApprovalCommand(
        generation: Long,
        sessionId: String,
        frames: (requestId: String, timestampNs: Long) -> List<ByteArray>,
    ): CompletableFuture<ApprovalReceipt> {
        val requestId = java.util.UUID.randomUUID().toString().replace("-", "")
        val command = ApprovalCommand(
            requestId = requestId,
            generation = generation,
            sessionId = sessionId,
            frames = frames(requestId, System.nanoTime()),
            future = CompletableFuture(),
        )
        approvalCommands.add(command)
        executor.execute { runApprovalCommand(command) }
        return command.future
    }

    private fun runApprovalCommand(command: ApprovalCommand) {
        if (command.future.isDone()) return
        if (closed) {
            command.future.completeExceptionally(IllegalStateException("text client is closed"))
            return
        }
        val current = session
        if (
            current == null ||
            current.generation != command.generation ||
            current.sessionId != command.sessionId
        ) {
            command.future.completeExceptionally(
                StaleTextSessionException("approval command belongs to a stale session"),
            )
            return
        }
        val active = dealer
        if (active == null) {
            command.future.completeExceptionally(StaleTextSessionException("text dealer is unavailable"))
            return
        }
        try {
            if (!command.sent) sendApprovalCommand(active, command)
        } catch (error: Throwable) {
            command.future.completeExceptionally(error)
            pendingApprovalAcks.remove(command.requestId)
            return
        }
        if (command.future.isDone()) return
        try {
            while (!command.future.isDone()) {
                val reply = receiveMessage(active, requestBudgetMillis)
                if (!routeApprovalAck(reply) && !routeContextAck(reply)) {
                    if (reply is TextServerMessage.ProtocolError) {
                        throw ZaraWireException(
                            "approval command failed: ${reply.code}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                            serverCode = reply.code,
                            retryable = reply.retryable,
                        )
                    }
                    throw ZaraWireException(
                        "unexpected response while awaiting an approval receipt",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                    )
                }
            }
        } catch (error: Throwable) {
            command.future.completeExceptionally(error)
            pendingApprovalAcks.remove(command.requestId)
        }
    }

    private fun sendApprovalCommand(active: TextDealer, command: ApprovalCommand) {
        if (command.future.isDone()) return
        active.send(command.frames)
        command.sent = true
        pendingApprovalAcks[command.requestId] = command
    }

    /** Sends every queued approval command; called from the turn stream between event polls. */
    private fun sendPendingApprovalCommands(active: TextDealer) {
        while (true) {
            val command = approvalCommands.poll() ?: return
            try {
                sendApprovalCommand(active, command)
            } catch (error: Throwable) {
                command.future.completeExceptionally(error)
                pendingApprovalAcks.remove(command.requestId)
            }
        }
    }

    /** Sends every queued context command; called from the turn stream between event polls. */
    private fun sendPendingContextCommands(active: TextDealer) {
        while (true) {
            val command = contextCommands.poll() ?: return
            try {
                active.send(command.frames)
                command.sent = true
                pendingContextAcks[command.requestId] = command
            } catch (error: Throwable) {
                command.future.completeExceptionally(error)
                pendingContextAcks.remove(command.requestId)
            }
        }
    }

    /** Completes the matching queued decision future from a wire receipt; false for other messages. */
    private fun routeApprovalAck(message: TextServerMessage): Boolean {
        val requestId = when (message) {
            is TextServerMessage.CommandAcknowledged -> message.replyTo
            is TextServerMessage.ApprovalPolicyAccepted -> message.replyTo
            is TextServerMessage.ApprovalInputsAccepted -> message.replyTo
            is TextServerMessage.FileAccessAccepted -> message.replyTo
            is TextServerMessage.ProviderSelected -> message.replyTo
            is TextServerMessage.ProviderCatalogCompleted -> message.replyTo
            is TextServerMessage.ConversationPinned -> message.replyTo
            is TextServerMessage.ConversationPinSnapshot -> message.replyTo
            is TextServerMessage.ConversationSkillsAccepted -> message.replyTo
            is TextServerMessage.SkillCatalogCompleted -> message.replyTo
            else -> return false
        }
        val command = pendingApprovalAcks.remove(requestId) ?: return false
        command.future.complete(
            when (message) {
                is TextServerMessage.ApprovalPolicyAccepted -> ApprovalReceipt.Policy(
                    requestId, message.conversationId, message.policy, message.allowedTools,
                )
                is TextServerMessage.ApprovalInputsAccepted -> ApprovalReceipt.Inputs(
                    requestId, message.toolName, message.inputs,
                )
                is TextServerMessage.FileAccessAccepted -> ApprovalReceipt.FileAccess(
                    requestId, message.conversationId, message.mode, message.revision,
                )
                is TextServerMessage.ProviderSelected -> ApprovalReceipt.ProviderSelection(
                    requestId, message.provider, message.model, message.applied, message.error,
                )
                is TextServerMessage.ProviderCatalogCompleted -> ApprovalReceipt.ProviderCatalog(
                    requestId,
                    message.providers,
                    message.active?.provider,
                    message.active?.model,
                )
                is TextServerMessage.ConversationPinned -> ApprovalReceipt.ConversationPin(
                    requestId, message.conversationId, message.provider, message.model,
                    message.endpoint, message.keySource, message.applied, message.error,
                )
                is TextServerMessage.ConversationPinSnapshot -> ApprovalReceipt.ConversationPinSnapshot(
                    requestId, message.conversationId, message.provider, message.model,
                    message.endpoint, message.keySource,
                )
                is TextServerMessage.ConversationSkillsAccepted -> ApprovalReceipt.ConversationSkills(
                    requestId, message.conversationId, message.skills, message.applied, message.error,
                )
                is TextServerMessage.SkillCatalogCompleted -> ApprovalReceipt.SkillCatalog(
                    requestId, message.skills,
                )
                else -> ApprovalReceipt.Approved(requestId)
            }
        )
        return true
    }

    private fun failPendingApprovalCommands(cause: Exception) {
        pendingApprovalAcks.values.forEach { it.future.completeExceptionally(cause) }
        pendingApprovalAcks.clear()
        while (true) {
            val command = approvalCommands.poll() ?: return
            command.future.completeExceptionally(cause)
        }
        failPendingContextCommands(cause)
    }

    private fun submitContextCommand(
        generation: Long,
        sessionId: String,
        frames: (requestId: String, timestampNs: Long) -> List<ByteArray>,
    ): CompletableFuture<ContextReceipt> {
        val requestId = java.util.UUID.randomUUID().toString().replace("-", "")
        val command = ContextCommand(
            requestId = requestId,
            generation = generation,
            sessionId = sessionId,
            frames = frames(requestId, System.nanoTime()),
            future = CompletableFuture(),
        )
        contextCommands.add(command)
        executor.execute { runContextCommand(command) }
        return command.future
    }

    private fun runContextCommand(command: ContextCommand) {
        if (command.future.isDone()) return
        if (closed) {
            command.future.completeExceptionally(IllegalStateException("text client is closed"))
            return
        }
        val current = session
        if (
            current == null ||
            current.generation != command.generation ||
            current.sessionId != command.sessionId
        ) {
            command.future.completeExceptionally(
                StaleTextSessionException("context command belongs to a stale session"),
            )
            return
        }
        val active = dealer
        if (active == null) {
            command.future.completeExceptionally(StaleTextSessionException("text dealer is unavailable"))
            return
        }
        try {
            if (!command.sent) {
                active.send(command.frames)
                command.sent = true
                pendingContextAcks[command.requestId] = command
            }
        } catch (error: Throwable) {
            command.future.completeExceptionally(error)
            pendingContextAcks.remove(command.requestId)
            return
        }
        if (command.future.isDone()) return
        try {
            while (!command.future.isDone()) {
                val reply = receiveMessage(active, requestBudgetMillis)
                if (!routeContextAck(reply) && !routeApprovalAck(reply)) {
                    if (reply is TextServerMessage.ProtocolError) {
                        throw ZaraWireException(
                            "context command failed: ${reply.code}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                            serverCode = reply.code,
                            retryable = reply.retryable,
                        )
                    }
                    throw ZaraWireException(
                        "unexpected response while awaiting a context receipt",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                    )
                }
            }
        } catch (error: Throwable) {
            command.future.completeExceptionally(error)
            pendingContextAcks.remove(command.requestId)
        }
    }

    /** Completes the matching queued context future from a wire receipt; false for other messages. */
    private fun routeContextAck(message: TextServerMessage): Boolean {
        if (message !is TextServerMessage.ContextUsage) return false
        val command = pendingContextAcks.remove(message.replyTo) ?: return false
        command.future.complete(
            if (message.changed != null) {
                ContextReceipt.Compacted(
                    requestId = message.replyTo,
                    snapshot = message.snapshot,
                    changed = message.changed ?: false,
                    beforeTokens = message.beforeTokens ?: 0L,
                    afterTokens = message.afterTokens ?: 0L,
                )
            } else {
                ContextReceipt.AutoCompact(
                    requestId = message.replyTo,
                    snapshot = message.snapshot,
                )
            }
        )
        return true
    }

    private fun failPendingContextCommands(cause: Exception) {
        pendingContextAcks.values.forEach { it.future.completeExceptionally(cause) }
        pendingContextAcks.clear()
        while (true) {
            val command = contextCommands.poll() ?: return
            command.future.completeExceptionally(cause)
        }
    }

    private fun submitTextInternal(
        generation: Long,
        sessionId: String,
        connected: ConnectedTextSession,
        conversationId: String?,
        text: String,
        regenerateOfTurn: String? = null,
    ): TextTurnResult {
        val current = connected
        val active = dealer ?: throw StaleTextSessionException("text dealer is unavailable")
        val requestId = nextRequestId()
        correlations.register(requestId, generation, sessionId)
        try {
            active.send(
                ZaraTextCodec.encodeTurnSubmit(
                    requestId = requestId,
                    sessionId = sessionId,
                    conversationId = conversationId,
                    text = text,
                    timestampNs = nextTimestamp(),
                    regenerateOfTurn = regenerateOfTurn,
                )
            )
            val first = receiveMessage(active, requestBudgetMillis)
            if (first is TextServerMessage.ProtocolError) {
                verifySession(first.sessionId, sessionId)
                correlations.complete(requestId, generation, sessionId)
                throw ZaraWireException(
                            "turn submit failed: ${first.code}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                            serverCode = first.code,
                            retryable = first.retryable,
                        )
            }
            val accepted = first as? TextServerMessage.TurnAccepted
                ?: throw ZaraWireException(
                    "expected turn.accepted",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                )
            verifySession(accepted.sessionId, sessionId)
            if (accepted.replyTo != requestId) throw ZaraWireException(
                        "turn reply correlation mismatch",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_OUT_OF_ORDER,
                    )
            if (correlations.complete(requestId, generation, sessionId) != CorrelationResult.Accepted) {
                throw ZaraWireException("turn reply was stale or unknown")
            }
            if (conversationId != null && accepted.conversationId != conversationId) {
                throw ZaraWireException("turn conversation correlation mismatch")
            }

            var assistantCompletion: TextTurnResult? = null
            val activityTracker = ai.zara.app.conversations.TurnActivityTracker()
            // The daemon holds the turn open while a tool waits for a decision,
            // so the stream goes quiet; from the first tool.waiting the stream
            // polls in short slices so queued approval commands are sent and
            // their receipts routed while the user decides, bounded by the same
            // turn budget. Turns without approvals keep the exact per-wait
            // full-budget receive semantics.
            var approvalHold = false
            val turnStartNs = System.nanoTime()
            while (true) {
                sendPendingApprovalCommands(active)
                sendPendingContextCommands(active)
                val waitMillis =
                    if (approvalHold) APPROVAL_COMMAND_POLL_MILLIS else negotiatedTurnEventBudgetMillis
                when (val poll = pollTurnEvent(active, waitMillis)) {
                    TurnPoll.Quiet -> {
                        if (!approvalHold) {
                            throw TextRequestTimeoutException("ZARA/1 response timed out")
                        }
                        val elapsedNs = System.nanoTime() - turnStartNs
                        if (elapsedNs >= negotiatedTurnEventBudgetMillis * 1_000_000L) {
                            throw TextRequestTimeoutException("ZARA/1 response timed out")
                        }
                    }
                    TurnPoll.Consumed -> Unit
                    is TurnPoll.Message -> when (val event = poll.message) {
                    is TextServerMessage.Progress -> verifyEvent(
                        event.sessionId,
                        event.turnId,
                        accepted.turnId,
                        event.conversationId,
                        accepted.conversationId,
                    )
                    is TextServerMessage.AssistantDelta -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        activityTracker.observe(TurnActivityEvent.Delta(event.text))
                        notifyTurnStream(activityTracker)
                    }
                    is TextServerMessage.ThoughtDelta -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        activityTracker.observe(TurnActivityEvent.Thought(event.text))
                        notifyTurnStream(activityTracker)
                    }
                    is TextServerMessage.ToolEvent -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        if (event.kind is TextServerMessage.ToolEvent.Kind.WaitingForUser) {
                            approvalHold = true
                        }
                        activityTracker.observe(event.toActivityEvent())
                        notifyTurnStream(activityTracker)
                    }
                    is TextServerMessage.AssistantCompleted -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        val existing = assistantCompletion
                        if (existing == null) {
                            if (activityTracker.flushOpenThought()) {
                                notifyTurnStream(activityTracker)
                            }
                            assistantCompletion = TextTurnResult(
                                conversationId = event.conversationId,
                                turnId = event.turnId,
                                text = event.text,
                                success = event.success,
                                activity = activityTracker.blocks(),
                            )
                        } else {
                            assistantCompletion = existing.copy(
                                text = when {
                                    event.text.isEmpty() -> existing.text
                                    event.text.startsWith(existing.text) -> event.text
                                    else -> existing.text + event.text
                                },
                            )
                        }
                    }
                    is TextServerMessage.TurnCompleted -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        val completion = assistantCompletion
                        if (completion != null && event.success != completion.success) {
                            throw ZaraWireException("turn completion success mismatch")
                        }
                        activityTracker.flushOpenThought()
                        return TextTurnResult(
                            conversationId = completion?.conversationId ?: accepted.conversationId,
                            turnId = accepted.turnId,
                            text = completion?.text ?: "",
                            success = event.success,
                            errorDetails = event.reason?.takeIf { !event.success && it.isNotBlank() }?.let(::truncateToErrorDetailsLimit),
                            activity = activityTracker.blocks(),
                        )
                    }
                    is TextServerMessage.AssistantResponse -> {
                        verifySession(event.sessionId, sessionId)
                        if (event.turnId != null && event.turnId != accepted.turnId) {
                            throw ZaraWireException("assistant response turn is stale")
                        }
                        if (accepted.conversationId != null && event.conversationId != accepted.conversationId) {
                            throw ZaraWireException("assistant response conversation is stale")
                        }
                        val existing = assistantCompletion
                        if (existing == null) {
                            assistantCompletion = TextTurnResult(
                                conversationId = event.conversationId ?: accepted.conversationId,
                                turnId = accepted.turnId,
                                text = event.text,
                                success = !event.truncated,
                                activity = activityTracker.blocks(),
                            )
                        } else if (event.text.isNotEmpty()) {
                            assistantCompletion = existing.copy(text = event.text)
                        }
                    }
                    is TextServerMessage.ProtocolError -> {
                        verifySession(event.sessionId, sessionId)
                        throw ZaraWireException(
                            "turn failed: ${event.code}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                            serverCode = event.code,
                            retryable = event.retryable,
                        )
                    }
                    is TextServerMessage.TurnCancelled -> {
                        verifyEvent(
                            event.sessionId,
                            event.turnId,
                            accepted.turnId,
                            event.conversationId,
                            accepted.conversationId,
                        )
                        activityTracker.cancelInFlight("turn cancelled: ${event.reason}")
                        notifyTurnStream(activityTracker)
                        throw ZaraWireException(
                            "turn cancelled: ${event.reason}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_TURN_CANCELLED,
                        )
                    }
                    is TextServerMessage.RuntimeError -> {
                        verifySession(event.sessionId, sessionId)
                        throw ZaraWireException(
                            "server runtime error: ${event.reason}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_ERROR,
                            retryable = !event.fatal,
                        )
                    }
                    is TextServerMessage.RuntimeStopped -> {
                        verifySession(event.sessionId, sessionId)
                        throw ZaraWireException(
                            "server runtime stopped: ${event.reason}",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                            retryable = true,
                        )
                    }
                    is TextServerMessage.PluginCatalogCompleted,
                    is TextServerMessage.ChatsListCompleted,
                    is TextServerMessage.ChatsReadCompleted,
                    -> throw ZaraWireException(
                        "unexpected response during assistant turn",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                    )
                    is TextServerMessage.CommandAcknowledged,
                    is TextServerMessage.ApprovalPolicyAccepted,
                    is TextServerMessage.ApprovalAlwaysCleared,
                    is TextServerMessage.ApprovalInputsAccepted,
                    is TextServerMessage.FileAccessAccepted,
                    is TextServerMessage.ContextUsage,
                    is TextServerMessage.ProviderSelected,
                    is TextServerMessage.ProviderCatalogCompleted,
                    is TextServerMessage.ConversationPinned,
                    is TextServerMessage.ConversationPinSnapshot,
                    is TextServerMessage.ConversationSkillsAccepted,
                    is TextServerMessage.SkillCatalogCompleted,
                    -> throw ZaraWireException(
                        "unexpected response during assistant turn",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                    )
                    is TextServerMessage.HelloOk, is TextServerMessage.TurnAccepted ->
                        throw ZaraWireException(
                            "unexpected response during assistant turn",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                        )
                    }
                }
            }
            error("unreachable")
        } finally {
            correlations.complete(requestId, generation, sessionId)
        }
    }

    /** Keeps daemon reasons inside the persisted error-details byte bound (ConversationStore contract). */
    private fun truncateToErrorDetailsLimit(reason: String): String {
        val bytes = reason.toByteArray(Charsets.UTF_8)
        if (bytes.size <= ChatErrorDetails.MAX_BYTES) return reason
        var limit = ChatErrorDetails.MAX_BYTES
        while (limit > 0 && (bytes[limit].toInt() and 0xC0) == 0x80) limit -= 1
        return String(bytes, 0, limit, Charsets.UTF_8)
    }

    private fun notifyTurnStream(tracker: ai.zara.app.conversations.TurnActivityTracker) {
        val listener = turnStreamListener ?: return
        listener(tracker.streamingText(), tracker.blocks())
    }

    private fun TextServerMessage.ToolEvent.toActivityEvent(): TurnActivityEvent = when (val detail = kind) {
        is TextServerMessage.ToolEvent.Kind.Queued -> TurnActivityEvent.ToolQueued(toolRunId, toolName)
        is TextServerMessage.ToolEvent.Kind.Started ->
            TurnActivityEvent.ToolStarted(toolRunId, toolName, detail.inputs)
        is TextServerMessage.ToolEvent.Kind.WaitingForUser ->
            TurnActivityEvent.ToolWaiting(toolRunId, toolName, detail.prompt)
        is TextServerMessage.ToolEvent.Kind.Completed ->
            TurnActivityEvent.ToolCompleted(toolRunId, toolName, detail.success, detail.result, detail.diff)
        is TextServerMessage.ToolEvent.Kind.Failed ->
            TurnActivityEvent.ToolFailed(toolRunId, toolName, detail.reason)
        is TextServerMessage.ToolEvent.Kind.Cancelled ->
            TurnActivityEvent.ToolCancelled(toolRunId, toolName, detail.reason)
    }

    override fun startVoice(context: VoiceCaptureContext): CompletableFuture<Unit> =
        voiceCommand(context, expectedType = "audio.input.started", expectedSequence = null) { requestId, timestamp ->
            ZaraVoiceCodec.encodeStart(
                requestId = requestId,
                sessionId = context.sessionId,
                conversationId = context.conversationId,
                streamId = context.streamId,
                timestampNs = timestamp,
            )
        }

    override fun sendVoiceChunk(
        context: VoiceCaptureContext,
        sequence: Long,
        pcm: ByteArray,
    ): CompletableFuture<Unit> =
        voiceCommand(context, expectedType = "audio.input.accepted", expectedSequence = sequence) { requestId, timestamp ->
            ZaraVoiceCodec.encodeChunk(
                requestId = requestId,
                sessionId = context.sessionId,
                conversationId = context.conversationId,
                streamId = context.streamId,
                sequence = sequence,
                timestampNs = timestamp,
                pcm = pcm,
            )
        }

    override fun commitVoice(context: VoiceCaptureContext): CompletableFuture<Unit> =
        voiceCommand(
            context,
            expectedType = "audio.input.committed",
            expectedSequence = null,
            startPumpAfterReply = true,
        ) { requestId, timestamp ->
            ZaraVoiceCodec.encodeCommit(
                requestId = requestId,
                sessionId = context.sessionId,
                conversationId = context.conversationId,
                streamId = context.streamId,
                timestampNs = timestamp,
            )
        }

    override fun cancelVoice(context: VoiceCaptureContext): CompletableFuture<Unit> =
        voiceCommand(context, expectedType = "audio.input.cancelled", expectedSequence = null) { requestId, timestamp ->
            ZaraVoiceCodec.encodeCancel(
                requestId = requestId,
                sessionId = context.sessionId,
                conversationId = context.conversationId,
                streamId = context.streamId,
                timestampNs = timestamp,
            )
        }

    override fun disconnect(): CompletableFuture<Unit> = submit {
        voicePumpActive = false
        session = null
        correlations.clear()
        terminalDeviceActions.clear()
        selectedAudioOutputFormat = null
        failPendingApprovalCommands(StaleTextSessionException("approval command belongs to a stale session"))
        dealer?.close()
        dealer = null
    }

    override fun close() {
        if (closed) return
        try {
            disconnect().get()
        } finally {
            closed = true
            executor.shutdownNow()
        }
    }

    private fun voiceCommand(
        context: VoiceCaptureContext,
        expectedType: String,
        expectedSequence: Long?,
        startPumpAfterReply: Boolean = false,
        frames: (requestId: String, timestampNs: Long) -> List<ByteArray>,
    ): CompletableFuture<Unit> = submit {
        val current = session ?: throw StaleTextSessionException("voice client is not connected")
        if (current.sessionId != context.sessionId) {
            throw StaleTextSessionException("voice request belongs to a stale session")
        }
        try {
            voiceCommandInternal(context, current, expectedType, expectedSequence, startPumpAfterReply, frames)
        } catch (error: Throwable) {
            reportConnectionFailureIfCurrent(error, current, ai.zara.app.telemetry.ZaraOperation.VOICE_TURN)
            throw error
        }
    }

    private fun voiceCommandInternal(
        context: VoiceCaptureContext,
        connected: ConnectedTextSession,
        expectedType: String,
        expectedSequence: Long?,
        startPumpAfterReply: Boolean,
        frames: (requestId: String, timestampNs: Long) -> List<ByteArray>,
    ) {
        val current = connected
        val active = dealer ?: throw StaleTextSessionException("voice dealer is unavailable")
        val requestId = nextRequestId()
        active.send(frames(requestId, nextTimestamp()))
        when (val reply = receiveVoiceReply(active)) {
            is VoiceServerReply.ProtocolError -> {
                if (reply.replyTo != null && reply.replyTo != requestId) {
                    throw ZaraWireException(
                        "voice error reply correlation mismatch",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_OUT_OF_ORDER,
                    )
                }
                if (reply.sessionId != null && reply.sessionId != current.sessionId) {
                    throw ZaraWireException(
                        "voice error session is stale",
                        code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_STALE_GENERATION,
                    )
                }
                throw ZaraWireException(
                    "voice command failed: ${reply.code}",
                    code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                    serverCode = reply.code,
                    retryable = reply.retryable,
                )
            }
            is VoiceServerReply.Acknowledged -> {
                if (reply.type != expectedType) throw ZaraWireException("unexpected voice acknowledgement type")
                if (reply.replyTo != requestId) throw ZaraWireException("voice reply correlation mismatch")
                if (reply.sessionId != current.sessionId) throw ZaraWireException("voice acknowledgement session is stale")
                if (reply.streamId != context.streamId) throw ZaraWireException("voice acknowledgement stream is stale")
                if (reply.sequence != expectedSequence) throw ZaraWireException("voice acknowledgement sequence mismatch")
                if (
                    context.conversationId != null &&
                    reply.conversationId != null &&
                    reply.conversationId != context.conversationId
                ) {
                    throw ZaraWireException("voice acknowledgement conversation is stale")
                }
            }
        }
        if (startPumpAfterReply) startVoicePump()
    }

    private fun receiveVoiceReply(active: TextDealer): VoiceServerReply {
        var interleavedEvents = 0
        while (true) {
            val frames = active.receive(requestBudgetMillis)
                ?: throw TextRequestTimeoutException("ZARA/1 voice acknowledgement timed out")
            if (handleDeviceServerMessage(active, frames)) continue
            val inbound = decodeVoiceInbound(frames)
            if (inbound == null) continue
            when (inbound) {
                is VoiceInboundMessage.Stream -> {
                    if (interleavedEvents >= MAX_INTERLEAVED_VOICE_EVENTS) {
                        throw ZaraWireException(
                            "voice acknowledgement displaced by too many stream events",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_OUT_OF_ORDER,
                        )
                    }
                    dispatchVoiceStream(inbound.event)
                    interleavedEvents += 1
                }
                is VoiceInboundMessage.Reply -> return inbound.reply
            }
        }
    }

    private fun decodeVoiceInbound(frames: List<ByteArray>): VoiceInboundMessage? {
        val voiceError: ZaraWireException
        try {
            return ZaraVoiceInboundCodec.decode(frames)
        } catch (error: ZaraWireException) {
            voiceError = error
        }
        val textMessage = try {
            ZaraTextCodec.decode(frames)
        } catch (_: ZaraWireException) {
            throw voiceError
        }
        when (textMessage) {
            is TextServerMessage.ProtocolError -> throw ZaraWireException(
                "voice stream failed: ${textMessage.code}",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_SERVER_ERROR,
                serverCode = textMessage.code,
                retryable = textMessage.retryable,
            )
            is TextServerMessage.TurnCancelled -> throw ZaraWireException(
                "voice turn cancelled: ${textMessage.reason}",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_TURN_CANCELLED,
            )
            is TextServerMessage.RuntimeError -> throw ZaraWireException(
                "server runtime error during voice stream: ${textMessage.reason}",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_ERROR,
                retryable = !textMessage.fatal,
            )
            is TextServerMessage.RuntimeStopped -> throw ZaraWireException(
                "server runtime stopped during voice stream: ${textMessage.reason}",
                code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_RUNTIME_STOPPED,
                retryable = true,
            )
            is TextServerMessage.HelloOk,
            is TextServerMessage.TurnAccepted,
            is TextServerMessage.Progress,
            is TextServerMessage.AssistantDelta,
            is TextServerMessage.ThoughtDelta,
            is TextServerMessage.AssistantCompleted,
            is TextServerMessage.TurnCompleted,
            is TextServerMessage.AssistantResponse,
            is TextServerMessage.ToolEvent,
            is TextServerMessage.PluginCatalogCompleted,
            is TextServerMessage.ChatsListCompleted,
            is TextServerMessage.ChatsReadCompleted,
            is TextServerMessage.CommandAcknowledged,
            is TextServerMessage.ApprovalPolicyAccepted,
            is TextServerMessage.ApprovalInputsAccepted,
            is TextServerMessage.ApprovalAlwaysCleared,
            is TextServerMessage.FileAccessAccepted,
            is TextServerMessage.ContextUsage,
            is TextServerMessage.ProviderSelected,
            is TextServerMessage.ProviderCatalogCompleted,
            is TextServerMessage.ConversationPinned,
            is TextServerMessage.ConversationPinSnapshot,
            is TextServerMessage.ConversationSkillsAccepted,
            is TextServerMessage.SkillCatalogCompleted,
            -> return null
        }
    }

    private fun startVoicePump() {
        if (voicePumpActive || closed || session == null || dealer == null) return
        voicePumpActive = true
        executor.execute(::pollVoiceEvents)
    }

    private fun pollVoiceEvents() {
        if (!voicePumpActive || closed || session == null) return
        val active = dealer ?: return
        try {
            val frames = active.receive(25)
            if (frames == null) {
                Thread.sleep(10)
            } else if (!handleDeviceServerMessage(active, frames)) {
                when (val inbound = decodeVoiceInbound(frames)) {
                    null -> Unit
                    is VoiceInboundMessage.Stream -> dispatchVoiceStream(inbound.event)
                    is VoiceInboundMessage.Reply ->
                        throw ZaraWireException(
                            "unsolicited voice acknowledgement",
                            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_UNEXPECTED_MESSAGE,
                        )
                }
            }
        } catch (error: InterruptedException) {
            Thread.currentThread().interrupt()
            voicePumpActive = false
            return
        } catch (error: Throwable) {
            voicePumpActive = false
            reportConnectionFailureIfCurrent(error, session, ai.zara.app.telemetry.ZaraOperation.STREAM)
            voiceStreamFailureObserver?.invoke(error)
            return
        }
        if (voicePumpActive && !closed && session != null && dealer != null) {
            executor.execute(::pollVoiceEvents)
        }
    }

    private fun dispatchVoiceStream(event: VoiceStreamEvent) {
        val current = session ?: throw StaleTextSessionException("voice client is not connected")
        if (event.sessionId != current.sessionId) {
            staleFrameObserver?.invoke(event.javaClass.simpleName, current.generation)
            return
        }
        val negotiated = selectedAudioOutputFormat
        if (event is VoiceStreamEvent.AudioStarted && negotiated != null) {
            if (event.sampleRate != negotiated.sampleRate || event.channels != negotiated.channels) {
                throw ZaraWireException("audio output start does not match negotiated format")
            }
        }
        voiceStreamObserver?.invoke(event)
    }

    private fun replaceDealer(profile: ServerProfile) {
        voicePumpActive = false
        selectedAudioOutputFormat = null
        dealer?.close()
        dealer = null
        val created = dealerFactory.create(profile.endpoint)
        dealer = created
    }

    private fun reportConnectionFailureIfCurrent(
        error: Throwable,
        failingSession: ConnectedTextSession?,
        operation: ai.zara.app.telemetry.ZaraOperation,
    ) {
        val current = failingSession ?: return
        if (closed) return
        val liveSession = session ?: return
        if (liveSession.generation != current.generation || liveSession.sessionId != current.sessionId) return
        val failure = ai.zara.app.telemetry.ZaraFailures.classify(
            error,
            operation,
            connectionGeneration = current.generation,
        )
        if (!ai.zara.app.telemetry.ZaraFailures.isSessionDesyncing(failure.code, failure.retryable)) return
        connectionFailureObserver?.invoke(failure)
    }

    private fun receiveMessage(active: TextDealer, timeoutMillis: Int): TextServerMessage {
        while (true) {
            val frames = active.receive(timeoutMillis)
                ?: throw TextRequestTimeoutException("ZARA/1 response timed out")
            try {
                val voiceEvent = ai.zara.app.voice.ZaraVoiceStreamCodec.decode(frames)
                dispatchVoiceStream(voiceEvent)
                continue
            } catch (_: ZaraWireException) {
                if (handleDeviceServerMessage(active, frames)) continue
                val message = ZaraTextCodec.decode(frames)
                if (routeApprovalAck(message)) continue
                return message
            }
        }
    }

    /**
     * One turn-stream wait: voice frames, device actions, and queued approval
     * receipts are consumed; a decoded turn message is returned. `Quiet` means
     * the wait elapsed with no frame at all; `Consumed` means frames were
     * handled inside this poll and the caller must keep waiting.
     */
    private sealed interface TurnPoll {
        data object Quiet : TurnPoll
        data object Consumed : TurnPoll
        data class Message(val message: TextServerMessage) : TurnPoll
    }

    private fun pollTurnEvent(active: TextDealer, timeoutMillis: Int): TurnPoll {
        val frames = active.receive(timeoutMillis) ?: return TurnPoll.Quiet
        try {
            val voiceEvent = ai.zara.app.voice.ZaraVoiceStreamCodec.decode(frames)
            dispatchVoiceStream(voiceEvent)
            return TurnPoll.Consumed
        } catch (_: ZaraWireException) {
            if (handleDeviceServerMessage(active, frames)) return TurnPoll.Consumed
            val message = ZaraTextCodec.decode(frames)
            if (routeApprovalAck(message)) return TurnPoll.Consumed
            if (routeContextAck(message)) return TurnPoll.Consumed
            return TurnPoll.Message(message)
        }
    }

    private fun handleDeviceServerMessage(
        active: TextDealer,
        frames: List<ByteArray>,
    ): Boolean {
        val message = try {
            ZaraDeviceActionCodec.decodeServerMessage(frames)
        } catch (_: ZaraWireException) {
            return false
        }
        val current = session ?: throw StaleTextSessionException("device action arrived without a live session")
        if (message.sessionId != current.sessionId) {
            throw StaleTextSessionException("device action belongs to a stale session")
        }
        val handler = deviceActionHandler
            ?: throw ZaraWireException("server sent a device action without an advertised handler")
        when (message) {
            is DeviceServerMessage.Request -> {
                if (message.capability !in deviceCapabilities()) {
                    throw ZaraWireException("server requested an unadvertised device capability")
                }
                if (message.deadlineNs <= epochNanoseconds()) {
                    throw ZaraWireException("device action deadline expired before acceptance")
                }
                if (message.actionId in terminalDeviceActions) {
                    throw ZaraWireException("duplicate terminal device action")
                }
                active.send(
                    ZaraDeviceActionCodec.encodeAccepted(
                        requestId = nextRequestId(),
                        sessionId = current.sessionId,
                        actionId = message.actionId,
                        timestampNs = nextTimestamp(),
                    )
                )
                val result = try {
                    handler.execute(message)
                } catch (_: SecurityException) {
                    DeviceActionResult.Error(DeviceActionErrorCode.PermissionDenied)
                } catch (_: Throwable) {
                    DeviceActionResult.Error(DeviceActionErrorCode.Failed)
                }
                when (result) {
                    DeviceActionResult.Completed -> active.send(
                        ZaraDeviceActionCodec.encodeCompleted(
                            requestId = nextRequestId(),
                            sessionId = current.sessionId,
                            actionId = message.actionId,
                            timestampNs = nextTimestamp(),
                        )
                    )
                    is DeviceActionResult.Error -> active.send(
                        ZaraDeviceActionCodec.encodeError(
                            requestId = nextRequestId(),
                            sessionId = current.sessionId,
                            actionId = message.actionId,
                            code = result.code,
                            message = result.message,
                            timestampNs = nextTimestamp(),
                        )
                    )
                }
                rememberTerminalDeviceAction(message.actionId)
            }
            is DeviceServerMessage.Cancel -> {
                handler.cancel(message)
                rememberTerminalDeviceAction(message.actionId)
            }
        }
        return true
    }

    private fun rememberTerminalDeviceAction(actionId: String) {
        terminalDeviceActions += actionId
        while (terminalDeviceActions.size > MAX_TERMINAL_DEVICE_ACTIONS) {
            val oldest = terminalDeviceActions.firstOrNull() ?: return
            terminalDeviceActions.remove(oldest)
        }
    }

    private fun verifySession(actual: String?, expected: String) {
        if (actual != expected) throw ZaraWireException(
            "message session is stale",
            code = ai.zara.app.telemetry.ZaraFailureCodes.PROTOCOL_STALE_GENERATION,
        )
    }

    private fun verifyEvent(
        actualSession: String,
        actualTurn: String,
        expectedTurn: String,
        actualConversation: String?,
        expectedConversation: String?,
    ) {
        verifySession(actualSession, requireNotNull(session).sessionId)
        if (actualTurn != expectedTurn) throw ZaraWireException("assistant event turn is stale")
        if (expectedConversation != null && actualConversation != expectedConversation) {
            throw ZaraWireException("assistant event conversation is stale")
        }
    }

    private fun nextRequestId(): String {
        if (!requestIds.hasNext()) throw IllegalStateException("request id source exhausted")
        return requestIds.next()
    }

    private fun nextTimestamp(): Long {
        if (!timestamps.hasNext()) throw IllegalStateException("timestamp source exhausted")
        return timestamps.next()
    }

    private fun <T> submit(block: () -> T): CompletableFuture<T> {
        if (closed) return CompletableFuture.failedFuture(IllegalStateException("text client is closed"))
        val future = CompletableFuture<T>()
        executor.execute {
            try {
                future.complete(block())
            } catch (error: Throwable) {
                future.completeExceptionally(error)
            }
        }
        return future
    }
}

/** One queued approval/file-access authority command awaiting its wire receipt. */
private class ApprovalCommand(
    val requestId: String,
    val generation: Long,
    val sessionId: String,
    val frames: List<ByteArray>,
    val future: CompletableFuture<ApprovalReceipt>,
) {
    @Volatile
    var sent: Boolean = false
}

private class ContextCommand(
    val requestId: String,
    val generation: Long,
    val sessionId: String,
    val frames: List<ByteArray>,
    val future: CompletableFuture<ContextReceipt>,
) {
    @Volatile
    var sent: Boolean = false
}
