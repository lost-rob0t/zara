package ai.zara.app

import android.net.Uri

import ai.zara.app.model.CloudModelHistory

import ai.zara.app.assistant.AndroidAssistantRolePlatform
import ai.zara.app.assistant.AssistantRoleController
import ai.zara.app.assistant.AssistantRoleVoiceGuard
import ai.zara.app.assistant.AssistantVoiceOwnership
import ai.zara.app.auth.AndroidEnrollmentRepository
import ai.zara.app.auth.EnrollmentRepository
import ai.zara.app.auth.EnrollmentState
import ai.zara.app.auth.JeroMqCurveKeyCodec
import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.chatimport.ChatImportArchiveRef
import ai.zara.app.chatimport.ChatImportArchiveSource
import ai.zara.app.chatimport.ChatImportChunking
import ai.zara.app.chatimport.ChatImportError
import ai.zara.app.chatimport.ChatImportFlowState
import ai.zara.app.chatimport.ChatImportIntent
import ai.zara.app.chatimport.ChatImportPayloads
import ai.zara.app.chatimport.ChatImportReport
import ai.zara.app.chatimport.ChatImportRunJournal
import ai.zara.app.chatimport.ChatImportStage
import ai.zara.app.chatimport.ChatImportTransport
import ai.zara.app.chatimport.ChatImportUploader
import ai.zara.app.chatimport.reduceChatImport
import ai.zara.app.runtime.ImportReply
import ai.zara.app.device.AndroidAppLauncher
import ai.zara.app.device.AndroidUriLauncher
import ai.zara.app.device.DeviceCapabilityRegistry
import ai.zara.app.device.OpenAppAdapter
import ai.zara.app.device.OpenUriAdapter
import ai.zara.app.device.RegistryDeviceActionHandler
import ai.zara.app.diagnostics.DiagnosticsSnapshot
import ai.zara.app.diagnostics.DiagnosticsV2
import ai.zara.app.diagnostics.ChatErrorDetails
import ai.zara.app.diagnostics.LocalRuntimeDiagnostics
import ai.zara.app.localai.LocalAiServiceClient
import ai.zara.app.localai.LocalAiState
import ai.zara.app.localai.LocalGenerationRequest
import ai.zara.app.localai.LocalModelMetadata
import ai.zara.app.localai.LocalModelSpec
import ai.zara.app.localai.LocalTtsState
import ai.zara.app.model.AndroidCloudModelStorage
import ai.zara.app.model.CloudModelConfig
import ai.zara.app.model.CloudModelState
import ai.zara.app.runtime.AndroidTextSessionController
import ai.zara.app.runtime.ApprovalReceipt
import ai.zara.app.runtime.AssistantRole
import ai.zara.app.runtime.AudioOutputFormat
import ai.zara.app.runtime.ClientStateStore
import ai.zara.app.runtime.ConnectedTextSession
import ai.zara.app.runtime.ContextReceipt
import ai.zara.app.runtime.RemoteBudgetSettings
import ai.zara.app.runtime.EnrollmentReadiness
import ai.zara.app.runtime.JeroMqTextDealerFactory
import ai.zara.app.runtime.LocalQueryResult
import ai.zara.app.runtime.LocalServerPhase
import ai.zara.app.runtime.LocalServerState
import ai.zara.app.runtime.LocalZaraServer
import ai.zara.app.runtime.RestorableClientState
import ai.zara.app.runtime.RuntimeEvent
import ai.zara.app.runtime.RuntimeState
import ai.zara.app.runtime.RuntimeMode
import ai.zara.app.runtime.ServerConnection
import ai.zara.app.runtime.ServerProfile
import ai.zara.app.runtime.TextTurnResult
import ai.zara.app.runtime.ZaraTextClientActor
import ai.zara.app.runtime.ZaraWireException
import ai.zara.app.runtime.reduce
import ai.zara.app.runtime.toRuntimeReadiness
import ai.zara.app.telemetry.ClientEventJournal
import ai.zara.app.telemetry.ClientEventNames
import ai.zara.app.telemetry.ClientEventOutcome
import ai.zara.app.telemetry.RemoteUnavailableException
import ai.zara.app.telemetry.SessionTelemetry
import ai.zara.app.telemetry.VoiceStage
import ai.zara.app.telemetry.VoiceStageProgress
import ai.zara.app.telemetry.ZaraFailure
import ai.zara.app.telemetry.ZaraFailureCodes
import ai.zara.app.telemetry.ZaraFailures
import ai.zara.app.telemetry.ZaraOperation
import ai.zara.app.telemetry.ZaraSubsystem
import ai.zara.app.prolog.AndroidPortableSemanticAssetSource
import ai.zara.app.prolog.NativeTreallaBridge
import ai.zara.app.prolog.PortableSemanticAssetStager
import ai.zara.app.prolog.PrologDocument
import ai.zara.app.prolog.LocalPrologCommand
import ai.zara.app.prolog.LocalNaturalLanguageExpertRouter
import ai.zara.app.prolog.PrologExampleCatalog
import ai.zara.app.prolog.PrologSource
import ai.zara.app.prolog.PrologSourceAnalyzer
import ai.zara.app.prolog.PrologWorkspace
import ai.zara.app.prolog.PrologWorkspaceCatalog
import ai.zara.app.voice.AndroidAudioFocusPlatform
import ai.zara.app.voice.AndroidAudioRoutePlatform
import ai.zara.app.voice.AndroidPcmOutput
import ai.zara.app.voice.AndroidPcmRecorder
import ai.zara.app.voice.AudioFocusController
import ai.zara.app.voice.AudioRouteController
import ai.zara.app.voice.AudioRouteSnapshot
import ai.zara.app.voice.AuthenticatedVoiceIngress
import ai.zara.app.voice.ManualVoiceCapture
import ai.zara.app.voice.ManualVoiceSessionCoordinator
import ai.zara.app.voice.ManualVoiceState
import ai.zara.app.voice.PushToTalkController
import ai.zara.app.voice.VoiceDiagnosticFailure
import ai.zara.app.voice.VoicePlaybackController
import ai.zara.app.voice.VoiceStreamEvent
import ai.zara.app.voice.VoiceStreamSinkActor
import ai.zara.app.voice.VoiceStreamState
import android.content.Context
import android.content.Intent
import java.io.File
import java.io.InputStream
import java.util.UUID
import java.util.concurrent.CompletableFuture
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors

class AndroidAppSession(context: Context) : AutoCloseable {
    private val appContext: Context = context.applicationContext
    private val enrollment: EnrollmentRepository = AndroidEnrollmentRepository.create(context)
    private val stateStore = ClientStateStore(File(context.noBackupFilesDir, "zara/client-state.bin"))
    private val actor: ZaraTextClientActor
    private val controller: AndroidTextSessionController
    private val assistantRolePlatform: AndroidAssistantRolePlatform
    private val assistantRoleController: AssistantRoleController
    private val assistantVoiceGuard: AssistantRoleVoiceGuard
    private val voice: ManualVoiceSessionCoordinator
    private val voiceStreamSink: VoiceStreamSinkActor
    private val audioRouteController: AudioRouteController
    private val prologWorkspace = PrologWorkspace(File(context.filesDir, "prolog-workspace"))
    private val diagnostics = LocalRuntimeDiagnostics(
        File(context.noBackupFilesDir, "zara/diagnostics/local-runtime.log"),
    )
    private val localServer: LocalZaraServer
    private val localAi = LocalAiServiceClient(context)
    private val cloudAi = AndroidCloudModelStorage.coordinator(
        File(context.noBackupFilesDir, "zara/cloud-model"),
    )
    @Volatile private var latestVoiceStreamState: VoiceStreamState? = null
    @Volatile private var latestVoiceStreamFailure: String? = null
    @Volatile private var latestAudioRoute: AudioRouteSnapshot? = null
    @Volatile private var voiceStreamObserver: ((VoiceStreamState?, String?) -> Unit)? = null
    @Volatile private var runtimeStateObserver: ((RuntimeState) -> Unit)? = null
    @Volatile private var playbackRuntimeSessionId: String? = null
    @Volatile private var runtimeMode: RuntimeMode = ai.zara.app.ui.RuntimeModePreferenceStore(
        File(context.filesDir, "runtime-mode.bin"),
    ).load()
    private val telemetry = SessionTelemetry()
    @Volatile private var lastObservedRuntimeState: RuntimeState? = null
    private val voiceExecutor: ExecutorService = Executors.newSingleThreadExecutor { runnable ->
        Thread(runnable, "zara-android-voice-control").apply { isDaemon = true }
    }

    init {
        diagnostics.record(
            "session.init",
            mapOf(
                "version" to BuildConfig.VERSION_NAME,
                "version_code" to BuildConfig.VERSION_CODE,
                "source_sha" to BuildConfig.SOURCE_SHA,
            ),
        )
        prologWorkspace.seedExamples(PrologExampleCatalog.examples)
        diagnostics.record(
            "prolog_workspace.seeded",
            mapOf("sources" to prologWorkspace.listSources().joinToString(",") { it.name }),
        )
        val stagedSemanticAssets = PortableSemanticAssetStager(
            File(context.noBackupFilesDir, "zara/prolog-runtime"),
        ).stageAll(AndroidPortableSemanticAssetSource(context.assets))
        diagnostics.record(
            "semantic_assets.staged",
            mapOf("core" to stagedSemanticAssets.coreFile.name),
        )
        localServer = LocalZaraServer(
            bridge = NativeTreallaBridge(),
            corePath = stagedSemanticAssets.coreFile.absolutePath,
            workspace = prologWorkspace,
            diagnostics = diagnostics::record,
        )
        localServer.start().whenComplete { state, error ->
            if (error != null) {
                diagnostics.record("local_server.start.failed", emptyMap(), error)
            } else if (state != null) {
                diagnostics.record(
                    "local_server.start.complete",
                    mapOf(
                        "phase" to state.phase.name.lowercase(),
                        "generation" to state.generation,
                        "failure" to (state.failure ?: "none"),
                    ),
                )
            }
        }
        val restored = stateStore.load()
        var initial = restored?.let(RuntimeState::fromRestored) ?: RuntimeState.initial()
        initial = reduce(
            initial,
            RuntimeEvent.EnrollmentObserved(enrollment.state().toRuntimeReadiness()),
        )
        val deviceActionHandler = RegistryDeviceActionHandler(
            DeviceCapabilityRegistry(
                listOf(
                    OpenUriAdapter(AndroidUriLauncher(context)),
                    OpenAppAdapter(AndroidAppLauncher(context)),
                )
            )
        )
        actor = ZaraTextClientActor(
            dealerFactory = JeroMqTextDealerFactory(enrollment),
            audioOutputFormats = listOf(AudioOutputFormat.pcmS16leMono(24_000)),
            deviceCapabilities = deviceActionHandler::availableCapabilities,
            deviceActionHandler = deviceActionHandler,
        )
        val storedBudgets = RemoteBudgetSettings.fromWorkspace(prologWorkspace) ?: RemoteBudgetSettings.DEFAULTS
        actor.updateBudgets(storedBudgets.requestTimeoutMillis, storedBudgets.turnWaitMillis)
        diagnostics.record(
            "remote_budgets.applied",
            mapOf(
                "request_timeout_ms" to storedBudgets.requestTimeoutMillis,
                "turn_wait_ms" to storedBudgets.turnWaitMillis,
            ),
        )
        controller = AndroidTextSessionController(initial, actor)
        controller.setConnectionLossListener { code, reason ->
            telemetry.onConnectionLost(code, reason)
        }
        actor.setConnectionFailureObserver(::onClientConnectionFailure)
        actor.setStaleFrameObserver { messageType, generation ->
            telemetry.journal().recordProtocolMessage(
                direction = ClientEventJournal.Direction.RX,
                messageType = messageType,
                messageSequence = null,
                messageBytes = 0,
                connectionGeneration = generation,
            )
            telemetry.journal().record(
                ClientEventNames.PROTOCOL_MESSAGE_REJECTED,
                subsystem = ZaraSubsystem.PROTOCOL,
                operation = ZaraOperation.STREAM,
                connectionGeneration = generation,
                outcome = ClientEventOutcome.FAILURE,
                code = ZaraFailureCodes.PROTOCOL_STALE_GENERATION,
            )
        }
        voice = ManualVoiceSessionCoordinator(
            PushToTalkController(
                capture = ManualVoiceCapture(AuthenticatedVoiceIngress(actor)),
                recorder = AndroidPcmRecorder(),
                onRecorderFailure = ::reportVoiceStreamFailure,
            )
        )
        assistantVoiceGuard = AssistantRoleVoiceGuard(::cancelAssistantCaptureForRoleLoss)
        assistantRolePlatform = AndroidAssistantRolePlatform(context.applicationContext)
        assistantRoleController = AssistantRoleController(
            platform = assistantRolePlatform,
            outcomeObserver = { roleOutcome ->
                controller.observeAssistantRole(roleOutcome)
                val role = state().assistantRole
                assistantVoiceGuard.onRoleChanged(role)
            },
        )
        voiceStreamSink = VoiceStreamSinkActor(
            playbackFactory = { sessionId ->
                val audioFocus = AudioFocusController(
                    platform = AndroidAudioFocusPlatform(context.applicationContext),
                    onLoss = { interruptVoicePlayback() },
                )
                VoicePlaybackController(
                    output = AndroidPcmOutput(),
                    sessionId = sessionId,
                    audioFocus = audioFocus,
                )
            },
            stateObserver = { streamState ->
                latestVoiceStreamState = streamState
                latestVoiceStreamFailure = null
                voiceStreamObserver?.invoke(streamState, null)
            },
            failureObserver = { error -> reportVoiceStreamFailure(error) },
        )
        audioRouteController = AudioRouteController(
            platform = AndroidAudioRoutePlatform(context.applicationContext),
            onChanged = { route -> latestAudioRoute = route },
            onRouteInterrupted = { _, _ -> interruptVoicePlayback() },
        )
        try {
            audioRouteController.start()
        } catch (error: Throwable) {
            reportVoiceStreamFailure(error)
        }
        actor.setVoiceStreamObserver { event ->
            onVoiceStreamEvent(event)
            voiceStreamSink.accept(event)
        }
        actor.setVoiceStreamFailureObserver(::reportVoiceStreamFailure)
        controller.setStateObserver(::observeRuntimeState)
        restoreRemoteSession(restored?.profile)
    }

    private fun restoreRemoteSession(profile: ServerProfile?) {
        if (runtimeMode == RuntimeMode.Local || runtimeMode == RuntimeMode.Symbolic) return
        if (profile == null) return
        if (state().enrollment != EnrollmentReadiness.Ready) return
        telemetry.journal().record(
            ClientEventNames.SESSION_RESTORE_BEGIN,
            subsystem = ZaraSubsystem.TRANSPORT,
            operation = ZaraOperation.RESTORE,
        )
        try {
            controller.connect(profile).whenComplete { _, error ->
                if (error != null) {
                    telemetry.journal().record(
                        ClientEventNames.SESSION_RESTORE_FAILED,
                        subsystem = ZaraSubsystem.TRANSPORT,
                        operation = ZaraOperation.RESTORE,
                        outcome = ClientEventOutcome.FAILURE,
                        code = ZaraFailures.classify(error, ZaraOperation.RESTORE).code,
                        message = ZaraFailures.classify(error, ZaraOperation.RESTORE).message,
                    )
                } else {
                    telemetry.journal().record(
                        ClientEventNames.SESSION_RESTORE_COMPLETE,
                        subsystem = ZaraSubsystem.TRANSPORT,
                        operation = ZaraOperation.RESTORE,
                        outcome = ClientEventOutcome.SUCCESS,
                    )
                }
            }
        } catch (error: Throwable) {
            telemetry.journal().record(
                ClientEventNames.SESSION_RESTORE_FAILED,
                subsystem = ZaraSubsystem.TRANSPORT,
                operation = ZaraOperation.RESTORE,
                outcome = ClientEventOutcome.FAILURE,
                code = ZaraFailures.classify(error, ZaraOperation.RESTORE).code,
            )
        }
    }

    private fun onClientConnectionFailure(failure: ZaraFailure) {
        controller.clientReportedFailure(failure)
        val eventName = if (failure.operation == ZaraOperation.VOICE_TURN || failure.subsystem == ZaraSubsystem.VOICE) {
            ClientEventNames.VOICE_TURN_FAILED
        } else {
            ClientEventNames.PROTOCOL_FAILED
        }
        telemetry.onClientFailure(failure, eventName)
        if (failure.subsystem == ZaraSubsystem.VOICE) {
            latestVoiceStreamFailure = VoiceDiagnosticFailure.summarize(
                ZaraWireException(failure.message, null, failure.code, failure.serverCode, failure.retryable),
            )
            voiceStreamObserver?.invoke(latestVoiceStreamState, latestVoiceStreamFailure)
        }
    }

    private fun onVoiceStreamEvent(event: VoiceStreamEvent) {
        when (event) {
            is VoiceStreamEvent.Transcript -> if (event.final) {
                telemetry.voiceStage(VoiceStage.STT, VoiceStageProgress.COMPLETE)
            }
            is VoiceStreamEvent.AudioStarted -> telemetry.voiceStage(VoiceStage.TTS, VoiceStageProgress.RUNNING)
            is VoiceStreamEvent.AudioDone -> {
                telemetry.voiceStage(VoiceStage.TTS, VoiceStageProgress.COMPLETE)
                telemetry.voiceStage(VoiceStage.PLAYBACK, VoiceStageProgress.COMPLETE)
                telemetry.noteSuccess("voice.playback.complete")
            }
            is VoiceStreamEvent.AudioChunk, is VoiceStreamEvent.SpeechStarted, is VoiceStreamEvent.SpeechEnded -> Unit
        }
    }

    fun state(): RuntimeState = controller.state()

    /**
     * Project the plugin catalog for the Plugins surface (issue #655).
     * Remote mode reads the canonical desktop catalog over the wire; the
     * local on-device runtime has no plugin loader and reports an explicit
     * unavailable state instead of pretending otherwise.
     */
    fun pluginCatalog(): CompletableFuture<ai.zara.app.plugins.PluginCatalogState> {
        val remoteConnected = state().server is ServerConnection.Connected
        if (!remoteConnected) {
            return CompletableFuture.completedFuture(
                ai.zara.app.plugins.PluginCatalogState.localUnavailable()
            )
        }
        return controller.pluginCatalog()
    }

    /**
     * List the chats the connected peer holds (issue #569). Local mode has no
     * peer to browse and reports an explicit unavailable state instead of
     * pretending otherwise.
     */
    fun remoteChats(): CompletableFuture<ai.zara.app.peer.RemoteChatsState> {
        val remoteConnected = state().server is ServerConnection.Connected
        if (!remoteConnected) {
            return CompletableFuture.completedFuture(
                ai.zara.app.peer.RemoteChatsState.localUnavailable()
            )
        }
        return controller.remoteChats()
    }

    /** Read one chat the connected peer holds (issue #569). */
    fun readRemoteChat(conversationId: String): CompletableFuture<ai.zara.app.peer.RemoteChatRecord> {
        val remoteConnected = state().server is ServerConnection.Connected
        if (!remoteConnected) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Remote chat reading needs a connected remote runtime"),
            )
        }
        return controller.readRemoteChat(conversationId)
    }

    /**
     * Approval + file-access authority over the ZARA/1 approval.* and
     * file.access channels (ledger slice 27). The local on-device runtime has
     * no authority port, so local mode fails honestly instead of inventing
     * receipts.
     */
    private fun requireApprovalAuthority(): Boolean = state().server is ServerConnection.Connected

    fun approveTool(toolRunId: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Tool approval needs a connected remote runtime"),
            )
        }
        return controller.approveTool(toolRunId)
    }

    fun allowToolAlways(
        conversationId: String,
        toolName: String,
        toolRunId: String? = null,
    ): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Allow always needs a connected remote runtime"),
            )
        }
        return controller.allowToolAlways(conversationId, toolName, toolRunId)
    }

    fun setApprovalPolicy(conversationId: String, policy: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Approval policy needs a connected remote runtime"),
            )
        }
        return controller.setApprovalPolicy(conversationId, policy)
    }

    fun fetchApprovalPolicy(conversationId: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Approval policy needs a connected remote runtime"),
            )
        }
        return controller.fetchApprovalPolicy(conversationId)
    }

    fun fetchApprovalInputs(toolRunId: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Approval inputs need a connected remote runtime"),
            )
        }
        return controller.fetchApprovalInputs(toolRunId)
    }

    fun fetchFileAccess(conversationId: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("File access needs a connected remote runtime"),
            )
        }
        return controller.fetchFileAccess(conversationId)
    }

    fun setFileAccess(conversationId: String, mode: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("File access needs a connected remote runtime"),
            )
        }
        return controller.setFileAccess(conversationId, mode)
    }

    /**
     * Context meter + compaction controls over the context.* channels
     * (issue #618, desktop parity). The local on-device runtime has no
     * daemon-owned conversation context, so local mode fails honestly.
     */
    fun fetchContextUsage(conversationId: String?): CompletableFuture<ContextReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Context usage needs a connected remote runtime"),
            )
        }
        return controller.fetchContextUsage(conversationId)
    }

    fun compactContext(conversationId: String): CompletableFuture<ContextReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Context compaction needs a connected remote runtime"),
            )
        }
        return controller.compactContext(conversationId)
    }

    fun setContextAutoCompact(autoCompact: Boolean): CompletableFuture<ContextReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Auto-compaction needs a connected remote runtime"),
            )
        }
        return controller.setContextAutoCompact(autoCompact)
    }

    /**
     * Provider gadget against the daemon's provider set (issue #619). Remote
     * mode talks to the daemon; local/symbolic modes run the on-device or
     * symbolic runtime and report an explicit failure instead of pretending
     * to switch daemon providers.
     */
    fun providerCatalog(): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Provider selection needs a connected remote runtime"),
            )
        }
        return controller.providerCatalog()
    }

    fun providerSelect(provider: String, model: String? = null): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Provider selection needs a connected remote runtime"),
            )
        }
        return controller.providerSelect(provider, model)
    }

    /** Per-chat model pin against the open conversation (settings_providers_pages parity). */
    fun conversationPin(
        conversationId: String,
        provider: String,
        model: String? = null,
    ): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Conversation pinning needs a connected remote runtime"),
            )
        }
        return controller.conversationPin(conversationId, provider, model)
    }

    fun conversationPinFetch(conversationId: String): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Conversation pinning needs a connected remote runtime"),
            )
        }
        return controller.conversationPinFetch(conversationId)
    }

    /** Per-chat skill selection; `null` inherits the default skill set. */
    fun conversationSkills(
        conversationId: String,
        skills: List<String>?,
    ): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Skill selection needs a connected remote runtime"),
            )
        }
        return controller.conversationSkills(conversationId, skills)
    }

    fun skillCatalog(): CompletableFuture<ApprovalReceipt> {
        if (!requireApprovalAuthority()) {
            return CompletableFuture.failedFuture(
                IllegalStateException("Skill catalog needs a connected remote runtime"),
            )
        }
        return controller.skillCatalog()
    }

    fun runtimeMode(): RuntimeMode = runtimeMode

    fun setRuntimeMode(mode: RuntimeMode) {
        val previous = runtimeMode
        if (previous == mode) return

        val enteringStrictLocal =
            mode in setOf(RuntimeMode.Symbolic, RuntimeMode.Local) &&
                previous !in setOf(RuntimeMode.Symbolic, RuntimeMode.Local)
        if (enteringStrictLocal) {
            controller.suspendRemoteForLocalMode()
        }
        if (previous == RuntimeMode.Remote && mode != RuntimeMode.Remote) {
            cloudAi.cancelActive()
        }
        if (previous == RuntimeMode.Local && mode != RuntimeMode.Local) {
            localAi.cancelGeneration()
        }
        if (enteringStrictLocal && voice.state() is ManualVoiceState.Capturing) {
            runCatching { voice.cancel() }
                .onFailure { diagnostics.record("runtime_mode.voice_cancel.failed", emptyMap(), it) }
            assistantVoiceGuard.onCaptureStopped()
        }

        runtimeMode = mode
        diagnostics.record(
            "runtime_mode.changed",
            mapOf("from" to previous.name.lowercase(), "to" to mode.name.lowercase()),
        )
    }

    fun localServerState(): LocalServerState = localServer.state()

    fun setLocalServerObserver(observer: ((LocalServerState) -> Unit)?) {
        localServer.setStateObserver(observer)
    }

    fun localAiState(): CompletableFuture<LocalAiState> = localAi.state()

    fun localAiModels(): CompletableFuture<List<LocalModelSpec>> = localAi.models()

    fun installLocalModel(
        source: InputStream,
        metadata: LocalModelMetadata,
    ): CompletableFuture<LocalModelSpec> = localAi.installModel(source, metadata)

    fun installLocalModel(uri: Uri, metadata: LocalModelMetadata): CompletableFuture<LocalModelSpec> =
        localAi.installModel(uri, metadata)

    fun selectLocalModel(
        id: String,
        version: String,
    ): CompletableFuture<LocalAiState> = localAi.selectModel(id, version)

    fun unloadLocalModel(): CompletableFuture<LocalAiState> = localAi.unloadModel()

    fun cloudModelState(): CloudModelState = cloudAi.state()

    fun cloudModelReady(): Boolean =
        cloudAi.state().let { it.config.enabled && it.apiKeyConfigured }

    fun configureCloudModel(
        config: CloudModelConfig,
        apiKey: String? = null,
    ): CloudModelState {
        val previous = cloudAi.state().config
        if (previous.provider != config.provider || previous.endpoint != config.endpoint) {
            cloudAi.clearApiKey()
        }
        var state = cloudAi.configure(config)
        apiKey?.trim()?.takeIf(String::isNotEmpty)?.let {
            state = cloudAi.setApiKey(it)
        }
        diagnostics.record(
            "cloud_model.configured",
            mapOf(
                "enabled" to state.config.enabled,
                "provider" to state.config.provider.wireName,
                "endpoint" to state.config.endpoint,
                "model" to state.config.model,
                "api_key_configured" to state.apiKeyConfigured,
            ),
        )
        return state
    }

    fun checkCloudModelConnection(): CompletableFuture<ai.zara.app.model.CloudModelState> = cloudAi.checkConnection()

    fun cancelModelReply() { cloudAi.cancelActive(); localAi.cancelGeneration() }

    fun clearCloudModelApiKey(): CloudModelState {
        val state = cloudAi.clearApiKey()
        diagnostics.record(
            "cloud_model.api_key_cleared",
            mapOf("provider" to state.config.provider.wireName),
        )
        return state
    }

    fun exportDiagnostics(): String {
        val server = localServer.state()
        val aiFuture = localAi.state()
        val aiState = if (
            aiFuture.isDone &&
            !aiFuture.isCompletedExceptionally &&
            !aiFuture.isCancelled
        ) {
            runCatching { aiFuture.get() }.getOrNull()
        } else {
            null
        }
        diagnostics.record(
            "diagnostics.export",
            mapOf(
                "local_server_phase" to server.phase.name.lowercase(),
                "local_ai_phase" to (aiState?.phase?.name?.lowercase() ?: "unknown"),
            ),
        )
        val runtimeState = state()
        val localAiPhase = when {
            runtimeMode == RuntimeMode.Remote || runtimeMode == RuntimeMode.Symbolic -> "not_applicable"
            aiState != null -> aiState.phase.name.lowercase()
            else -> "unknown"
        }
        val localAiNote = when (runtimeMode) {
            RuntimeMode.Remote -> "remote-only mode never starts the local model"
            RuntimeMode.Symbolic -> "symbolic-only mode forbids all model inference"
            else -> null
        }
        val snapshot = DiagnosticsSnapshot(
            version = BuildConfig.VERSION_NAME,
            versionCode = BuildConfig.VERSION_CODE,
            sourceSha = BuildConfig.SOURCE_SHA,
            runtimeMode = runtimeMode.name.lowercase(),
            sessionId = runtimeState.sessionId,
            sessionGeneration = runtimeState.generation,
            connectionPhase = connectionPhase(runtimeState),
            enrollmentPhase = runtimeState.enrollment.name.lowercase(),
            incident = telemetry.primaryIncident(),
            remoteContext = telemetry.remoteContext(),
            voiceStages = telemetry.voiceStages().values.toList(),
            localAiPhase = localAiPhase,
            localAiNote = localAiNote,
            localAiGeneration = if (
                runtimeMode == RuntimeMode.Remote || runtimeMode == RuntimeMode.Symbolic
            ) null else (aiState?.generation ?: -1),
            localAiModel = aiState?.model?.let { "${it.id}@${it.version}" },
            localServerPhase = server.phase.name.lowercase(),
            localServerGeneration = server.generation,
            localServerFailure = server.failure,
            events = telemetry.journal().snapshot(),
            diagnosticId = diagnosticId(),
            capturedAtMillis = System.currentTimeMillis(),
        )
        val bundle = DiagnosticsV2.render(snapshot)
        diagnostics.record("diagnostics.export.v2", mapOf("diagnostic_id" to snapshot.diagnosticId))
        return bundle.text + "\n--- json ---\n" + bundle.json + "\n"
    }

    fun diagnosticsIncidentId(): String? = telemetry.primaryIncident()?.let { diagnosticId() }

    fun recordChatBreadcrumb(event: String, conversationId: String) {
        diagnostics.record(
            "chat.breadcrumb",
            mapOf("event" to event, "conversation" to conversationId.take(24)),
        )
    }

    private fun diagnosticId(): String {
        val incident = telemetry.primaryIncident()
        val basis = buildString {
            append(BuildConfig.SOURCE_SHA)
            append('|')
            append(incident?.failure?.code ?: "none")
            append('|')
            append(incident?.firstSeenMillis?.toString() ?: "0")
        }
        val digest = java.security.MessageDigest.getInstance("SHA-256").digest(basis.encodeToByteArray())
        return digest.take(8).joinToString("") { byte -> "%02x".format(byte) }.let { "diag-$it" }
    }

    private fun connectionPhase(state: RuntimeState): String = when (state.server) {
        is ServerConnection.Connected -> "connected"
        is ServerConnection.Connecting -> "connecting"
        is ServerConnection.Reconnecting -> "reconnecting"
        is ServerConnection.OfflineDegraded -> "offline_degraded"
        is ServerConnection.Disconnected -> "disconnected"
    }

    fun clearDiagnostics() {
        diagnostics.clear()
        telemetry.tracker.clear()
        telemetry.journal().clear()
    }

    fun captureChatError(
        error: Throwable?,
        conversationId: String,
        turnId: String?,
        runtimeModeName: String,
        requestId: String? = null,
        code: String? = null,
        secondaryError: Throwable? = null,
        events: List<String> = listOf("chat.turn.failed"),
    ): String {
        ChatErrorDetails.retainedFailure(error)?.let { return it }
        val classified = error?.let { ZaraFailures.classify(it, ZaraOperation.SUBMIT) }
        val local = code?.startsWith("local.") == true || runtimeModeName in setOf("local", "symbolic")
        val failureCode = code ?: if (local) "local.turn.failed" else classified?.code ?: "chat.turn.failed"
        val failureTurnId = turnId ?: classified?.turnId
        val failureRequestId = classified?.requestId ?: requestId
        val server = localServer.state()
        if (local) {
            telemetry.onLocalFailure(
                ZaraFailure(
                    subsystem = ZaraSubsystem.PROLOG, operation = ZaraOperation.SUBMIT,
                    phase = events.firstOrNull(), code = failureCode,
                    message = "Local turn failed (${ChatErrorDetails.causeCode(error)})",
                    causeClass = classified?.causeClass ?: "unavailable", serverCode = null,
                    retryable = null, recovery = ai.zara.app.telemetry.ZaraRecovery.UNKNOWN,
                    connectionGeneration = null, requestId = failureRequestId, turnId = failureTurnId,
                ),
            )
        }
        return ChatErrorDetails.capture(
            version = BuildConfig.VERSION_NAME, versionCode = BuildConfig.VERSION_CODE,
            sourceSha = BuildConfig.SOURCE_SHA, runtimeMode = runtimeModeName,
            conversationId = conversationId, turnId = failureTurnId, requestId = failureRequestId,
            code = failureCode, error = error, secondaryError = secondaryError, events = events,
            localServerPhase = if (local) server.phase.name.lowercase() else null,
            localServerGeneration = if (local) server.generation else null,
            serverCode = classified?.serverCode,
        )
    }

    fun localTtsState(): CompletableFuture<LocalTtsState> = localAi.ttsState()

    fun refreshLocalSpeech(): CompletableFuture<LocalTtsState> = localAi.refreshSpeech()

    fun speakLocal(text: String): CompletableFuture<Unit> = localAi.speak(text)

    fun stopLocalSpeech() = localAi.stopSpeech()

    fun prologSources(): List<PrologSource> = prologWorkspace.listSources()

    fun exportPrologWorkspace(): String = prologWorkspace.exportBundle()

    fun renamePrologSource(from: String, to: String): CompletableFuture<List<PrologSource>> =
        mutatePrologWorkspace { prologWorkspace.renameSource(from, to) }

    fun deletePrologSource(name: String): CompletableFuture<List<PrologSource>> =
        mutatePrologWorkspace {
            check(prologWorkspace.deleteSource(name)) { "Prolog source could not be deleted" }
        }

    fun importPrologWorkspace(bundle: String): CompletableFuture<List<PrologSource>> =
        mutatePrologWorkspace { prologWorkspace.importBundle(bundle) }

    fun analyzePrologSource(name: String, text: String): PrologDocument =
        PrologSourceAnalyzer.analyze(name, text)

    fun savePrologSource(name: String, text: String): CompletableFuture<PrologDocument> {
        val document = PrologSourceAnalyzer.analyze(name, text)
        if (document.diagnostics.isNotEmpty()) {
            return CompletableFuture.failedFuture(
                IllegalArgumentException(document.diagnostics.joinToString("; ") { it.message }),
            )
        }
        val before = prologWorkspace.listSources().firstOrNull { it.name == name }
        prologWorkspace.saveSource(name, text)
        return localServer.reload().thenCompose { state ->
            if (state.phase == LocalServerPhase.READY) {
                CompletableFuture.completedFuture(document)
            } else {
                if (before == null) {
                    check(prologWorkspace.deleteSource(name)) { "Invalid source could not be rolled back" }
                } else {
                    prologWorkspace.saveSource(before.name, before.text)
                }
                localServer.reload().thenCompose { restored ->
                    val message = state.failure ?: "Prolog source failed to load"
                    if (restored.phase != LocalServerPhase.READY) {
                        CompletableFuture.failedFuture<PrologDocument>(
                            IllegalStateException("$message; previous runtime also failed to restore"),
                        )
                    } else {
                        CompletableFuture.failedFuture<PrologDocument>(IllegalArgumentException(message))
                    }
                }
            }
        }
    }

    fun reloadLocalServer(): CompletableFuture<LocalServerState> = localServer.reload()

    fun queryLocalProlog(query: String): CompletableFuture<LocalQueryResult> =
        localServer.query(query)

    private fun mutatePrologWorkspace(mutation: () -> Unit): CompletableFuture<List<PrologSource>> {
        val before = prologWorkspace.listSources()
        try {
            mutation()
        } catch (error: Throwable) {
            restorePrologWorkspace(before)
            return CompletableFuture.failedFuture(error)
        }
        return localServer.reload().thenCompose { state ->
            if (state.phase == LocalServerPhase.READY) {
                CompletableFuture.completedFuture(prologWorkspace.listSources())
            } else {
                restorePrologWorkspace(before)
                localServer.reload().thenCompose { restored ->
                    val message = state.failure ?: "Prolog workspace failed to load"
                    if (restored.phase == LocalServerPhase.READY) {
                        CompletableFuture.failedFuture<List<PrologSource>>(IllegalArgumentException(message))
                    } else {
                        CompletableFuture.failedFuture<List<PrologSource>>(
                            IllegalStateException("$message; previous workspace also failed to restore"),
                        )
                    }
                }
            }
        }
    }

    private fun restorePrologWorkspace(sources: List<PrologSource>) {
        prologWorkspace.listSources().forEach { prologWorkspace.deleteSource(it.name) }
        sources.forEach { prologWorkspace.saveSource(it.name, it.text) }
    }

    fun voiceState(): ManualVoiceState = voice.state()

    fun voiceStreamState(): VoiceStreamState? = latestVoiceStreamState

    fun voiceStreamFailure(): String? = latestVoiceStreamFailure

    fun audioRouteState(): AudioRouteSnapshot? = latestAudioRoute

    fun setVoiceStreamObserver(observer: ((VoiceStreamState?, String?) -> Unit)?) {
        voiceStreamObserver = observer
        observer?.invoke(latestVoiceStreamState, latestVoiceStreamFailure)
    }

    fun setStateObserver(observer: ((RuntimeState) -> Unit)?) {
        runtimeStateObserver = observer
        observer?.invoke(state())
    }

    fun assessAssistantRole() {
        assistantRoleController.assess()
    }

    fun assistantRoleRequestIntent(): Intent? = assistantRolePlatform.createUserRequestIntent()

    fun completeAssistantRoleRequest() {
        assistantRoleController.completeRequest()
    }

    fun enrollmentPublicKeyZ85(): String? = when (val current = enrollment.state()) {
        EnrollmentState.Unenrolled, is EnrollmentState.Corrupt -> null
        is EnrollmentState.AwaitingServerPin -> JeroMqCurveKeyCodec.encode(current.publicKey)
        is EnrollmentState.Ready -> JeroMqCurveKeyCodec.encode(current.publicKey)
    }

    fun pinnedServerPublicKeyZ85(): String? = enrollment.pinnedServerPublicKeyZ85()

    fun createIdentity(): String {
        val publicKey = enrollment.createIdentityZ85()
        refreshEnrollment()
        return publicKey
    }

    fun pinServer(publicKeyZ85: String) {
        enrollment.pinServerZ85(publicKeyZ85.trim())
        refreshEnrollment()
    }

    fun replaceServerPin(publicKeyZ85: String) {
        state().configuredProfile?.let { profile ->
            stateStore.save(RestorableClientState(profile = profile, selectedConversationId = null))
        }
        enrollment.replaceServerPinZ85(publicKeyZ85.trim())
        controller.serverTrustChanged()
    }

    fun remoteBudgetSettings(): RemoteBudgetSettings =
        RemoteBudgetSettings.fromWorkspace(prologWorkspace) ?: RemoteBudgetSettings.DEFAULTS

    fun updateRemoteBudgetSettings(requestTimeoutMillis: Int, turnWaitMillis: Int): RemoteBudgetSettings {
        val settings = RemoteBudgetSettings(requestTimeoutMillis, turnWaitMillis).saveTo(prologWorkspace)
        actor.updateBudgets(settings.requestTimeoutMillis, settings.turnWaitMillis)
        diagnostics.record(
            "remote_budgets.updated",
            mapOf(
                "request_timeout_ms" to settings.requestTimeoutMillis,
                "turn_wait_ms" to settings.turnWaitMillis,
            ),
        )
        return settings
    }

    fun connect(endpoint: String): CompletableFuture<ConnectedTextSession> {
        val profile = ServerProfile.create(endpoint.trim())
        stateStore.save(
            RestorableClientState(
                profile = profile,
                selectedConversationId = state().selectedConversationId,
            )
        )
        return controller.connect(profile)
    }

    fun submitText(
        text: String,
        localConversationId: String = "local-device",
        remoteConversationId: String? = null,
        cloudHistory: CloudModelHistory? = null,
        onText: (String) -> Unit = {},
        onTurnStream: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)? = null,
        regenerateOfTurn: String? = null,
    ): CompletableFuture<TextTurnResult> {
        val remoteConnected = state().server is ServerConnection.Connected
        val cloudEnabled = cloudAi.state().config.enabled
        diagnostics.record(
            "text.submit",
            mapOf(
                "length" to text.length,
                "mode" to runtimeMode.name.lowercase(),
                "remote_connected" to remoteConnected,
                "cloud_provider_enabled" to cloudEnabled,
                "local_server_phase" to localServer.state().phase.name.lowercase(),
            ),
        )
        when (runtimeMode) {
            RuntimeMode.Symbolic -> return submitLocalText(
                text,
                localConversationId,
                allowModelFallback = false,
            )
            RuntimeMode.Local -> return submitLocalText(text, localConversationId)
            RuntimeMode.Remote -> {
                if (remoteConnected) {
                    return submitRemoteText(text, remoteConversationId, onTurnStream, regenerateOfTurn)
                }
                if (cloudEnabled) {
                    return submitCloudModelText(text, localConversationId, cloudHistory, onText)
                }
                val failure = RemoteUnavailableException()
                recordRemotePreconditionFailure(failure)
                return CompletableFuture.failedFuture(failure)
            }
            RuntimeMode.Auto -> return submitAutoRemoteFirst(
                text = text,
                remoteConnected = remoteConnected,
                localConversationId = localConversationId,
                remoteConversationId = remoteConversationId,
                onTurnStream = onTurnStream,
                regenerateOfTurn = regenerateOfTurn,
            )
        }
    }

    private fun submitAutoRemoteFirst(
        text: String,
        remoteConnected: Boolean,
        localConversationId: String = "local-device",
        remoteConversationId: String? = null,
        onTurnStream: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)? = null,
        regenerateOfTurn: String? = null,
    ): CompletableFuture<TextTurnResult> {
        val query = text.trim()
        val explicitSymbolic =
            query.startsWith("?-") || query.startsWith("/prolog ") || query.startsWith("/expert ")
        if (explicitSymbolic) {
            diagnostics.record(
                "auto.local_symbolic",
                mapOf("remote_connected" to remoteConnected),
            )
            return submitLocalText(text, localConversationId)
        }

        if (remoteConnected) {
            diagnostics.record(
                "auto.remote_preferred",
                mapOf("remote_connected" to true),
            )
            return submitRemoteText(text, remoteConversationId, onTurnStream, regenerateOfTurn)
        }

        diagnostics.record(
            "auto.local_fallback",
            mapOf("remote_connected" to false),
        )
        return submitLocalText(text, localConversationId)
    }

    private fun submitCloudModelText(
        text: String,
        conversationId: String = "cloud-model",
        history: CloudModelHistory? = null,
        onText: (String) -> Unit = {},
    ): CompletableFuture<TextTurnResult> {
        val state = cloudAi.state()
        diagnostics.record(
            "cloud_model.generate.begin",
            mapOf(
                "provider" to state.config.provider.wireName,
                "model" to state.config.model,
                "prompt_length" to text.length,
            ),
        )
        return cloudAi.generate(
            prompt = text,
            purpose = state.config.purpose,
            history = history?.forConversation(conversationId).orEmpty(),
            onText = onText,
        ).thenApply { generated ->
            diagnostics.record(
                "cloud_model.generate.complete",
                mapOf(
                    "provider" to generated.identity.provider.wireName,
                    "model" to generated.identity.model,
                    "elapsed_ms" to generated.elapsedMs,
                    "output_length" to generated.text.length,
                ),
            )
            TextTurnResult(
                conversationId = conversationId,
                turnId = UUID.randomUUID().toString(),
                text = generated.text,
                success = generated.text.isNotBlank(),
            )
        }
    }

    private fun recordRemotePreconditionFailure(error: Throwable) {
        val failure = ZaraFailures.classify(error, ZaraOperation.SUBMIT, connectionGeneration = null)
        telemetry.onClientFailure(failure, ClientEventNames.PROTOCOL_FAILED)
        diagnostics.record(
            "remote.submit.rejected",
            mapOf("code" to failure.code, "recovery" to failure.recovery.name.lowercase()),
        )
    }

    private fun submitRemoteText(
        text: String,
        conversationId: String? = null,
        onTurnStream: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)? = null,
        regenerateOfTurn: String? = null,
    ): CompletableFuture<TextTurnResult> {
        controller.setTurnStreamListener(onTurnStream)
        val future = controller.submitText(text, conversationId, regenerateOfTurn)
        future.whenComplete { result, error ->
            if (error != null) {
                val failure = ZaraFailures.classify(error, ZaraOperation.SUBMIT)
                telemetry.onClientFailure(failure, ClientEventNames.PROTOCOL_FAILED)
            } else if (result != null) {
                telemetry.onTurnCompleted(result.turnId)
            }
            val profile = state().configuredProfile ?: return@whenComplete
            stateStore.save(
                RestorableClientState(
                    profile = profile,
                    selectedConversationId = result?.conversationId ?: state().selectedConversationId,
                )
            )
        }
        return future
    }

    fun submitProjectText(
        text: String,
        projectId: String,
        conversationId: String?,
        localConversationId: String = "local-project:$projectId",
        cloudHistory: CloudModelHistory? = null,
        onText: (String) -> Unit = {},
        onTurnStream: ((streamedText: String, activity: List<TurnActivityBlock>) -> Unit)? = null,
    ): CompletableFuture<TextTurnResult> {
        val normalizedProjectId = projectId.trim()
        require(normalizedProjectId.isNotEmpty()) { "Project id is required" }
        require(normalizedProjectId.length <= 128) { "Project id is too long" }
        require(normalizedProjectId.none(Char::isISOControl)) { "Project id contains control characters" }
        val remoteConnected = state().server is ServerConnection.Connected
        val cloudEnabled = cloudAi.state().config.enabled
        return when (runtimeMode) {
            RuntimeMode.Symbolic -> submitLocalText(
                text,
                localConversationId,
                allowModelFallback = false,
            )
            RuntimeMode.Local -> submitLocalText(text, localConversationId)
            RuntimeMode.Remote -> when {
                remoteConnected -> submitRemoteText(text, conversationId, onTurnStream)
                cloudEnabled -> submitCloudModelText(text, localConversationId, cloudHistory, onText)
                else -> {
                    val failure = RemoteUnavailableException()
                    recordRemotePreconditionFailure(failure)
                    CompletableFuture.failedFuture(failure)
                }
            }
            RuntimeMode.Auto -> submitAutoRemoteFirst(
                text = text,
                remoteConnected = remoteConnected,
                localConversationId = localConversationId,
                remoteConversationId = conversationId,
                onTurnStream = onTurnStream,
            )
        }
    }

    internal fun submitLocalText(
        text: String,
        conversationId: String = "local-device",
        allowModelFallback: Boolean = true,
    ): CompletableFuture<TextTurnResult> {
        val runtimeModeAtSubmit = runtimeMode.name.lowercase()
        fun captureLocalFailure(future: CompletableFuture<TextTurnResult>): CompletableFuture<TextTurnResult> =
            future.handle { result, error ->
                if (error != null) {
                    val details = captureChatError(
                        error = error, conversationId = conversationId, turnId = null,
                        runtimeModeName = runtimeModeAtSubmit, code = "local.turn.failed",
                        events = listOf("local_symbolic.failed"),
                    )
                    throw ChatErrorDetails.RetainedFailure(details, error)
                }
                result
            }
        val query = text.trim()
        val catalog = PrologWorkspaceCatalog.from(prologWorkspace.listSources())
        val explicitSymbolic =
            query.startsWith("?-") || query.startsWith("/prolog ") || query.startsWith("/expert ")
        val route: String
        val future = when {
            query.startsWith("?-") -> {
                route = "explicit_query"
                localServer.query(query)
            }
            query.startsWith("/prolog ") || query.startsWith("/expert ") -> {
                route = "explicit_command"
                val command = try {
                    LocalPrologCommand.parse(query, catalog)
                } catch (error: Throwable) {
                    diagnostics.record(
                        "local_symbolic.command_parse.failed",
                        mapOf("length" to query.length),
                        error,
                    )
                    return captureLocalFailure(CompletableFuture.failedFuture(error))
                }
                localServer.query(command.query)
            }
            else -> {
                val expertQuery = LocalNaturalLanguageExpertRouter.query(query, catalog)
                if (expertQuery != null) {
                    route = "expert_router"
                    localServer.query(expertQuery)
                } else {
                    route = "frame_resolver"
                    localServer.resolve(query)
                }
            }
        }

        diagnostics.record(
            "local_submit.route",
            mapOf(
                "route" to route,
                "explicit_symbolic" to explicitSymbolic,
                "length" to query.length,
                "local_server_phase" to localServer.state().phase.name.lowercase(),
            ),
        )

        if (explicitSymbolic) {
            return captureLocalFailure(future.thenApply { result ->
                diagnostics.record(
                    "local_symbolic.complete",
                    mapOf("route" to route, "terms" to result.terms.size),
                )
                localPrologTurn(result, conversationId)
            })
        }

        return recoverLocalNaturalLanguageTurn(
            symbolic = future,
            onMatch = { result ->
                diagnostics.record(
                    "local_symbolic.matched",
                    mapOf("route" to route, "terms" to result.terms.size),
                )
                localPrologTurn(result, conversationId)
            },
            onFallback = { error ->
                if (error != null) {
                    diagnostics.record(
                        "local_symbolic.failed_fallback",
                        mapOf(
                            "route" to route,
                            "local_server_phase" to localServer.state().phase.name.lowercase(),
                        ),
                        error,
                    )
                } else {
                    diagnostics.record(
                        "local_symbolic.no_match",
                        mapOf("route" to route),
                    )
                }
                if (!allowModelFallback) {
                    diagnostics.record(
                        "local_symbolic.model_fallback_forbidden",
                        mapOf(
                            "route" to route,
                            "symbolic_failure" to (error != null),
                        ),
                    )
                    CompletableFuture.completedFuture(
                        TextTurnResult(
                            conversationId = conversationId,
                            turnId = UUID.randomUUID().toString(),
                            text = if (error != null) {
                                "The local symbolic runtime failed in Symbolic mode. No model fallback was attempted."
                            } else {
                                "No deterministic local rule matched in Symbolic mode. No model fallback was attempted."
                            },
                            success = false,
                        )
                    )
                } else {
                    generateLocalModelTurn(
                        query = query,
                        symbolicFailure = error,
                        conversationId = conversationId,
                        runtimeModeAtSubmit = runtimeModeAtSubmit,
                    )
                }
            },
        )
    }

    private fun generateLocalModelTurn(
        query: String,
        symbolicFailure: Throwable?,
        conversationId: String,
        runtimeModeAtSubmit: String,
    ): CompletableFuture<TextTurnResult> {
        diagnostics.record(
            "local_model.generate.begin",
            mapOf(
                "prompt_length" to query.length,
                "symbolic_failure" to (symbolicFailure != null),
                "local_server_phase" to localServer.state().phase.name.lowercase(),
            ),
        )
        return localAi.generate(
            LocalGenerationRequest(query, maxOutputTokens = 256),
        ).handle { generated, error ->
            if (error != null || generated == null) {
                val failure = error ?: IllegalStateException("Local model returned no generation result")
                diagnostics.record(
                    "local_model.generate.failed",
                    mapOf(
                        "symbolic_failure" to (symbolicFailure != null),
                        "local_server_phase" to localServer.state().phase.name.lowercase(),
                    ),
                    failure,
                )
                val failedTurnId = UUID.randomUUID().toString()
                TextTurnResult(
                    conversationId = conversationId,
                    turnId = failedTurnId,
                    errorDetails = captureChatError(
                        error = symbolicFailure ?: failure,
                        secondaryError = if (symbolicFailure != null) failure else null,
                        conversationId = conversationId, turnId = failedTurnId,
                        runtimeModeName = runtimeModeAtSubmit,
                        code = if (symbolicFailure != null) "local.symbolic.failed" else "local.model.unavailable",
                        events = listOf(
                            if (symbolicFailure != null) "local_symbolic.failed" else "local_symbolic.no_match",
                            "local_model.generate.failed",
                        ),
                    ),
                    text = if (symbolicFailure != null) {
                        "The local symbolic runtime failed and no verified local model completed this turn. Copy error details below to share the failure."
                    } else {
                        "No deterministic local rule matched and no verified local model is ready. Copy error details below to inspect or share this turn’s failure."
                    },
                    success = false,
                )
            } else {
                val answer = generated.text.trim()
                diagnostics.record(
                    "local_model.generate.complete",
                    mapOf(
                        "model" to "${generated.modelId}@${generated.modelVersion}",
                        "quantization" to generated.quantization.wireName,
                        "generation" to generated.generation,
                        "output_length" to answer.length,
                    ),
                )
                TextTurnResult(
                    conversationId = conversationId,
                    turnId = UUID.randomUUID().toString(),
                    text = answer.ifEmpty { "The local model returned no text." },
                    success = answer.isNotEmpty(),
                )
            }
        }
    }

    private fun localPrologTurn(
        result: LocalQueryResult,
        conversationId: String,
    ): TextTurnResult = TextTurnResult(
        conversationId = conversationId,
        turnId = UUID.randomUUID().toString(),
        text = if (result.terms.isEmpty()) {
            "No deterministic local rule matched."
        } else {
            result.terms.joinToString("\n")
        },
        success = result.terms.isNotEmpty(),
    )

    fun pressToTalk(permissionGranted: Boolean): CompletableFuture<Unit> =
        pressVoice(AssistantVoiceOwnership.Manual, permissionGranted)

    internal fun pressAssistantToTalk(permissionGranted: Boolean): CompletableFuture<Unit> =
        pressVoice(AssistantVoiceOwnership.Assistant, permissionGranted)

    fun releasePushToTalk(): CompletableFuture<Unit> =
        submitVoiceControl {
            try {
                telemetry.voiceStage(VoiceStage.SUBMIT, VoiceStageProgress.RUNNING)
                voice.release()
            } finally {
                assistantVoiceGuard.onCaptureStopped()
            }
        }

    fun cancelPushToTalk(): CompletableFuture<Unit> =
        submitVoiceControl {
            try {
                voice.cancel()
            } finally {
                assistantVoiceGuard.onCaptureStopped()
            }
        }

    fun onMicrophonePermissionChanged(granted: Boolean): CompletableFuture<Unit> =
        submitVoiceControl {
            voice.onMicrophonePermissionChanged(granted)
            clearVoiceOwnershipIfIdle()
        }

    fun onHostStopped(): CompletableFuture<Unit> =
        submitVoiceControl {
            voice.onHostStopped()
            clearVoiceOwnershipIfIdle()
        }

    private fun pressVoice(
        ownership: AssistantVoiceOwnership,
        permissionGranted: Boolean,
    ): CompletableFuture<Unit> =
        submitVoiceControl {
            localAi.stopSpeech()
            voiceStreamSink.interrupt().get()
            telemetry.voiceStage(VoiceStage.CAPTURE, VoiceStageProgress.RUNNING)
            voice.press(state(), permissionGranted)
            assistantVoiceGuard.onCaptureStarted(ownership)
            if (ownership == AssistantVoiceOwnership.Assistant) {
                val role = state().assistantRole
                assistantVoiceGuard.onRoleChanged(role)
                check(role is AssistantRole.Held) {
                    "Android Assistant role was lost during voice startup"
                }
            }
        }

    private fun refreshEnrollment() {
        controller.observeEnrollment(enrollment.state().toRuntimeReadiness())
    }

    private fun observeRuntimeState(state: RuntimeState) {
        val previous = lastObservedRuntimeState
        lastObservedRuntimeState = state
        if (previous != null && previous != state) {
            telemetry.onRuntimeStateChanged(previous, state)
        }
        val authenticatedSessionId = state.sessionId.takeIf { state.server is ServerConnection.Connected }
        val staleSessionId = playbackRuntimeSessionId
        if (authenticatedSessionId != staleSessionId) {
            playbackRuntimeSessionId = authenticatedSessionId
            if (staleSessionId != null) {
                try {
                    voiceStreamSink.reset()
                } catch (error: Throwable) {
                    reportVoiceStreamFailure(error)
                }
            }
        }
        try {
            voice.onRuntimeStateChanged(state)
        } catch (error: Throwable) {
            reportVoiceStreamFailure(error)
        }
        runtimeStateObserver?.invoke(state)
    }

    private fun clearVoiceOwnershipIfIdle() {
        if (voice.state() is ManualVoiceState.Idle) {
            assistantVoiceGuard.onCaptureStopped()
        }
    }

    private fun cancelAssistantCaptureForRoleLoss() {
        val future = try {
            submitVoiceControl { voice.cancel() }
        } catch (error: Throwable) {
            reportVoiceStreamFailure(error)
            return
        }
        future.whenComplete { _, error ->
            if (error != null) reportVoiceStreamFailure(error)
        }
    }

    internal fun interruptVoicePlayback() {
        localAi.stopSpeech()
        try {
            voiceStreamSink.interrupt()
        } catch (error: Throwable) {
            reportVoiceStreamFailure(error)
        }
    }

    private fun reportVoiceStreamFailure(error: Throwable) {
        val message = VoiceDiagnosticFailure.summarize(error)
        latestVoiceStreamFailure = message
        voiceStreamObserver?.invoke(latestVoiceStreamState, message)
    }

    private fun submitVoiceControl(block: () -> Unit): CompletableFuture<Unit> {
        val future = CompletableFuture<Unit>()
        voiceExecutor.execute {
            try {
                block()
                future.complete(Unit)
            } catch (error: Throwable) {
                future.completeExceptionally(error)
            }
        }
        return future
    }

    override fun close() {
        diagnostics.record("session.close", emptyMap())
        controller.setStateObserver(null)
        runtimeStateObserver = null
        actor.setVoiceStreamObserver(null)
        actor.setVoiceStreamFailureObserver(null)
        localServer.setStateObserver(null)
        assistantVoiceGuard.onCaptureStopped()
        localAi.stopSpeech()
        val routeFailure = runCatching { audioRouteController.stop() }.exceptionOrNull()
        if (routeFailure != null) reportVoiceStreamFailure(routeFailure)
        try {
            voice.close()
        } finally {
            voiceExecutor.shutdownNow()
            try {
                controller.close()
            } finally {
                voiceStreamSink.close()
            }
        }
        localServer.close()
        localAi.close()
        cloudAi.close()
        disconnectChatImport()
        chatImportExecutor.shutdownNow()
        if (routeFailure != null) throw routeFailure
    }

    // --- Chat-history import (issue #539) ----------------------------------

    private val chatImportExecutor = Executors.newSingleThreadExecutor { runnable ->
        Thread(runnable, "zara-chat-import").apply { isDaemon = true }
    }
    private val chatImportJournal = ChatImportRunJournal(
        File(context.noBackupFilesDir, "zara/chat-import-run.bin"),
    )
    private val chatImportLock = Any()
    private var chatImportActor: ZaraTextClientActor? = null
    private var chatImportConnection: ConnectedTextSession? = null
    @Volatile private var chatImportUploadId: String? = null
    @Volatile private var chatImportCancelled = false
    @Volatile private var chatImportState: ChatImportFlowState =
        chatImportJournal.runInFlight()?.let {
            ChatImportFlowState.interrupted(it.source.ifEmpty { "unknown" })
        } ?: ChatImportFlowState.idle()
    @Volatile private var chatImportObserver: ((ChatImportFlowState) -> Unit)? = null

    fun chatImportState(): ChatImportFlowState = chatImportState

    fun setChatImportObserver(observer: ((ChatImportFlowState) -> Unit)?) {
        chatImportObserver = observer
        observer?.invoke(chatImportState)
    }

    /**
     * Reducer intents are pure and applied synchronously; the intents that
     * touch the wire dispatch driver work onto the dedicated executor.
     */
    fun onChatImportIntent(intent: ChatImportIntent) {
        when (intent) {
            is ChatImportIntent.ForgetRequested -> {
                val accepted = reduceChatImport(chatImportState, intent)
                if (accepted !== chatImportState) {
                    publishChatImport { reduceChatImport(it, intent) }
                    driveChatImportForget(consent = false)
                }
            }
            ChatImportIntent.ForgetConfirmed -> {
                val accepted = reduceChatImport(chatImportState, intent)
                if (accepted !== chatImportState) {
                    publishChatImport { reduceChatImport(it, intent) }
                    driveChatImportForget(consent = true)
                }
            }
            ChatImportIntent.CancelRequested -> {
                chatImportCancelled = true
                publishChatImport { reduceChatImport(it, intent) }
            }
            ChatImportIntent.Dismissed -> {
                chatImportCancelled = true
                chatImportUploadId = null
                chatImportJournal.recordRunFinished()
                publishChatImport { reduceChatImport(it, intent) }
                disconnectChatImport()
            }
            else -> publishChatImport { reduceChatImport(it, intent) }
        }
    }

    /** SAF pick landed (the activity persists the read permission); start the streaming transfer. */
    fun pickChatImportArchive(uri: String, displayName: String, sizeBytes: Long?) {
        chatImportCancelled = false
        publishChatImport {
            reduceChatImport(
                it,
                ChatImportIntent.ArchivePicked(ChatImportArchiveRef(uri, displayName, sizeBytes)),
            )
        }
        chatImportExecutor.execute { driveChatImportUpload() }
    }

    /** The dual-flag gate passed: journal the real ingest, then drive it consented. */
    fun startChatImport() {
        val state = chatImportState
        val uploadId = chatImportUploadId
        if (!state.canStartImport || uploadId == null) return
        chatImportJournal.recordRunStarted(uploadId, state.preview?.provider ?: "unknown")
        publishChatImport { reduceChatImport(it, ChatImportIntent.ImportStarted) }
        val started = chatImportState
        if (!started.busy) return
        chatImportExecutor.execute {
            try {
                val connection = ensureChatImportConnection()
                val actor = chatImportActor ?: error("import connection unavailable")
                val resultJson = actor.importRun(
                    generation = connection.generation,
                    sessionId = connection.sessionId,
                    uploadId = uploadId,
                    provider = started.preview?.provider ?: "auto",
                    dryRun = false,
                    consent = true,
                    excludeConversationIds = started.excludedIds.toList(),
                ).get()
                chatImportJournal.recordRunFinished()
                publishChatImport {
                    reduceChatImport(it, ChatImportIntent.RunArrived(ChatImportPayloads.parseReport(resultJson)))
                }
            } catch (error: Throwable) {
                // A real ingest that never reported is UNKNOWN daemon-side:
                // report it failed with a recovery_hint forget affordance and
                // keep the journal until the user resolves the flow.
                publishChatImport { current ->
                    current.copy(
                        stage = ChatImportStage.Report,
                        busy = false,
                        report = ChatImportReport.Failure(
                            source = started.preview?.provider,
                            message = "The import was interrupted before completion and may be partially stored " +
                                "(${error.message ?: error.javaClass.simpleName}).",
                            recoveryHint = "Forget this source to remove any partially stored records, " +
                                "then re-run the import.",
                        ),
                    )
                }
            }
        }
    }

    fun confirmChatImportForget() {
        onChatImportIntent(ChatImportIntent.ForgetConfirmed)
    }

    private fun driveChatImportUpload() {
        try {
            val connection = ensureChatImportConnection()
            val actor = chatImportActor ?: error("import connection unavailable")
            val archive = chatImportState.archive ?: return
            val uploadId = "u" + java.util.UUID.randomUUID().toString().replace("-", "")
            chatImportUploadId = uploadId
            val transport = ChatImportWireTransport(actor, connection)
            val source = ChatImportArchiveSource {
                appContext.contentResolver.openInputStream(android.net.Uri.parse(archive.uri))
                    ?: throw java.io.FileNotFoundException("the selected archive could not be opened")
            }
            val outcome = ChatImportUploader(transport).upload(
                uploadId = uploadId,
                archiveName = archive.displayName,
                totalBytes = archive.sizeBytes,
                chunkSize = ChatImportChunking.PREFERRED_CHUNK_SIZE,
                source = source,
                onProgress = { sent ->
                    publishChatImport {
                        reduceChatImport(it, ChatImportIntent.UploadProgressed(sent, archive.sizeBytes))
                    }
                },
                cancelled = { chatImportCancelled },
            )
            if (outcome.transfer.cancelled) return
            if (outcome.committed?.sha256Verified != true) {
                throw java.io.IOException(
                    "the transferred archive failed the desktop digest check; pick the archive again",
                )
            }
            val resultJson = actor.importRun(
                generation = connection.generation,
                sessionId = connection.sessionId,
                uploadId = uploadId,
                provider = "auto",
                dryRun = true,
                consent = false,
                excludeConversationIds = chatImportState.excludedIds.toList(),
            ).get()
            val preview = runCatching { ChatImportPayloads.parsePreview(resultJson) }.getOrNull()
            if (preview == null) {
                // The plugin refused the archive (wrong file type, corrupt
                // shard): render its verbatim message in the report stage.
                publishChatImport {
                    reduceChatImport(it, ChatImportIntent.PreviewRefused(ChatImportPayloads.parseReport(resultJson)))
                }
            } else {
                publishChatImport {
                    reduceChatImport(it, ChatImportIntent.PreviewArrived(preview))
                }
            }
        } catch (error: Throwable) {
            publishChatImport { reduceChatImport(it, ChatImportIntent.Failed(chatImportError(error))) }
        }
    }

    private fun driveChatImportForget(consent: Boolean) {
        chatImportExecutor.execute {
            try {
                val source = chatImportState.report?.source
                    ?: throw IllegalStateException("no imported source to forget")
                val connection = ensureChatImportConnection()
                val actor = chatImportActor ?: error("import connection unavailable")
                val resultJson = actor.importForget(
                    generation = connection.generation,
                    sessionId = connection.sessionId,
                    source = source,
                    channelId = null,
                    consent = consent,
                ).get()
                chatImportJournal.recordRunFinished()
                publishChatImport {
                    reduceChatImport(it, ChatImportIntent.ForgetArrived(ChatImportPayloads.parseForget(resultJson)))
                }
            } catch (error: Throwable) {
                publishChatImport { reduceChatImport(it, ChatImportIntent.Failed(chatImportError(error))) }
            }
        }
    }

    private fun publishChatImport(reduce: (ChatImportFlowState) -> ChatImportFlowState) {
        val next = reduce(chatImportState)
        chatImportState = next
        chatImportObserver?.invoke(next)
    }

    private fun ensureChatImportConnection(): ConnectedTextSession {
        synchronized(chatImportLock) {
            chatImportConnection?.let { connection ->
                if (chatImportActor != null) return connection
            }
            val profile = state().configuredProfile
                ?: throw IllegalStateException("no paired desktop runtime is configured")
            val actor = ZaraTextClientActor(dealerFactory = JeroMqTextDealerFactory(enrollment))
            val connection = actor.connect(profile, 1L).get(30, java.util.concurrent.TimeUnit.SECONDS)
            chatImportActor = actor
            chatImportConnection = connection
            return connection
        }
    }

    private fun disconnectChatImport() {
        synchronized(chatImportLock) {
            chatImportActor?.close()
            chatImportActor = null
            chatImportConnection = null
        }
    }

    /** Every failure names what happened and the next action (same errors actionable as desktop). */
    private fun chatImportError(error: Throwable): ChatImportError = when {
        error is ZaraWireException && error.serverCode != null -> ChatImportError(
            title = "Desktop runtime refused the import command",
            message = "The desktop runtime does not support chat-history import yet, or the chat-import plugin " +
                "is missing on the daemon. Update the desktop Zara runtime with the chat-import plugin enabled, then try again.",
            retryable = true,
        )
        error is IllegalStateException ||
            error is java.util.concurrent.TimeoutException ||
            error is ai.zara.app.runtime.TextRequestTimeoutException -> ChatImportError(
            title = "Desktop runtime unavailable",
            message = "Connect to the paired desktop runtime before importing chat history.",
            retryable = true,
        )
        error is java.io.FileNotFoundException || error is SecurityException -> ChatImportError(
            title = "Archive access revoked",
            message = "Android revoked access to the selected archive (it may have moved or been deleted). " +
                "Pick the archive again.",
            retryable = true,
        )
        error is ZaraWireException -> ChatImportError(
            title = "Import transport failure",
            message = "The desktop runtime reported a protocol problem: ${error.message}. Nothing was indexed; " +
                "retry after reconnecting.",
            retryable = true,
        )
        else -> ChatImportError(
            title = "Import failed",
            message = "${error.message ?: error.javaClass.simpleName}. Nothing was indexed; fix the cause and " +
                "pick the archive again.",
            retryable = true,
        )
    }

    /** Blocking adapter over the dedicated import connection for one upload. */
    private class ChatImportWireTransport(
        private val actor: ZaraTextClientActor,
        private val connection: ConnectedTextSession,
    ) : ChatImportTransport {
        override fun begin(uploadId: String, archiveName: String, sizeBytes: Long): ImportReply.UploadAccepted =
            actor.importUploadBegin(connection.generation, connection.sessionId, uploadId, archiveName, sizeBytes).get()

        override fun sendChunk(uploadId: String, seq: Long, chunk: ByteArray): ImportReply.ChunkAccepted =
            actor.importUploadChunk(connection.generation, connection.sessionId, uploadId, seq, chunk).get()

        override fun commit(uploadId: String, sha256: String): ImportReply.UploadCommitted =
            actor.importUploadCommit(connection.generation, connection.sessionId, uploadId, sha256).get()

        override fun cancelUpload(uploadId: String) {
            actor.importUploadCancel(connection.generation, connection.sessionId, uploadId).get()
        }
    }
}

internal fun recoverLocalNaturalLanguageTurn(
    symbolic: CompletableFuture<LocalQueryResult>,
    onMatch: (LocalQueryResult) -> TextTurnResult,
    onFallback: (Throwable?) -> CompletableFuture<TextTurnResult>,
): CompletableFuture<TextTurnResult> =
    symbolic.handle { result, error -> result to error }.thenCompose { (result, error) ->
        when {
            error != null -> onFallback(error)
            result != null && result.terms.isNotEmpty() ->
                CompletableFuture.completedFuture(onMatch(result))
            else -> onFallback(null)
        }
    }
