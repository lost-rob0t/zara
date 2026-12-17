package ai.zara.app

import ai.zara.app.conversations.withStreamingReply
import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.conversations.cloudModelHistory

import ai.zara.app.assistant.AssistantLifecycleFence
import ai.zara.app.assistant.LocalAssistantVoiceController
import ai.zara.app.auth.PairingProgress
import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.conversations.ConversationState
import ai.zara.app.conversations.ConversationStore
import ai.zara.app.prolog.AndroidPureSymbolicConversationFactory
import ai.zara.app.projects.ProjectContextStore
import ai.zara.app.ui.ConversationExecutionPolicy
import ai.zara.app.ui.ConversationExecutionPolicyController
import ai.zara.app.ui.ConversationExecutionPolicyStore
import ai.zara.app.ui.ApprovalPrompt
import ai.zara.app.ui.LocalEmbeddingPreferenceSaveResult
import ai.zara.app.ui.LocalEmbeddingPreferenceStore
import ai.zara.app.ui.RuntimeModePreferenceStore
import ai.zara.app.ui.SteeringQueue
import ai.zara.app.ui.ThemePreferenceStore
import ai.zara.app.projects.ProjectContext
import ai.zara.app.samsunghealth.SamsungHealthMetric
import ai.zara.app.samsunghealth.HealthGoalStore
import ai.zara.app.samsunghealth.HealthOpenPgpRecipientStore
import ai.zara.app.samsunghealth.HealthPrologExport
import ai.zara.app.samsunghealth.OpenPgpHealthExporter
import ai.zara.app.samsunghealth.SamsungHealthUiController
import ai.zara.app.samsunghealth.SamsungHealthUiState
import ai.zara.app.runtime.RemoteBudgetSettings
import ai.zara.app.runtime.ApprovalReceipt
import ai.zara.app.runtime.BoxEntry
import ai.zara.app.runtime.BoxInventory
import ai.zara.app.runtime.BoxTunnelRegistry
import ai.zara.app.runtime.ContextReceipt
import ai.zara.app.runtime.ContextUsageSnapshot
import ai.zara.app.runtime.RuntimeMode
import ai.zara.app.runtime.RuntimeState
import ai.zara.app.runtime.ServerConnection
import ai.zara.app.telemetry.ZaraFailures
import ai.zara.app.telemetry.ZaraOperation
import ai.zara.app.ui.TurnFailure
import ai.zara.app.ui.TurnFailures
import ai.zara.app.ui.UiOperationFailure
import ai.zara.app.ui.ZaraApp
import ai.zara.app.update.Changelog
import ai.zara.app.update.ChangelogSeenStore
import ai.zara.app.voice.ManualVoiceState
import ai.zara.app.voice.AndroidSpeechDictationEngine
import ai.zara.app.voice.DictationController
import ai.zara.app.voice.VoiceLoopEvent
import ai.zara.app.voice.VoiceLoopEvents
import ai.zara.app.voice.VoiceLoopState
import ai.zara.app.voice.VoiceRendererConfig
import ai.zara.app.voice.VoiceRendererRegistry
import ai.zara.app.voice.VoiceLoopStateMachine
import ai.zara.app.voice.VoiceLoopPreferenceStore
import ai.zara.app.voice.VoiceStreamState
import ai.zara.ui.theme.ZaraTheme
import ai.zara.ui.health.HealthGoalMetric
import ai.zara.ui.health.HealthGoalTarget
import android.Manifest
import android.content.ClipData
import android.content.ClipboardManager
import android.content.Intent
import android.content.pm.PackageManager
import android.graphics.Color
import android.os.Build
import android.os.Bundle
import android.speech.SpeechRecognizer
import android.widget.Toast
import androidx.activity.ComponentActivity
import androidx.activity.SystemBarStyle
import androidx.activity.compose.setContent
import androidx.activity.enableEdgeToEdge
import androidx.activity.result.contract.ActivityResultContracts
import androidx.compose.foundation.isSystemInDarkTheme
import androidx.compose.material3.AlertDialog
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.SideEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.setValue
import androidx.core.content.ContextCompat
import androidx.core.content.FileProvider
import com.google.mlkit.vision.codescanner.GmsBarcodeScannerOptions
import com.google.mlkit.vision.codescanner.GmsBarcodeScanning
import com.google.mlkit.vision.barcode.common.Barcode
import java.io.File
import ai.zara.app.localai.LocalTtsState
import ai.zara.app.localai.LocalTtsPhase
import android.speech.tts.TextToSpeech
import ai.zara.app.localai.LocalAiState
import ai.zara.app.localai.LocalModelBackend
import ai.zara.app.localai.LocalModelMetadata
import ai.zara.app.localai.LocalModelQuantization
import ai.zara.app.localai.LocalModelSpec
import java.io.InputStream
import java.security.MessageDigest
import java.util.concurrent.CompletableFuture

private data class PairingDialogState(
    val title: String,
    val message: String,
    val terminal: Boolean = false,
)

class MainActivity : ComponentActivity() {
    private lateinit var appSession: AndroidAppSession
    private lateinit var boxInventory: BoxInventory
    private lateinit var boxTunnels: BoxTunnelRegistry
    private var boxes by mutableStateOf(emptyList<BoxEntry>())
    private var activeBoxName by mutableStateOf<String?>(null)
    private lateinit var pairingCoordinator: AndroidPairingCoordinator
    private lateinit var conversationStore: ConversationStore
    private lateinit var localVoiceController: LocalAssistantVoiceController
    private val localVoiceFence = AssistantLifecycleFence()
    private lateinit var dictationController: DictationController
    private val voiceLoop = VoiceLoopStateMachine(handsFree = VoiceLoopPreferenceStore.DEFAULT_HANDS_FREE)
    private lateinit var voiceLoopPreferences: VoiceLoopPreferenceStore
    private var runtimeState by mutableStateOf(RuntimeState.initial())
    private var operationBusy by mutableStateOf(false)
    private var runtimeMode by mutableStateOf(RuntimeMode.Auto)
    private val microphonePermission = registerForActivityResult(
        ActivityResultContracts.RequestPermission()
    ) { granted ->
        reconcileMicrophonePermission(granted)
        if (!granted) operationError = "Microphone permission denied"
    }
    private var conversationState by mutableStateOf(ConversationState())
    private var microphonePermissionGranted by mutableStateOf(false)
    private var operationError by mutableStateOf<String?>(null)
    private var turnFailure by mutableStateOf<TurnFailure?>(null)
    private var voiceState by mutableStateOf<ManualVoiceState>(ManualVoiceState.Idle)
    private var localVoiceActive by mutableStateOf(false)
    private var localVoiceStatus by mutableStateOf<String?>(null)
    private var voiceLoopState by mutableStateOf(VoiceLoopState.Idle)
    private var voiceLoopTranscript by mutableStateOf<String?>(null)
    private var voiceLoopHandsFree by mutableStateOf(true)
    private var voiceLoopError by mutableStateOf<String?>(null)
    private var dictationDraft by mutableStateOf<String?>(null)
    private var dictationActive by mutableStateOf(false)
    private var symbolicMode by mutableStateOf(false)
    private var voiceRendererId by mutableStateOf(VoiceRendererRegistry.DEFAULT_RENDERER)
    private var voiceRendererQueried = false
    private var enrollmentPublicKey by mutableStateOf<String?>(null)
    private var pinnedServerPublicKey by mutableStateOf<String?>(null)
    private var pairingDialog by mutableStateOf<PairingDialogState?>(null)
    private var pairingUiGeneration = 0L
    private var pluginCatalogState by mutableStateOf<ai.zara.app.plugins.PluginCatalogState?>(null)
    private var pluginCatalogBusy by mutableStateOf(false)
    private var chatImportState by mutableStateOf<ai.zara.app.chatimport.ChatImportFlowState?>(null)
    private var remoteChatsState by mutableStateOf<ai.zara.app.peer.RemoteChatsState?>(null)
    private var remoteChatsBusy by mutableStateOf(false)
    private var openedRemoteChat by mutableStateOf<ai.zara.app.peer.RemoteChatRecord?>(null)
    private var openedRemoteChatError by mutableStateOf<String?>(null)
    private lateinit var samsungHealthController: SamsungHealthUiController
    private var samsungHealthState by mutableStateOf(SamsungHealthUiState())
    private lateinit var healthGoalStore: HealthGoalStore
    private lateinit var healthOpenPgpRecipientStore: HealthOpenPgpRecipientStore
    private var healthOpenPgpRecipientCount by mutableStateOf(0)
    private var healthGoals by mutableStateOf(
        HealthGoalMetric.entries.map { HealthGoalTarget(it, it.defaultTarget) },
    )
    private val importHealthOpenPgpKey = registerForActivityResult(ActivityResultContracts.OpenDocument()) { uri ->
        if (uri == null) return@registerForActivityResult
        try {
            val key = contentResolver.openInputStream(uri)?.use { input ->
                input.readNBytes(HealthOpenPgpRecipientStore.MAX_KEY_BYTES + 1)
            } ?: error("The selected OpenPGP public key could not be opened")
            require(key.size <= HealthOpenPgpRecipientStore.MAX_KEY_BYTES) {
                "The selected OpenPGP public key is too large"
            }
            healthOpenPgpRecipientStore.add(key)
            healthOpenPgpRecipientCount = healthOpenPgpRecipientStore.load().size
            Toast.makeText(this, "Health OpenPGP recipient added", Toast.LENGTH_SHORT).show()
        } catch (_: Exception) {
            operationError = "Health OpenPGP public key could not be imported."
        }
    }

    private var localSpeechState by mutableStateOf(LocalTtsState(LocalTtsPhase.STOPPED))
    private var textTurnUiGeneration = 0L
    private var activeTextConversation: String? = null
    private val steeringQueue = SteeringQueue()
    private var steeringQueueEntries by mutableStateOf(emptyList<SteeringQueue.Entry>())
    private var activeTextProject: ProjectContext? = null
    private var approvalInputs by mutableStateOf(mapOf<String, String>())
    private var approvalInputsBusy by mutableStateOf(setOf<String>())
    private var expandedApprovalRuns by mutableStateOf(setOf<String>())
    private var decidedApprovalRuns by mutableStateOf(setOf<String>())
    private var approvalPolicies by mutableStateOf(mapOf<String, String>())
    private var fileModes by mutableStateOf(mapOf<String, String>())
    private var providerCatalogState by mutableStateOf<ApprovalReceipt.ProviderCatalog?>(null)
    private var providerBusy by mutableStateOf(false)
    private var conversationPinState by mutableStateOf<ApprovalReceipt.ConversationPinSnapshot?>(null)
    private var skillCatalogState by mutableStateOf<ApprovalReceipt.SkillCatalog?>(null)
    private var chatSkillsState by mutableStateOf<List<String>?>(null)
    private var chatModelBusy by mutableStateOf(false)
    private var chatSkillsBusy by mutableStateOf(false)
    private var allowedToolCounts by mutableStateOf(mapOf<String, Int>())
    private var contextUsage by mutableStateOf<ContextUsageSnapshot?>(null)
    private var contextCompactBusy by mutableStateOf(false)

    /** Issue #618 parity: the meter snapshots the runtime's active context only. */
    private fun primeContextUsage(remoteConversationId: String?) {
        contextUsage = null
        val conversationId = remoteConversationId ?: return
        if (runtimeState.server !is ServerConnection.Connected) return
        appSession.fetchContextUsage(conversationId).whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ContextReceipt.Usage)?.let { usage ->
                    applyContextUsageSnapshot(usage.snapshot)
                }
            }
        }
    }

    private fun applyContextUsageSnapshot(snapshot: ContextUsageSnapshot) {
        val conversationId = selectedRemoteConversationId()
        if (snapshot.activeConversationId.isNotEmpty() &&
            snapshot.activeConversationId != conversationId
        ) {
            contextUsage = null
            return
        }
        contextUsage = snapshot
    }

    private fun onToggleContextAutoCompact() {
        val current = contextUsage
        if (current?.compactionSupported != true) return
        val previous = current
        val next = !current.autoCompact
        contextUsage = current.copy(autoCompact = next)
        appSession.setContextAutoCompact(next).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                val applied = (receipt as? ContextReceipt.AutoCompact)?.snapshot
                if (error != null || applied == null) {
                    contextUsage = previous
                    operationError = error?.let(UiOperationFailure::summarize)
                        ?: "Auto-compaction toggle failed"
                } else {
                    applyContextUsageSnapshot(applied)
                }
            }
        }
    }

    private fun onCompactContext() {
        val conversationId = selectedRemoteConversationId() ?: return
        if (contextCompactBusy || contextUsage?.compactionSupported != true) return
        contextCompactBusy = true
        appSession.compactContext(conversationId).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                contextCompactBusy = false
                val applied = (receipt as? ContextReceipt.Compacted)?.snapshot
                if (error != null) {
                    operationError = UiOperationFailure.summarize(error)
                } else if (applied != null) {
                    applyContextUsageSnapshot(applied)
                }
            }
        }
    }

    private fun syncSteeringQueueEntries() {
        val conversationId = conversationState.selectedConversation?.id
        steeringQueueEntries = if (conversationId == null) {
            emptyList()
        } else {
            steeringQueue.entries(conversationId)
        }
    }

    // Desktop/android parity: approvals bar + per-chat permission scopes. -------

    private fun selectedRemoteConversationId(): String? =
        conversationState.selectedConversation?.remoteConversationId

    private fun approvalPolicyFor(conversationId: String?): String {
        if (conversationId == null) return "ask"
        return approvalPolicies[conversationId] ?: "ask"
    }

    private fun fileModeFor(conversationId: String?): String {
        if (conversationId == null) return "sandbox"
        return fileModes[conversationId] ?: "sandbox"
    }

    /** The tool runs the runtime is holding for a decision: Waiting commands of the open turn. */
    private fun derivePendingApprovals(state: ConversationState): List<ApprovalPrompt> {
        val conversation = state.selectedConversation ?: return emptyList()
        val activeTurn = conversation.turns.lastOrNull { it.success == null } ?: return emptyList()
        return activeTurn.activity.mapNotNull { block ->
            val command = block.kind as? TurnActivityBlock.Kind.Command ?: return@mapNotNull null
            if (command.state != TurnActivityBlock.CommandState.Waiting) return@mapNotNull null
            ApprovalPrompt(command.toolRunId, command.toolName, command.detail ?: "")
        }
    }

    private fun primeApprovalScope(remoteConversationId: String?) {
        val conversationId = remoteConversationId ?: return
        if (runtimeState.server !is ServerConnection.Connected) return
        appSession.fetchApprovalPolicy(conversationId).whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.Policy)?.let { policy ->
                    approvalPolicies = approvalPolicies + (conversationId to policy.policy)
                    allowedToolCounts = allowedToolCounts + (conversationId to policy.allowedTools.size)
                }
            }
        }
        appSession.fetchFileAccess(conversationId).whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.FileAccess)?.let { access ->
                    fileModes = fileModes + (conversationId to access.mode)
                }
            }
        }
    }

    private fun onApprovalExpand(prompt: ApprovalPrompt) {
        val wasExpanded = prompt.toolRunId in expandedApprovalRuns
        expandedApprovalRuns = if (wasExpanded) {
            expandedApprovalRuns - prompt.toolRunId
        } else {
            expandedApprovalRuns + prompt.toolRunId
        }
        if (wasExpanded || prompt.toolRunId in approvalInputs || prompt.toolRunId in approvalInputsBusy) return
        approvalInputsBusy = approvalInputsBusy + prompt.toolRunId
        appSession.fetchApprovalInputs(prompt.toolRunId).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                approvalInputsBusy = approvalInputsBusy - prompt.toolRunId
                val inputs = (receipt as? ApprovalReceipt.Inputs)?.inputs
                if (inputs != null) {
                    approvalInputs = approvalInputs + (prompt.toolRunId to inputs)
                } else if (error != null) {
                    operationError = UiOperationFailure.summarize(error)
                }
            }
        }
    }

    private fun onAllowOnce(prompt: ApprovalPrompt) {
        decidedApprovalRuns = decidedApprovalRuns + prompt.toolRunId
        appSession.approveTool(prompt.toolRunId).whenComplete { _, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                if (error != null) {
                    decidedApprovalRuns = decidedApprovalRuns - prompt.toolRunId
                    operationError = UiOperationFailure.summarize(error)
                }
            }
        }
    }

    private fun onAllowAlways(prompt: ApprovalPrompt) {
        val conversationId = selectedRemoteConversationId()
        if (conversationId == null) {
            operationError = "Always allow needs this chat saved on the runtime; try again after the reply completes"
            return
        }
        decidedApprovalRuns = decidedApprovalRuns + prompt.toolRunId
        appSession.allowToolAlways(conversationId, prompt.toolName, prompt.toolRunId).whenComplete { _, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                if (error != null) {
                    decidedApprovalRuns = decidedApprovalRuns - prompt.toolRunId
                    operationError = UiOperationFailure.summarize(error)
                }
            }
        }
    }

    private fun onApprovalPolicySelected(policy: String) {
        val conversationId = selectedRemoteConversationId()
        if (conversationId == null) {
            operationError = "Permissions apply once this chat exists on the runtime"
            return
        }
        val previousPolicy = approvalPolicies[conversationId] ?: "ask"
        approvalPolicies = approvalPolicies + (conversationId to policy)
        appSession.setApprovalPolicy(conversationId, policy).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                if (error != null) {
                    approvalPolicies = approvalPolicies + (conversationId to previousPolicy)
                    operationError = UiOperationFailure.summarize(error)
                } else {
                    (receipt as? ApprovalReceipt.Policy)?.let { policyReceipt ->
                        allowedToolCounts =
                            allowedToolCounts + (conversationId to policyReceipt.allowedTools.size)
                    }
                }
            }
        }
    }

    private fun primeProviderCatalog() {
        if (runtimeState.server !is ServerConnection.Connected) return
        appSession.providerCatalog().whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.ProviderCatalog)?.let { providerCatalogState = it }
            }
        }
    }

    private fun refreshProviderCatalog() {
        appSession.providerCatalog().whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.ProviderCatalog)?.let { providerCatalogState = it }
            }
        }
    }

    /** Per-chat pin snapshot mirror of the desktop Providers page picker. */
    private fun refreshConversationPin(conversationId: String?) {
        conversationPinState = null
        chatSkillsState = null
        if (conversationId == null) return
        if (runtimeState.server !is ServerConnection.Connected) return
        appSession.conversationPinFetch(conversationId).whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.ConversationPinSnapshot)?.let { snapshot ->
                    if (snapshot.conversationId == conversationId) conversationPinState = snapshot
                }
            }
        }
    }

    private fun refreshSkillCatalog() {
        if (runtimeState.server !is ServerConnection.Connected) return
        appSession.skillCatalog().whenComplete { receipt, _ ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                (receipt as? ApprovalReceipt.SkillCatalog)?.let { skillCatalogState = it }
            }
        }
    }

    private fun onChatModelPinned(provider: String, model: String?) {
        val conversationId = selectedRemoteConversationId()
        if (conversationId == null) {
            operationError = "Model pinning applies once this chat exists on the runtime"
            return
        }
        if (runtimeState.server !is ServerConnection.Connected) {
            operationError = "Model pinning needs a connected remote runtime"
            return
        }
        val previous = conversationPinState
        conversationPinState = previous?.copy(provider = provider, model = model ?: "")
        chatModelBusy = true
        appSession.conversationPin(conversationId, provider, model).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                chatModelBusy = false
                if (error != null) {
                    conversationPinState = previous
                    operationError = UiOperationFailure.summarize(error)
                    return@runOnUiThread
                }
                (receipt as? ApprovalReceipt.ConversationPin)?.let { pin ->
                    if (pin.applied) {
                        conversationPinState = ApprovalReceipt.ConversationPinSnapshot(
                            requestId = pin.requestId,
                            conversationId = pin.conversationId,
                            provider = pin.provider,
                            model = pin.model,
                            endpoint = pin.endpoint,
                            keySource = pin.keySource,
                        )
                    } else {
                        conversationPinState = previous
                        operationError = pin.error.ifBlank { "Cannot pin ${pin.provider}" }
                    }
                }
            }
        }
    }

    private fun onChatSkillsSelected(skills: List<String>?) {
        val conversationId = selectedRemoteConversationId()
        if (conversationId == null) {
            operationError = "Skill selection applies once this chat exists on the runtime"
            return
        }
        if (runtimeState.server !is ServerConnection.Connected) {
            operationError = "Skill selection needs a connected remote runtime"
            return
        }
        val previous = skillCatalogState
        chatSkillsBusy = true
        appSession.conversationSkills(conversationId, skills).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                chatSkillsBusy = false
                if (error != null) {
                    skillCatalogState = previous
                    operationError = UiOperationFailure.summarize(error)
                    return@runOnUiThread
                }
                (receipt as? ApprovalReceipt.ConversationSkills)?.let { selection ->
                    if (selection.applied) {
                        chatSkillsState = selection.skills.ifEmpty { null }
                    } else {
                        operationError = selection.error.ifBlank { "Cannot scope skills" }
                    }
                }
            }
        }
    }

    private fun onProviderSelected(provider: String, model: String?) {
        if (runtimeState.server !is ServerConnection.Connected) {
            operationError = "Provider switching needs a connected remote runtime"
            return
        }
        val previous = providerCatalogState
        val fallbackModel = previous?.providers
            ?.firstOrNull { it.id == provider }
            ?.models
            ?.firstOrNull()
        providerCatalogState = previous?.copy(
            activeProvider = provider,
            activeModel = model ?: fallbackModel,
        )
        providerBusy = true
        appSession.providerSelect(provider, model).whenComplete { receipt, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                providerBusy = false
                if (error != null) {
                    providerCatalogState = previous
                    operationError = UiOperationFailure.summarize(error)
                    return@runOnUiThread
                }
                (receipt as? ApprovalReceipt.ProviderSelection)?.let { selection ->
                    if (selection.applied) {
                        providerCatalogState = providerCatalogState?.copy(
                            activeProvider = selection.provider,
                            activeModel = selection.model.ifBlank { null },
                        )
                        refreshProviderCatalog()
                    } else {
                        providerCatalogState = previous
                        operationError = selection.error.ifBlank {
                            "Cannot switch to ${selection.provider}"
                        }
                    }
                }
            }
        }
    }

    private fun onFileModeSelected(mode: String) {
        val conversationId = selectedRemoteConversationId()
        if (conversationId == null) {
            operationError = "File access applies once this chat exists on the runtime"
            return
        }
        val previousMode = fileModes[conversationId] ?: "sandbox"
        fileModes = fileModes + (conversationId to mode)
        appSession.setFileAccess(conversationId, mode).whenComplete { _, error ->
            runOnUiThread {
                if (isDestroyed) return@runOnUiThread
                if (error != null) {
                    fileModes = fileModes + (conversationId to previousMode)
                    operationError = UiOperationFailure.summarize(error)
                }
            }
        }
    }
    private var localCompanionStatus by mutableStateOf("not installed")
    private var localCompanionTrusted by mutableStateOf(false)
    private var localSpeechUiGeneration = 0L
    private var localAiState by mutableStateOf(LocalAiState())
    private var localModels by mutableStateOf<List<LocalModelSpec>>(emptyList())
    private var localModelBusy by mutableStateOf(false)
    private var pendingLocalModelImport: LocalModelImportRequest? = null

    private data class LocalModelImportRequest(
        val id: String,
        val version: String,
        val quantization: LocalModelQuantization,
        val maxContextTokens: Int,
        val backend: LocalModelBackend,
    )

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        appSession = (application as ZaraApplication).appSession
        boxInventory = BoxInventory(File(applicationContext.noBackupFilesDir, "zara/box-inventory.bin"))
        boxTunnels = BoxTunnelRegistry()
        refreshBoxes()
        localVoiceController = LocalAssistantVoiceController(            applicationContext,
            appSession,
            localVoiceFence,
        ) { status ->
            runOnUiThread {
                localVoiceStatus = status
                localVoiceActive =
                    status.startsWith("Listening") || status.startsWith("Heard:")
                onVoiceLoopEvent(VoiceLoopEvents.fromLocalStatus(status))
            }
        }
        dictationController = DictationController(AndroidSpeechDictationEngine {
            if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.S &&
                SpeechRecognizer.isOnDeviceRecognitionAvailable(applicationContext)
            ) {
                SpeechRecognizer.createOnDeviceSpeechRecognizer(applicationContext)
            } else {
                SpeechRecognizer.createSpeechRecognizer(applicationContext)
            }
        }, onActiveChanged = { dictationActive = it })
        samsungHealthController = SamsungHealthUiController(
            plugin = (application as ZaraApplication).samsungHealthPlugin,
            publish = { state -> runOnUiThread { samsungHealthState = state } },
        )
        samsungHealthState = samsungHealthController.state()
        healthGoalStore = HealthGoalStore.create(applicationContext)
        healthOpenPgpRecipientStore = HealthOpenPgpRecipientStore.create(applicationContext)
        try {
            healthGoals = healthGoalStore.loadOrDefaults()
            healthOpenPgpRecipientCount = healthOpenPgpRecipientStore.load().size
        } catch (error: Exception) {
            operationError = "Health goals are locked or corrupt."
        }
        pairingCoordinator = AndroidPairingCoordinator(applicationContext, appSession)
        val updateManager = (application as ZaraApplication).updateManager
        val changelogSeenStore = ChangelogSeenStore(this)
        val currentChangelog = Changelog.load(this, BuildConfig.VERSION_NAME)
        var showCurrentChangelog by mutableStateOf(
            changelogSeenStore.shouldShow(BuildConfig.VERSION_NAME, currentChangelog)
        )
        microphonePermissionGranted = hasMicrophonePermission()
        voiceState = appSession.voiceState()
        enrollmentPublicKey = appSession.enrollmentPublicKeyZ85()
        pinnedServerPublicKey = appSession.pinnedServerPublicKeyZ85()

        runtimeState = appSession.state()
        var voiceStreamState by mutableStateOf(appSession.voiceStreamState())
        var voiceStreamFailure by mutableStateOf(appSession.voiceStreamFailure())
        var localServerState by mutableStateOf(appSession.localServerState())
        var cloudModelState by mutableStateOf(appSession.cloudModelState())
        var cloudModelBusy by mutableStateOf(false)
        var remoteBudgets by mutableStateOf(appSession.remoteBudgetSettings())
        var prologSources by mutableStateOf(appSession.prologSources())
        var prologQueryResult by mutableStateOf<ai.zara.app.runtime.LocalQueryResult?>(null)
        var updateState by mutableStateOf(updateManager.state())
        val themePreferenceStore = ThemePreferenceStore(File(filesDir, "theme.bin"))
        var selectedTheme by mutableStateOf(themePreferenceStore.load())
        val runtimeModeStore = RuntimeModePreferenceStore(File(filesDir, "runtime-mode.bin"))
        voiceLoopPreferences = VoiceLoopPreferenceStore(File(filesDir, "voice-loop.bin"))
        onVoiceLoopEvent(VoiceLoopEvent.SetHandsFree(voiceLoopPreferences.loadHandsFree()))
        runtimeMode = runtimeModeStore.load()
        val embeddingPreferenceStore = LocalEmbeddingPreferenceStore.create(applicationContext)
        val embeddingPreferenceLoad = embeddingPreferenceStore.load()
        var localEmbedding by mutableStateOf(embeddingPreferenceLoad.configuration)
        embeddingPreferenceLoad.warning?.let { operationError = it }
        val projectStore = ProjectContextStore(File(filesDir, "projects.bin"))
        var projectState by mutableStateOf(projectStore.state())
        conversationStore = ConversationStore(File(filesDir, "conversations.bin"))
        conversationState = conversationStore.state()
        val executionPolicyController = ConversationExecutionPolicyController(
            store = ConversationExecutionPolicyStore(
                File(filesDir, "conversation-execution-policy.bin"),
            ),
            pureSymbolicSubmit = AndroidPureSymbolicConversationFactory.create(appSession)::submit,
        )
        if (conversationState.loadFailure == null && conversationState.selectedConversation == null) {
            try {
                conversationStore.create(projectState.selectedProjectId)
                conversationState = conversationStore.state()
            } catch (error: Exception) {
                operationError = UiOperationFailure.summarize(error)
            }
        }
        appSession.setRuntimeMode(runtimeMode)

        val assistantRoleRequest = registerForActivityResult(
            ActivityResultContracts.StartActivityForResult()
        ) {
            operationBusy = false
            try {
                appSession.completeAssistantRoleRequest()
            } catch (error: Exception) {
                operationError = UiOperationFailure.summarize(error)
            }
        }

        val localModelPicker = registerForActivityResult(
            ActivityResultContracts.OpenDocument()
        ) { uri ->
            val request = pendingLocalModelImport
            pendingLocalModelImport = null
            if (uri == null || request == null) return@registerForActivityResult

            operationError = null
            localModelBusy = true
            runCatching {
                contentResolver.takePersistableUriPermission(
                    uri,
                    Intent.FLAG_GRANT_READ_URI_PERMISSION,
                )
            }
            CompletableFuture.supplyAsync {
                val source = contentResolver.openInputStream(uri)
                    ?: error("Selected local model could not be opened")
                sha256(source)
            }.thenCompose { digest ->
                val metadata = LocalModelMetadata(
                    id = request.id,
                    version = request.version,
                    quantization = request.quantization,
                    sha256 = digest,
                    maxContextTokens = request.maxContextTokens,
                    backend = request.backend,
                )
                appSession.installLocalModel(uri, metadata)
            }.whenComplete { _, error ->
                runOnUiThread {
                    localModelBusy = false
                    operationError = error?.let(UiOperationFailure::summarize)
                    refreshLocalModels()
                }
            }
        }

        // Chat-history import (issue #539): SAF pick, persistable read
        // permission for the session, then the session streams the archive
        // through the content resolver — the archive is never copied into
        // app storage and the activity never buffers its bytes.
        val importArchivePicker = registerForActivityResult(
            ActivityResultContracts.OpenDocument()
        ) { uri ->
            if (uri == null) return@registerForActivityResult
            runCatching {
                contentResolver.takePersistableUriPermission(
                    uri,
                    Intent.FLAG_GRANT_READ_URI_PERMISSION,
                )
            }
            var displayName = uri.lastPathSegment ?: "chat-export"
            var sizeBytes: Long? = null
            contentResolver.query(
                uri,
                arrayOf(android.provider.OpenableColumns.DISPLAY_NAME, android.provider.OpenableColumns.SIZE),
                null,
                null,
                null,
            )?.use { cursor ->
                if (cursor.moveToFirst()) {
                    cursor.getString(0)?.let { displayName = it }
                    if (!cursor.isNull(1)) sizeBytes = cursor.getLong(1)
                }
            }
            appSession.pickChatImportArchive(uri.toString(), displayName, sizeBytes)
        }

        appSession.setStateObserver { state ->
            runOnUiThread { runtimeState = state }
        }
        appSession.setChatImportObserver { state ->
            runOnUiThread { if (!isDestroyed) chatImportState = state }
        }
        appSession.setVoiceStreamObserver { streamState, failure ->
            runOnUiThread {
                VoiceLoopEvents.fromStreamTransition(voiceStreamState, streamState, failure).forEach(::onVoiceLoopEvent)
                voiceStreamState = streamState
                voiceStreamFailure = failure
            }
        }
        appSession.setLocalServerObserver { state ->
            runOnUiThread { localServerState = state }
        }
        updateManager.setObserver { state ->
            runOnUiThread { updateState = state }
        }
        appSession.assessAssistantRole()
        refreshLocalModels()
        samsungHealthController.refresh()

        setContent {
            val systemDark = isSystemInDarkTheme()
            val resolvedSystemBarDark = when (selectedTheme) {
                ZaraTheme.System -> systemDark
                ZaraTheme.Light -> false
                else -> true
            }
            SideEffect {
                val style = if (resolvedSystemBarDark) {
                    SystemBarStyle.dark(Color.TRANSPARENT)
                } else {
                    SystemBarStyle.light(Color.TRANSPARENT, Color.TRANSPARENT)
                }
                enableEdgeToEdge(statusBarStyle = style, navigationBarStyle = style)
            }
            // Declared before submitChatText so the turn completion paths can
            // drain; rebound to the real drain below, before the UI can submit.
            var drainSteeringQueue: (String, ConversationRecord?, ProjectContext?) -> Unit = { _, _, _ -> }

            fun submitChatText(text: String, conversation: ConversationRecord, project: ProjectContext?, regenerateOfTurn: String? = null) {

                    operationError = null
                    operationBusy = true
                    val conversationId = conversation.id
                    activeTextProject = project
                    val runtimeModeAtSubmit = runtimeMode.name.lowercase()
                    val localRequestId = java.util.UUID.randomUUID().toString()
                    try {
                        appSession.recordChatBreadcrumb("chat.turn.begin", conversationId)
                        val turnUiToken = ++textTurnUiGeneration
                        activeTextConversation = conversationId
                        conversationState = conversationStore.beginTurn(conversationId, text)
                        val expectedTurns = conversationState.conversation(conversationId)!!.turns.size
                        val streamingText = StringBuilder()
                        val updateStreamingState: (String, List<TurnActivityBlock>) -> Unit = { text, activity ->
                            runOnUiThread {
                                if (!isDestroyed && turnUiToken == textTurnUiGeneration && operationBusy) {
                                    conversationState = conversationStore.state().withStreamingReply(
                                        conversationId, expectedTurns, text, activity)
                                }
                            }
                        }
                        val onModelText: (String) -> Unit = { chunk ->
                            runOnUiThread {
                                if (!isDestroyed && turnUiToken == textTurnUiGeneration && operationBusy) {
                                    if (streamingText.length + chunk.length <= 65_536) streamingText.append(chunk)
                                    updateStreamingState(streamingText.toString(), emptyList())
                                }
                            }
                        }
                        val onTurnStream: (String, List<TurnActivityBlock>) -> Unit = { text, activity ->
                            runOnUiThread {
                                if (!isDestroyed && turnUiToken == textTurnUiGeneration && operationBusy) {
                                    if (text.length <= 65_536) streamingText.replace(0, streamingText.length, text)
                                    updateStreamingState(text, activity)
                                }
                            }
                        }
                        val requestedPolicy = when (text.trim().lowercase()) {
                            "/symbolic on" -> ConversationExecutionPolicy.PURE_SYMBOLIC
                            "/symbolic off" -> ConversationExecutionPolicy.STANDARD
                            else -> null
                        }
                        if (requestedPolicy != null) {
                            executionPolicyController.select(requestedPolicy)
                            val enabled = requestedPolicy == ConversationExecutionPolicy.PURE_SYMBOLIC
                            conversationState = conversationStore.completeTurn(
                                conversationId = conversationId,
                                assistantText = if (enabled) {
                                    "Pure symbolic mode enabled. max_model_calls=0 and max_provider_calls=0."
                                } else {
                                    "Pure symbolic mode disabled. Standard execution policy restored."
                                },
                                success = true,
                                remoteConversationId = null,
                            )
                            operationBusy = false
                            drainSteeringQueue(conversationId, conversation, project)
                        } else {
                            val future = executionPolicyController.submit(
                                text = text,
                                conversationId = conversation.localConversationId,
                                standardTurn = {
                                    if (project == null) {
                                        appSession.submitText(
                                            text = text,
                                            localConversationId = conversation.localConversationId,
                                            cloudHistory = checkNotNull(conversationStore.state().conversation(conversationId)).cloudModelHistory(),
                                            onText = onModelText,
                                            onTurnStream = onTurnStream,
                                            remoteConversationId = conversation.remoteConversationId,
                                            regenerateOfTurn = regenerateOfTurn,
                                        )
                                    } else {
                                        appSession.submitProjectText(
                                            text = text,
                                            projectId = project.id,
                                            conversationId = conversation.remoteConversationId,
                                            localConversationId = conversation.localConversationId,
                                            cloudHistory = checkNotNull(conversationStore.state().conversation(conversationId)).cloudModelHistory(),
                                            onText = onModelText,
                                            onTurnStream = onTurnStream,
                                        )
                                    }
                                },
                            )
                            future.whenComplete { result, error ->
                                val capturedErrorDetails = when {
                                    error != null -> appSession.captureChatError(
                                        error, conversation.localConversationId, null, runtimeModeAtSubmit,
                                        requestId = localRequestId,
                                    )
                                    result?.success == false -> result.errorDetails ?: appSession.captureChatError(
                                        null, conversation.localConversationId, result.turnId, runtimeModeAtSubmit,
                                        requestId = localRequestId,
                                    )
                                    else -> null
                                }
                                runOnUiThread {
                                    if (isDestroyed || turnUiToken != textTurnUiGeneration) return@runOnUiThread
                                    operationBusy = false
                                    activeTextConversation = null
                                    activeTextProject = null
                                    if (error != null) {
                                        recordTurnFailure(conversationId, error, capturedErrorDetails)
                                    } else if (result != null) {
                                        turnFailure = null
                                        val remoteConversationId = result.conversationId
                                            ?.takeUnless { it.startsWith("local-") }
                                        try {
                                            conversationState = conversationStore.completeTurn(
                                                conversationId = conversationId,
                                                assistantText = result.text,
                                                success = result.success,
                                                errorDetails = capturedErrorDetails,
                                                remoteConversationId = remoteConversationId,
                                                activity = result.activity,
                                            )
                                            if (project != null && remoteConversationId != null &&
                                                projectState.loadFailure == null
                                            ) {
                                                projectState = projectStore.bindConversation(
                                                    project.id,
                                                    remoteConversationId,
                                                )
                                            }
                                        } catch (storeError: Exception) {
                                            operationError = UiOperationFailure.summarize(storeError)
                                        }
                                    }
                                    primeContextUsage(selectedRemoteConversationId())
                                    drainSteeringQueue(conversationId, conversation, project)
                                }
                            }
                        }
                    } catch (error: Exception) {
                        operationBusy = false
                        recordTurnFailure(conversationId, error)
                        drainSteeringQueue(conversationId, conversation, project)
                    }
            }

            drainSteeringQueue = { conversationId, conversation, project ->
                val next = steeringQueue.drainFirst(conversationId)
                if (next != null) {
                    val record = conversation ?: conversationStore.state().conversation(conversationId)
                    if (record != null) {
                        syncSteeringQueueEntries()
                        submitChatText(next.text, record, project)
                    }
                }
            }

            fun cancelActiveTextReply() {
                textTurnUiGeneration += 1
                appSession.cancelModelReply()
                val cancelledConversation = activeTextConversation
                val cancelledProject = activeTextProject
                activeTextConversation?.let { id ->
                    conversationState = conversationStore.failTurn(id, "Reply stopped.")
                }
                activeTextConversation = null
                activeTextProject = null
                operationBusy = false
                if (cancelledConversation != null) {
                    drainSteeringQueue(cancelledConversation, null, cancelledProject)
                }
            }

            val currentRemoteConversationId = conversationState.selectedConversation?.remoteConversationId
            val permissionsAvailable = runtimeState.server is ServerConnection.Connected &&
                currentRemoteConversationId != null
            LaunchedEffect(currentRemoteConversationId, runtimeState.sessionId) {
                primeApprovalScope(currentRemoteConversationId)
                primeContextUsage(currentRemoteConversationId)
                primeProviderCatalog()
                refreshConversationPin(currentRemoteConversationId)
                refreshSkillCatalog()
            }

            ZaraApp(
                runtimeState = runtimeState,
                sourceSha = BuildConfig.SOURCE_SHA,
                enrollmentPublicKey = enrollmentPublicKey,
                pinnedServerPublicKey = pinnedServerPublicKey,
                conversationState = conversationState,
                operationError = operationError,
                operationBusy = operationBusy,
                microphonePermissionGranted = microphonePermissionGranted,
                voiceState = voiceState,
                voiceStreamState = voiceStreamState,
                voiceStreamFailure = voiceStreamFailure,
                voiceLoopState = voiceLoopState,
                voiceLoopTranscript = voiceLoopTranscript,
                voiceLoopError = voiceLoopError,
                voiceLoopHandsFree = voiceLoopHandsFree,
                dictating = dictationActive,
                dictationDraft = dictationDraft,
                voiceRendererId = voiceRendererId,
                onQueryVoiceRenderer = ::queryVoiceRenderer,
                symbolicMode = symbolicMode,
                onToggleSymbolicMode = {
                    val next = !symbolicMode
                    symbolicMode = next
                    executionPolicyController.select(
                        if (next) ConversationExecutionPolicy.PURE_SYMBOLIC else ConversationExecutionPolicy.STANDARD,
                    )
                },
                onToggleVoiceHandsFree = { enabled ->
                    onVoiceLoopEvent(VoiceLoopEvent.SetHandsFree(enabled))
                    try {
                        voiceLoopPreferences.saveHandsFree(enabled)
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onVoiceOrbTap = ::onVoiceOrbTap,
                onMicToggle = ::onDictationToggle,
                selectedTheme = selectedTheme,
                localServerState = localServerState,
                prologSources = prologSources,
                prologQueryResult = prologQueryResult,
                updateState = updateState,
                changelogVersion = BuildConfig.VERSION_NAME,
                changelogText = currentChangelog,
                showChangelog = showCurrentChangelog,
                runtimeMode = runtimeMode,
                localEmbedding = localEmbedding,
                localSpeechState = localSpeechState,
                onCancelTextReply = { cancelActiveTextReply() },
                onSteerText = { text, conversation, project ->
                    operationError = null
                    try {
                        steeringQueue.enqueue(conversation.id, text)
                        syncSteeringQueueEntries()
                    } catch (error: IllegalArgumentException) {
                        operationError = error.message ?: "Message could not be queued"
                    }
                },
                onRemoveSteering = { entryId ->
                    val conversationId = conversationState.selectedConversation?.id
                    if (conversationId != null && steeringQueue.remove(conversationId, entryId)) {
                        syncSteeringQueueEntries()
                    }
                },
                onSendSteeringNow = { entryId ->
                    val conversationId = conversationState.selectedConversation?.id
                    if (conversationId != null && steeringQueue.prioritize(conversationId, entryId)) {
                        syncSteeringQueueEntries()
                        if (operationBusy) {
                            cancelActiveTextReply()
                        } else {
                            drainSteeringQueue(conversationId, null, null)
                        }
                    }
                },
                onTestLocalSpeech = {
                    localSpeechState = localSpeechState.copy(phase = LocalTtsPhase.SPEAKING, failure = null)
                    onVoiceLoopEvent(VoiceLoopEvent.ReplyStarted)
                    appSession.speakLocal("Zara offline speech is working on this device.").whenComplete { _, _ ->
                        appSession.localTtsState().whenComplete { state, _ ->
                            runOnUiThread {
                                if (!isDestroyed && state != null) localSpeechState = state
                                onVoiceLoopEvent(VoiceLoopEvents.fromTtsPhase(state?.phase ?: LocalTtsPhase.STOPPED))
                            }
                        }
                    }
                },
                onStopLocalSpeech = {
                    appSession.stopLocalSpeech()
                    refreshLocalSpeech()
                },
                onRefreshLocalSpeech = { refreshLocalSpeech() },
                onInstallSpeechVoices = {
                    openSpeechSetup(Intent(TextToSpeech.Engine.ACTION_INSTALL_TTS_DATA))
                },
                onOpenSpeechSettings = { openSpeechSetup(Intent("com.android.settings.TTS_SETTINGS")) },
                localCompanionStatus = localCompanionStatus,
                localCompanionTrusted = localCompanionTrusted,
                onOpenLocalCompanion = {
                    refreshLocalCompanion()
                    if (localCompanionTrusted) {
                        packageManager.getLaunchIntentForPackage(LOCAL_COMPANION_PACKAGE)?.let(::startActivity)
                    }
                },
                localAiState = localAiState,
                localModels = localModels,
                localModelBusy = localModelBusy,
                onCheckCloudConnection = {
                    cloudModelBusy = true
                    appSession.checkCloudModelConnection().whenComplete { state, error ->
                        runOnUiThread {
                            if (!isDestroyed) {
                                cloudModelBusy = false
                                cloudModelState = state ?: appSession.cloudModelState()
                                operationError = error?.let(UiOperationFailure::summarize)
                            }
                        }
                    }
                },
                cloudModelState = cloudModelState,
                cloudModelBusy = cloudModelBusy,
                projectState = projectState,
                pluginCatalogState = pluginCatalogState,
                pluginCatalogBusy = pluginCatalogBusy,
                remoteChatsState = remoteChatsState,
                remoteChatsBusy = remoteChatsBusy,
                openedRemoteChat = openedRemoteChat,
                openedRemoteChatError = openedRemoteChatError,
                onRefreshRemoteChats = { refreshRemoteChats() },
                onOpenRemoteChat = { conversationId -> openRemoteChat(conversationId) },
                pendingApprovals = derivePendingApprovals(conversationState),
                permissionsAvailable = permissionsAvailable,
                approvalPolicy = approvalPolicyFor(currentRemoteConversationId),
                fileMode = fileModeFor(currentRemoteConversationId),
                allowedToolCount = allowedToolCounts[currentRemoteConversationId] ?: 0,
                onApprovalExpand = ::onApprovalExpand,
                onAllowOnce = ::onAllowOnce,
                onAllowAlways = ::onAllowAlways,
                onApprovalPolicySelected = ::onApprovalPolicySelected,
                onFileModeSelected = ::onFileModeSelected,
                contextUsage = contextUsage,
                contextCompactBusy = contextCompactBusy,
                onToggleContextAutoCompact = ::onToggleContextAutoCompact,
                onCompactContext = ::onCompactContext,
                providerCatalog = providerCatalogState,
                providerBusy = providerBusy,
                providerLocalModel = localAiState.model?.id,
                onProviderSelected = ::onProviderSelected,
                conversationPin = conversationPinState,
                skillCatalog = skillCatalogState,
                chatSkills = chatSkillsState,
                chatModelBusy = chatModelBusy,
                chatSkillsBusy = chatSkillsBusy,
                onChatModelPinned = ::onChatModelPinned,
                onChatSkillsSelected = ::onChatSkillsSelected,
                onRefreshPluginCatalog = { refreshPluginCatalog() },
                chatImportState = chatImportState,
                onChatImportPickArchive = {
                    importArchivePicker.launch(
                        arrayOf(
                            "application/zip",
                            "application/x-zip-compressed",
                            "application/octet-stream",
                            "application/gzip",
                            "application/json",
                        ),
                    )
                },
                onChatImportAction = { intent -> appSession.onChatImportIntent(intent) },
                onChatImportStart = { appSession.startChatImport() },
                onChatImportConfirmForget = { appSession.confirmChatImportForget() },
                healthState = samsungHealthState,
                healthGoals = healthGoals,
                healthGpgRecipientCount = healthOpenPgpRecipientCount,
                onSelectTheme = { theme ->
                    selectedTheme = theme
                    themePreferenceStore.save(theme)
                },
                onSelectRuntimeMode = { mode ->
                    runtimeMode = mode
                    runtimeModeStore.save(mode)
                    appSession.setRuntimeMode(mode)
                },
                onSetLocalEmbeddingEnabled = { enabled ->
                    operationError = null
                    val nextEmbedding = localEmbedding.copy(enabled = enabled)
                    when (val result = embeddingPreferenceStore.save(nextEmbedding)) {
                        LocalEmbeddingPreferenceSaveResult.Saved -> localEmbedding = nextEmbedding
                        is LocalEmbeddingPreferenceSaveResult.Failed -> {
                            operationError = result.message
                        }
                    }
                },
                onImportLocalModel = { id, version, quantization, maxContextTokens, backend ->
                    pendingLocalModelImport = LocalModelImportRequest(
                        id = id,
                        version = version,
                        quantization = quantization,
                        maxContextTokens = maxContextTokens,
                        backend = backend,
                    )
                    localModelPicker.launch(arrayOf("*/*"))
                },
                onSelectLocalModel = { id, version ->
                    operationError = null
                    localModelBusy = true
                    appSession.selectLocalModel(id, version).whenComplete { _, error ->
                        runOnUiThread {
                            localModelBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            refreshLocalModels()
                        }
                    }
                },
                onUnloadLocalModel = {
                    operationError = null
                    localModelBusy = true
                    appSession.unloadLocalModel().whenComplete { _, error ->
                        runOnUiThread {
                            localModelBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            refreshLocalModels()
                        }
                    }
                },
                onConfigureCloudModel = { config, apiKey ->
                    operationError = null
                    cloudModelBusy = true
                    CompletableFuture.supplyAsync {
                        appSession.configureCloudModel(config, apiKey)
                    }.whenComplete { state, error ->
                        runOnUiThread {
                            cloudModelBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (state != null) cloudModelState = state
                        }
                    }
                },
                onClearCloudModelApiKey = {
                    operationError = null
                    cloudModelBusy = true
                    CompletableFuture.supplyAsync {
                        appSession.clearCloudModelApiKey()
                    }.whenComplete { state, error ->
                        runOnUiThread {
                            cloudModelBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (state != null) cloudModelState = state
                        }
                    }
                },
                remoteBudgets = remoteBudgets,
                onSaveRemoteBudgets = { requestMillis, turnMillis ->
                    operationError = null
                    try {
                        remoteBudgets = appSession.updateRemoteBudgetSettings(requestMillis, turnMillis)
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onCreateIdentity = {
                    operationError = null
                    try {
                        enrollmentPublicKey = appSession.createIdentity()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onPinServer = { publicKey ->
                    operationError = null
                    try {
                        appSession.pinServer(publicKey)
                        enrollmentPublicKey = appSession.enrollmentPublicKeyZ85()
                        pinnedServerPublicKey = appSession.pinnedServerPublicKeyZ85()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onReplaceServerPin = { publicKey ->
                    operationError = null
                    try {
                        appSession.replaceServerPin(publicKey)
                        pinnedServerPublicKey = appSession.pinnedServerPublicKeyZ85()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onConnect = { endpoint ->
                    operationError = null
                    operationBusy = true
                    try {
                        appSession.connect(endpoint).whenComplete { _, error ->
                            runOnUiThread {
                                operationBusy = false
                                operationError = error?.let(UiOperationFailure::summarize)
                            }
                        }
                    } catch (error: Exception) {
                        operationBusy = false
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onScanPairingQr = ::scanPairingQr,
                boxes = boxes,
                activeBoxName = activeBoxName,
                onAddBox = { entry ->
                    operationError = null
                    try {
                        boxInventory.add(entry)
                        refreshBoxes()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onRemoveBox = { name ->
                    operationError = null
                    try {
                        boxTunnels.stop(name)
                        boxInventory.remove(name)
                        refreshBoxes()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onConnectBox = ::connectBox,
                onDisconnectBox = { name ->
                    operationError = null
                    try {
                        boxTunnels.stop(name)
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                    refreshBoxes()
                },
                onNewConversation = {
                    operationError = null
                    try {
                        conversationStore.create()
                        conversationState = conversationStore.state()
                        if (projectState.loadFailure == null) {
                            projectState = projectStore.select(null)
                        }
                        syncSteeringQueueEntries()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onSelectConversation = { conversationId ->
                    operationError = null
                    try {
                        conversationState = conversationStore.select(conversationId)
                        if (projectState.loadFailure == null) {
                            projectState = projectStore.select(
                                conversationState.selectedConversation?.projectId,
                            )
                        }
                        syncSteeringQueueEntries()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onToggleConversationPinned = { conversationId, pinned ->
                    operationError = null
                    try {
                        conversationState = conversationStore.setPinned(conversationId, pinned)
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onRenameConversation = { conversationId, title ->
                    operationError = null
                    try {
                        conversationState = conversationStore.rename(conversationId, title)
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onMoveConversationToProject = { conversationId, projectId ->
                    operationError = null
                    try {
                        if (projectId != null) {
                            require(projectState.project(projectId) != null) { "Unknown project: $projectId" }
                        }
                        conversationState = conversationStore.moveToProject(conversationId, projectId)
                        if (conversationState.selectedConversationId == conversationId &&
                            projectState.loadFailure == null
                        ) {
                            projectState = projectStore.select(projectId)
                        }
                        syncSteeringQueueEntries()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onOpenProjectChat = { projectId, conversationId ->
                    operationError = null
                    try {
                        require(projectState.project(projectId) != null) { "Unknown project: $projectId" }
                        projectState = projectStore.select(projectId)
                        if (conversationId != null && conversationStore.state().conversation(conversationId) != null) {
                            conversationState = conversationStore.select(conversationId)
                        }
                        syncSteeringQueueEntries()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onSendText = { text, conversation, project -> submitChatText(text, conversation, project) },
                onCreateProject = { name ->
                    operationError = null
                    try {
                        val created = projectStore.create(name)
                        projectState = projectStore.select(created.id)
                        conversationState.selectedConversation?.let { conversation ->
                            conversationState = conversationStore.moveToProject(
                                conversation.id,
                                created.id,
                            )
                        }
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onSelectProject = { projectId ->
                    operationError = null
                    try {
                        projectState = projectStore.select(projectId)
                        conversationState.selectedConversation?.let { conversation ->
                            conversationState = conversationStore.moveToProject(
                                conversation.id,
                                projectId,
                            )
                        }
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onRefreshHealth = { samsungHealthController.refresh() },
                onSetHealthGoal = { goal ->
                    val next = HealthGoalMetric.entries.map { metric ->
                        if (metric == goal.metric) goal else healthGoals.first { it.metric == metric }
                    }
                    try {
                        healthGoalStore.save(next)
                        healthGoals = next
                    } catch (error: Exception) {
                        operationError = "Health goal could not be secured."
                    }
                },
                onImportHealthGpgKey = {
                    importHealthOpenPgpKey.launch(arrayOf("application/pgp-keys", "application/octet-stream", "text/plain"))
                },
                onExportHealthGpg = ::shareEncryptedHealthExport,
                onRequestHealthPermission = { metric: SamsungHealthMetric ->
                    samsungHealthController.requestPermissions(this, setOf(metric))
                },
                onReadHealth = { metric: SamsungHealthMetric -> samsungHealthController.read(metric) },
                onRequestMicrophonePermission = {
                    operationError = null
                    microphonePermission.launch(Manifest.permission.RECORD_AUDIO)
                },
                onRequestAssistantRole = {
                    operationError = null
                    val intent = appSession.assistantRoleRequestIntent()
                    if (intent == null) {
                        appSession.assessAssistantRole()
                    } else {
                        operationBusy = true
                        assistantRoleRequest.launch(intent)
                    }
                },
                onStartVoice = ::onStartVoiceInternal,
                onStopVoice = ::onStopVoiceInternal,
                onCancelVoice = {
                    operationError = null
                    onVoiceLoopEvent(VoiceLoopEvent.Cancel)
                    if (localVoiceActive) {
                        localVoiceController.cancel()
                        localVoiceActive = false
                    } else {
                        operationBusy = true
                        appSession.cancelPushToTalk().whenComplete { _, error ->
                            runOnUiThread {
                                operationBusy = false
                                operationError = error?.let(UiOperationFailure::summarize)
                                voiceState = appSession.voiceState()
                            }
                        }
                    }
                },
                onSavePrologSource = { name, source ->
                    operationError = null
                    operationBusy = true
                    appSession.savePrologSource(name, source).whenComplete { _, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (error == null) prologSources = appSession.prologSources()
                        }
                    }
                },
                onReloadLocalServer = {
                    operationError = null
                    operationBusy = true
                    appSession.reloadLocalServer().whenComplete { _, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                        }
                    }
                },
                onRunPrologQuery = { query ->
                    operationError = null
                    operationBusy = true
                    appSession.queryLocalProlog(query).whenComplete { result, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (result != null) prologQueryResult = result
                        }
                    }
                },
                onRenamePrologSource = { from, to ->
                    operationError = null
                    operationBusy = true
                    appSession.renamePrologSource(from, to).whenComplete { result, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (result != null) prologSources = result
                        }
                    }
                },
                onDeletePrologSource = { name ->
                    operationError = null
                    operationBusy = true
                    appSession.deletePrologSource(name).whenComplete { result, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (result != null) prologSources = result
                        }
                    }
                },
                onImportPrologWorkspace = { bundle ->
                    operationError = null
                    operationBusy = true
                    appSession.importPrologWorkspace(bundle).whenComplete { result, error ->
                        runOnUiThread {
                            operationBusy = false
                            operationError = error?.let(UiOperationFailure::summarize)
                            if (result != null) prologSources = result
                        }
                    }
                },
                onExportPrologWorkspace = appSession::exportPrologWorkspace,
                onCheckForUpdate = {
                    operationError = null
                    updateManager.check().whenComplete { _, error ->
                        runOnUiThread {
                            operationError = error?.let(UiOperationFailure::summarize)
                        }
                    }
                },
                onSelectUpdateChannel = { channel ->
                    operationError = null
                    updateManager.selectChannel(channel).whenComplete { _, error ->
                        runOnUiThread { operationError = error?.let(UiOperationFailure::summarize) }
                    }
                },
                onSelectUpdate = { selectionId ->
                    operationError = null
                    updateManager.select(selectionId).whenComplete { _, error ->
                        runOnUiThread {
                            operationError = error?.let(UiOperationFailure::summarize)
                        }
                    }
                },
                onDownloadUpdate = {
                    operationError = null
                    updateManager.download().whenComplete { _, error ->
                        runOnUiThread {
                            operationError = error?.let(UiOperationFailure::summarize)
                        }
                    }
                },
                onInstallUpdate = {
                    operationError = updateManager.requestInstall().exceptionOrNull()
                        ?.let(UiOperationFailure::summarize)
                },
                turnFailure = turnFailure,
                onRetryTurn = { text ->
                    val selected = conversationState.selectedConversation
                    val project = selected?.projectId?.let(projectState::project)
                    if (selected != null) {
                        submitChatText(text, selected, project, regenerateOfTurn = turnFailure?.turnId)
                    }
                },
                onReconnectRemote = {
                    appSession.state().configuredProfile?.let { profile ->
                        appSession.connect(profile.endpoint)
                    }
                },
                onOpenDiagnostics = ::copyDiagnostics,
                onCopyDiagnostics = ::copyDiagnostics,
                onCopyChatErrorDetails = ::copyChatErrorDetails,
                onCopyCodeSnippet = ::copyCodeSnippet,
                onForkConversation = { conversationId, turnIndex ->
                    operationError = null
                    try {
                        conversationState = conversationStore.forkConversation(conversationId, turnIndex)
                        if (projectState.loadFailure == null) {
                            projectState = projectStore.select(
                                conversationState.selectedConversation?.projectId,
                            )
                        }
                        syncSteeringQueueEntries()
                    } catch (error: Exception) {
                        operationError = UiOperationFailure.summarize(error)
                    }
                },
                onExportDiagnostics = { appSession.exportDiagnostics() },
                onShareDiagnostics = ::shareDiagnostics,
                onClearDiagnostics = ::clearDiagnostics,
                onDismissChangelog = {
                    changelogSeenStore.markShown(BuildConfig.VERSION_NAME)
                    showCurrentChangelog = false
                },
            )

            pairingDialog?.let { dialog ->
                AlertDialog(
                    onDismissRequest = {
                        if (dialog.terminal) pairingDialog = null
                    },
                    title = { Text(dialog.title) },
                    text = { Text(dialog.message) },
                    confirmButton = {
                        if (dialog.terminal) {
                            TextButton(onClick = { pairingDialog = null }) {
                                Text("OK")
                            }
                        } else {
                            TextButton(onClick = {}, enabled = false) {
                                Text("WAITING")
                            }
                        }
                    },
                )
            }
        }

        handlePairingIntent(intent)
    }

    override fun onNewIntent(intent: Intent) {
        super.onNewIntent(intent)
        setIntent(intent)
        handlePairingIntent(intent)
    }

    override fun onResume() {
        super.onResume()
        refreshLocalCompanion()
        if (!::appSession.isInitialized) return
        appSession.assessAssistantRole()
        reconcileMicrophonePermission(hasMicrophonePermission())
        refreshLocalModels()
        refreshLocalSpeech()
    }

    private fun onVoiceLoopEvent(event: VoiceLoopEvent?) {
        if (event == null) return
        runOnUiThread {
            voiceLoop.on(event)
            voiceLoopState = voiceLoop.state
            voiceLoopTranscript = voiceLoop.partialTranscript
            voiceLoopHandsFree = voiceLoop.handsFree
            voiceLoopError = voiceLoop.lastError
        }
    }

    private fun queryVoiceRenderer() {
        if (voiceRendererQueried || !::appSession.isInitialized) return
        voiceRendererQueried = true
        try {
            appSession.queryLocalProlog(VoiceRendererConfig.CONFIG_QUERY).whenComplete { result, _ ->
                runOnUiThread {
                    if (result != null) voiceRendererId = VoiceRendererConfig.resolve(result)
                }
            }
        } catch (error: Exception) {
            voiceRendererQueried = false
        }
    }

    private fun onVoiceOrbTap() {
        when (voiceLoop.state) {
            VoiceLoopState.Idle, VoiceLoopState.Error -> {
                if (!microphonePermissionGranted) {
                    operationError = null
                    microphonePermission.launch(Manifest.permission.RECORD_AUDIO)
                    return
                }
                onStartVoiceInternal()
            }
            VoiceLoopState.Listening -> onStopVoiceInternal()
            VoiceLoopState.Speaking -> {
                onVoiceLoopEvent(VoiceLoopEvent.UserBargeIn)
                appSession.interruptVoicePlayback()
                appSession.stopLocalSpeech()
            }
            VoiceLoopState.Transcribing, VoiceLoopState.Thinking -> Unit
        }
    }

    private fun onDictationToggle() {
        if (dictationController.active) {
            dictationDraft = dictationController.stop()
            return
        }
        if (!microphonePermissionGranted) {
            operationError = null
            microphonePermission.launch(Manifest.permission.RECORD_AUDIO)
            return
        }
        if (!dictationController.start(dictationDraft.orEmpty())) {
            operationError = "Dictation could not start on this device."
        }
    }

    private fun onStartVoiceInternal() {
        operationError = null
        onVoiceLoopEvent(VoiceLoopEvent.StartListening)
        if (shouldUseRemoteVoiceTransport(runtimeMode, runtimeState)) {
            operationBusy = true
            appSession.pressToTalk(microphonePermissionGranted).whenComplete { _, error ->
                runOnUiThread {
                    operationBusy = false
                    operationError = error?.let(UiOperationFailure::summarize)
                    voiceState = appSession.voiceState()
                    if (error != null) onVoiceLoopEvent(VoiceLoopEvent.Error(operationError.orEmpty()))
                }
            }
        } else {
            try {
                localVoiceController.start(microphonePermissionGranted)
                localVoiceActive = true
            } catch (error: Throwable) {
                localVoiceActive = false
                operationError = UiOperationFailure.summarize(error)
                onVoiceLoopEvent(VoiceLoopEvent.Error(operationError.orEmpty()))
            }
        }
    }

    private fun onStopVoiceInternal() {
        operationError = null
        onVoiceLoopEvent(VoiceLoopEvent.StopCapture)
        if (localVoiceActive) {
            localVoiceController.stop()
            localVoiceActive = false
        } else {
            operationBusy = true
            appSession.releasePushToTalk().whenComplete { _, error ->
                runOnUiThread {
                    operationBusy = false
                    operationError = error?.let(UiOperationFailure::summarize)
                    voiceState = appSession.voiceState()
                    if (error != null) onVoiceLoopEvent(VoiceLoopEvent.Error(operationError.orEmpty()))
                }
            }
        }
    }

    override fun onStop() {
        localSpeechUiGeneration += 1
        if (::appSession.isInitialized) {
            appSession.stopLocalSpeech()
            appSession.onHostStopped().whenComplete { _, error ->
                runOnUiThread {
                    if (error != null) operationError = UiOperationFailure.summarize(error)
                    voiceState = appSession.voiceState()
                }
            }
        }
        super.onStop()
    }

    override fun onDestroy() {
        pairingUiGeneration += 1
        if (::samsungHealthController.isInitialized) samsungHealthController.close()
        if (::appSession.isInitialized) {
            appSession.setStateObserver(null)
            appSession.setVoiceStreamObserver(null)
            appSession.setLocalServerObserver(null)
            (application as ZaraApplication).updateManager.setObserver(null)
        }
        if (::localVoiceController.isInitialized) {
            localVoiceFence.invalidate()
            localVoiceController.close()
        }
        if (::pairingCoordinator.isInitialized) pairingCoordinator.close()
        if (::boxTunnels.isInitialized) boxTunnels.stopAll()
        super.onDestroy()
    }

    private fun refreshBoxes() {
        boxes = boxInventory.boxes()
        activeBoxName = boxTunnels.activeNames().firstOrNull()
    }

    private fun connectBox(name: String) {
        operationError = null
        operationBusy = true
        val entry = boxes.firstOrNull { it.name == name }
        if (entry == null) {
            operationBusy = false
            operationError = "Box '$name' is no longer configured."
            return
        }
        CompletableFuture.supplyAsync {
            boxTunnels.start(name, entry)
        }.whenComplete { endpoint, error ->
            runOnUiThread {
                if (error != null || endpoint == null) {
                    operationBusy = false
                    operationError = error?.let(UiOperationFailure::summarize)
                        ?: "Tunnel for '$name' could not be established."
                    refreshBoxes()
                    return@runOnUiThread
                }
                try {
                    boxInventory.setActive(name)
                } catch (error: Exception) {
                    boxTunnels.stop(name)
                    operationBusy = false
                    operationError = UiOperationFailure.summarize(error)
                    refreshBoxes()
                    return@runOnUiThread
                }
                refreshBoxes()
                appSession.connect(endpoint).whenComplete { _, connectError ->
                    runOnUiThread {
                        operationBusy = false
                        operationError = connectError?.let(UiOperationFailure::summarize)
                    }
                }
            }
        }
    }

    private fun shouldUseRemoteVoiceTransport(
        mode: ai.zara.app.runtime.RuntimeMode,
        state: ai.zara.app.runtime.RuntimeState,
    ): Boolean {
        val remoteReady =
            state.enrollment == ai.zara.app.runtime.EnrollmentReadiness.Ready &&
                state.server is ServerConnection.Connected &&
                state.sessionId != null
        return remoteReady &&
            (mode == ai.zara.app.runtime.RuntimeMode.Remote ||
                mode == ai.zara.app.runtime.RuntimeMode.Auto)
    }

    private fun scanPairingQr() {
        operationError = null
        val options = GmsBarcodeScannerOptions.Builder()
            .setBarcodeFormats(Barcode.FORMAT_QR_CODE)
            .enableAutoZoom()
            .build()
        GmsBarcodeScanning.getClient(this, options)
            .startScan()
            .addOnSuccessListener { barcode ->
                val raw = barcode.rawValue
                if (raw.isNullOrBlank()) {
                    operationError = "QR code did not contain Zara pairing data"
                } else {
                    handlePairingUri(raw)
                }
            }
            .addOnCanceledListener {
                // User cancellation is not an error.
            }
            .addOnFailureListener { error ->
                operationError = UiOperationFailure.summarize(error)
            }
    }

    private fun handlePairingIntent(intent: Intent?) {
        val data = intent?.data ?: return
        if (!data.scheme.equals("zara", ignoreCase = true) ||
            !data.host.equals("pair", ignoreCase = true) ||
            data.path != "/v1"
        ) {
            return
        }
        handlePairingUri(data.toString())
    }

    private fun handlePairingUri(rawPayload: String) {
        pairingUiGeneration += 1
        val pairingGeneration = pairingUiGeneration
        operationError = null
        pairingDialog = PairingDialogState(
            title = "PAIR WITH ZARA",
            message = "Contacting the trusted pairing broker…",
        )
        pairingCoordinator.pair(rawPayload) { progress ->
            if (progress is PairingProgress.AwaitingApproval) {
                runOnUiThread {
                    if (!isPairingUiCurrent(pairingGeneration)) return@runOnUiThread
                    pairingDialog = PairingDialogState(
                        title = "VERIFY PAIRING",
                        message =
                            "${progress.verificationCode}\n\n" +
                                "Confirm this same code in the zara pair terminal. " +
                                "Device: ${progress.deviceId}",
                    )
                }
            }
        }.whenComplete { _, error ->
            runOnUiThread {
                if (!isPairingUiCurrent(pairingGeneration)) return@runOnUiThread
                enrollmentPublicKey = appSession.enrollmentPublicKeyZ85()
                pinnedServerPublicKey = appSession.pinnedServerPublicKeyZ85()
                if (error != null) {
                    operationError = UiOperationFailure.summarize(error)
                    pairingDialog = PairingDialogState(
                        title = "PAIRING FAILED",
                        message = operationError ?: "Zara pairing failed",
                        terminal = true,
                    )
                } else {
                    pairingDialog = PairingDialogState(
                        title = "PAIRED",
                        message = "This device is enrolled and connected to Zara.",
                        terminal = true,
                    )
                }
            }
        }
    }

    private fun isPairingUiCurrent(pairingGeneration: Long): Boolean =
        !isDestroyed && pairingUiGeneration == pairingGeneration

    private fun refreshLocalCompanion() {
        localCompanionTrusted = packageManager.checkSignatures(packageName, LOCAL_COMPANION_PACKAGE) ==
            android.content.pm.PackageManager.SIGNATURE_MATCH
        localCompanionStatus = when {
            packageManager.getLaunchIntentForPackage(LOCAL_COMPANION_PACKAGE) == null -> "not installed"
            !localCompanionTrusted -> "incompatible signing certificate; install the APK from the same Zara build"
            else -> "installed; shares Zara's on-device model and catalog"
        }
    }

    private fun refreshPluginCatalog() {
        if (pluginCatalogBusy) return
        pluginCatalogBusy = true
        appSession.pluginCatalog().whenComplete { state, error ->
            runOnUiThread {
                if (!isDestroyed) {
                    pluginCatalogBusy = false
                    pluginCatalogState = when {
                        error != null -> {
                            operationError = UiOperationFailure.summarize(error)
                            ai.zara.app.plugins.PluginCatalogState.localUnavailable()
                        }
                        state != null -> state
                        else -> ai.zara.app.plugins.PluginCatalogState.localUnavailable()
                    }
                }
            }
        }
    }

    private fun refreshRemoteChats() {
        if (remoteChatsBusy) return
        remoteChatsBusy = true
        appSession.remoteChats().whenComplete { state, error ->
            runOnUiThread {
                if (!isDestroyed) {
                    remoteChatsBusy = false
                    remoteChatsState = when {
                        error != null -> {
                            openedRemoteChatError = UiOperationFailure.summarize(error)
                            ai.zara.app.peer.RemoteChatsState.localUnavailable()
                        }
                        state != null -> state
                        else -> ai.zara.app.peer.RemoteChatsState.localUnavailable()
                    }
                }
            }
        }
    }

    private fun openRemoteChat(conversationId: String) {
        if (remoteChatsBusy) return
        remoteChatsBusy = true
        openedRemoteChatError = null
        appSession.readRemoteChat(conversationId).whenComplete { record, error ->
            runOnUiThread {
                if (!isDestroyed) {
                    remoteChatsBusy = false
                    openedRemoteChat = record
                    openedRemoteChatError = error?.let(UiOperationFailure::summarize)
                }
            }
        }
    }

    private fun openSpeechSetup(intent: Intent) {
        appSession.stopLocalSpeech()
        try { startActivity(intent) } catch (_: android.content.ActivityNotFoundException) {
            try { startActivity(Intent(android.provider.Settings.ACTION_SETTINGS)) }
            catch (_: android.content.ActivityNotFoundException) {
                operationError = "Android speech settings are unavailable. Install an offline TTS engine and voice."
            }
        }
    }

    private fun refreshLocalSpeech() {
        if (!::appSession.isInitialized || isDestroyed) return
        val token = ++localSpeechUiGeneration
        appSession.refreshLocalSpeech().whenComplete { state, error ->
            runOnUiThread {
                if (isDestroyed || token != localSpeechUiGeneration) return@runOnUiThread
                localSpeechState = state ?: LocalTtsState(LocalTtsPhase.UNAVAILABLE,
                    failure = "Offline speech is unavailable. Check Android speech settings.")
                onVoiceLoopEvent(VoiceLoopEvents.fromTtsPhase(localSpeechState.phase))
            }
        }
    }

    private fun refreshLocalModels() {
        if (!::appSession.isInitialized) return
        appSession.localAiState()
            .thenCombine(appSession.localAiModels()) { state, models -> state to models }
            .whenComplete { snapshot, error ->
                runOnUiThread {
                    if (error != null) {
                        operationError = UiOperationFailure.summarize(error)
                    } else if (snapshot != null) {
                        localAiState = snapshot.first
                        localModels = snapshot.second
                    }
                }
            }
    }

    private fun sha256(source: InputStream): String {
        val digest = MessageDigest.getInstance("SHA-256")
        source.use { input ->
            val buffer = ByteArray(DEFAULT_BUFFER_SIZE)
            while (true) {
                val read = input.read(buffer)
                if (read < 0) break
                if (read > 0) digest.update(buffer, 0, read)
            }
        }
        return digest.digest().joinToString("") { "%02x".format(it) }
    }

    private fun reconcileMicrophonePermission(granted: Boolean) {
        microphonePermissionGranted = granted
        appSession.onMicrophonePermissionChanged(granted).whenComplete { _, error ->
            runOnUiThread {
                if (error != null) operationError = UiOperationFailure.summarize(error)
                voiceState = appSession.voiceState()
            }
        }
    }

    private fun recordTurnFailure(conversationId: String, error: Throwable, errorDetails: String? = null) {
        val classified = ZaraFailures.classify(error, ZaraOperation.SUBMIT)
        appSession.recordChatBreadcrumb("chat.turn.failed code=${classified.code}", conversationId)
        val connected = appSession.state().server is ServerConnection.Connected
        val candidate = TurnFailures.from(
            failure = classified,
            transportConnected = connected,
            incidentId = appSession.diagnosticsIncidentId(),
        )
        turnFailure = TurnFailures.mostSpecific(turnFailure, candidate)
        val summary = TurnFailures.renderSummary(turnFailure ?: candidate)
        try {
            val selected = conversationStore.state().conversation(conversationId)
            if (selected?.status == ai.zara.app.conversations.ConversationStatus.Running) {
                conversationState = conversationStore.failTurn(
                    conversationId, summary,
                    errorDetails = errorDetails ?: appSession.captureChatError(
                        error, selected.localConversationId, classified.turnId, appSession.runtimeMode().name.lowercase(),
                        requestId = classified.requestId,
                    ),
                )
            }
        } catch (_: Exception) {
        }
    }

    private fun copyChatErrorDetails(details: String): Boolean = try {
        val clipboard = getSystemService(ClipboardManager::class.java)
        clipboard.setPrimaryClip(ClipData.newPlainText("Zara error details", details))
        true
    } catch (_: Exception) {
        false
    }

    private fun copyCodeSnippet(code: String): Boolean = try {
        val clipboard = getSystemService(ClipboardManager::class.java)
        clipboard.setPrimaryClip(ClipData.newPlainText("Zara code", code))
        true
    } catch (_: Exception) {
        false
    }

    private fun copyDiagnostics() {
        val text = appSession.exportDiagnostics()
        val clipboard = getSystemService(ClipboardManager::class.java)
        clipboard.setPrimaryClip(ClipData.newPlainText("Zara local diagnostics", text))
        Toast.makeText(this, "Diagnostics copied — paste them into ChatGPT", Toast.LENGTH_LONG).show()
    }

    private fun shareDiagnostics() {
        val text = appSession.exportDiagnostics()
        val intent = Intent(Intent.ACTION_SEND).apply {
            type = "text/plain"
            putExtra(Intent.EXTRA_SUBJECT, "Zara local diagnostics")
            putExtra(Intent.EXTRA_TEXT, text)
        }
        startActivity(Intent.createChooser(intent, "Share Zara diagnostics"))
    }

    private fun shareEncryptedHealthExport() {
        operationError = null
        try {
            val recipients = healthOpenPgpRecipientStore.load()
            require(recipients.isNotEmpty()) { "Import an OpenPGP public key first" }
            val plaintext = HealthPrologExport.render(samsungHealthState.readings, healthGoals)
            val encrypted = try {
                OpenPgpHealthExporter().encrypt(plaintext, recipients)
            } finally {
                plaintext.fill(0)
            }
            val directory = File(cacheDir, "health-exports").apply { mkdirs() }
            directory.listFiles()?.filter { it.name.startsWith("zara-health-") }?.forEach(File::delete)
            val export = File(directory, "zara-health-${System.currentTimeMillis()}.pl.gpg")
            export.writeBytes(encrypted)
            val uri = FileProvider.getUriForFile(this, "$packageName.files", export)
            val intent = Intent(Intent.ACTION_SEND).apply {
                type = "application/pgp-encrypted"
                putExtra(Intent.EXTRA_SUBJECT, "Zara Health encrypted Prolog export")
                putExtra(Intent.EXTRA_STREAM, uri)
                addFlags(Intent.FLAG_GRANT_READ_URI_PERMISSION)
            }
            startActivity(Intent.createChooser(intent, "Share encrypted Zara Health export"))
        } catch (error: Exception) {
            operationError = error.message ?: "Health OpenPGP export failed."
        }
    }

    private fun clearDiagnostics() {
        appSession.clearDiagnostics()
        Toast.makeText(this, "Diagnostics cleared", Toast.LENGTH_SHORT).show()
    }

    private fun hasMicrophonePermission(): Boolean =
        ContextCompat.checkSelfPermission(this, Manifest.permission.RECORD_AUDIO) ==
            PackageManager.PERMISSION_GRANTED
}

private val LOCAL_COMPANION_PACKAGE = ai.zara.fleet.FleetIdentity.COMPANION_APPLICATION_ID
