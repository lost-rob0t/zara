package ai.zara.app.ui

import ai.zara.app.BuildConfig
import ai.zara.app.conversations.ConversationRecord
import ai.zara.app.conversations.ConversationState
import ai.zara.app.conversations.ConversationStatus
import ai.zara.app.conversations.TurnActivityBlock
import ai.zara.app.localai.LocalTtsState
import ai.zara.app.localai.LocalTtsPhase
import ai.zara.app.localai.LocalAiState
import ai.zara.app.localai.LocalModelBackend
import ai.zara.app.localai.LocalModelQuantization
import ai.zara.app.localai.LocalModelSpec
import ai.zara.app.model.CloudModelConfig
import ai.zara.app.model.CloudModelState
import ai.zara.app.plugins.PluginCatalogState
import ai.zara.app.projects.ProjectContext
import ai.zara.app.projects.ProjectContextState
import ai.zara.app.runtime.AssistantRole
import ai.zara.app.runtime.ApprovalReceipt
import ai.zara.app.runtime.BoxEntry
import ai.zara.app.runtime.DEFAULT_BOX_REMOTE_PORT
import ai.zara.app.runtime.DEFAULT_BOX_SSH_PORT
import ai.zara.app.runtime.ContextUsageSnapshot
import ai.zara.app.runtime.EnrollmentReadiness
import ai.zara.app.runtime.RuntimeState
import ai.zara.app.runtime.RuntimeMode
import ai.zara.app.runtime.ProviderCatalogEntryWire
import ai.zara.app.runtime.ZaraProviders
import ai.zara.app.runtime.LocalQueryResult
import ai.zara.app.runtime.LocalServerPhase
import ai.zara.app.runtime.LocalServerState
import ai.zara.app.runtime.RemoteBudgetSettings
import ai.zara.app.runtime.ServerConnection
import ai.zara.app.samsunghealth.SamsungHealthMetric
import ai.zara.app.samsunghealth.SamsungHealthUiState
import ai.zara.ui.health.HealthGoalTarget
import ai.zara.app.prolog.PrologSource
import ai.zara.app.prolog.LocalEmbeddingConfiguration
import ai.zara.app.update.UpdatePhase
import ai.zara.app.update.UpdateChannel
import ai.zara.app.update.UpdateState
import ai.zara.app.voice.ManualVoiceState
import ai.zara.app.voice.VoiceLoopState
import ai.zara.app.voice.VoiceRendererRegistry
import ai.zara.app.voice.VoiceStreamState
import ai.zara.ui.icon.AutoRenewIcon
import ai.zara.ui.icon.BoltIcon
import ai.zara.ui.icon.CallSplitIcon
import ai.zara.ui.icon.ChatBubbleIcon
import ai.zara.ui.icon.CheckCircleIcon
import ai.zara.ui.icon.CheckIcon
import ai.zara.ui.icon.ClockIcon
import ai.zara.ui.icon.CloseIcon
import ai.zara.ui.icon.CodeIcon
import ai.zara.ui.icon.CompactIcon
import ai.zara.ui.icon.ContrastIcon
import ai.zara.ui.icon.ExpandLessIcon
import ai.zara.ui.icon.ExpandMoreIcon
import ai.zara.ui.icon.FolderIcon
import ai.zara.ui.icon.HeartIcon
import ai.zara.ui.icon.InfoIcon
import ai.zara.ui.icon.MenuIcon
import ai.zara.ui.icon.MicIcon
import ai.zara.ui.icon.MicOffIcon
import ai.zara.ui.icon.MoreVertIcon
import ai.zara.ui.icon.PauseCircleIcon
import ai.zara.ui.icon.PluginIcon
import ai.zara.ui.icon.RefreshIcon
import ai.zara.ui.icon.SendIcon
import ai.zara.ui.icon.SettingsIcon
import ai.zara.ui.icon.StopIcon
import ai.zara.ui.icon.SwapIcon
import ai.zara.ui.icon.TerminalIcon
import ai.zara.ui.icon.ThoughtIcon
import ai.zara.ui.icon.VoiceModeIcon
import ai.zara.ui.icon.VoiceOrbIcon
import ai.zara.ui.icon.WaveformIcon
import ai.zara.ui.voice.OrbState
import ai.zara.ui.voice.VoiceOrb
import ai.zara.ui.theme.ZaraSemanticTokens
import ai.zara.ui.theme.ZaraTheme
import ai.zara.ui.theme.themeTokens
import androidx.activity.compose.BackHandler
import androidx.compose.animation.animateContentSize
import androidx.compose.animation.core.LinearEasing
import androidx.compose.animation.core.RepeatMode
import androidx.compose.animation.core.animateFloat
import androidx.compose.animation.core.infiniteRepeatable
import androidx.compose.animation.core.rememberInfiniteTransition
import androidx.compose.animation.core.tween
import androidx.compose.foundation.BorderStroke
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.background
import androidx.compose.foundation.clickable
import androidx.compose.foundation.gestures.detectTapGestures
import androidx.compose.foundation.isSystemInDarkTheme
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxWithConstraints
import androidx.compose.foundation.layout.consumeWindowInsets
import androidx.compose.foundation.layout.imePadding
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.statusBars
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.layout.widthIn
import androidx.compose.foundation.lazy.LazyColumn
import androidx.compose.foundation.lazy.items
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.selection.selectable
import androidx.compose.foundation.text.selection.SelectionContainer
import androidx.compose.foundation.verticalScroll
import androidx.compose.material3.AlertDialog
import androidx.compose.material3.Button
import androidx.compose.material3.ButtonDefaults
import androidx.compose.material3.DrawerValue
import androidx.compose.material3.DropdownMenu
import androidx.compose.material3.DropdownMenuItem
import androidx.compose.material3.Icon
import androidx.compose.material3.IconButton
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.ModalDrawerSheet
import androidx.compose.material3.ModalNavigationDrawer
import androidx.compose.material3.NavigationDrawerItem
import androidx.compose.material3.NavigationDrawerItemDefaults
import androidx.compose.material3.OutlinedTextField
import androidx.compose.material3.OutlinedTextFieldDefaults
import androidx.compose.material3.RadioButton
import androidx.compose.material3.Scaffold
import androidx.compose.material3.Surface
import androidx.compose.material3.Switch
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.material3.darkColorScheme
import androidx.compose.material3.rememberDrawerState
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.getValue
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberCoroutineScope
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.runtime.saveable.rememberSaveableStateHolder
import androidx.compose.runtime.staticCompositionLocalOf
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.SolidColor
import androidx.compose.ui.graphics.vector.ImageVector
import androidx.compose.ui.graphics.vector.addPathNodes
import androidx.compose.ui.input.pointer.pointerInput
import androidx.compose.ui.semantics.clearAndSetSemantics
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.liveRegion
import androidx.compose.ui.semantics.LiveRegionMode
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.stateDescription
import androidx.compose.ui.semantics.testTagsAsResourceId
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import kotlinx.coroutines.launch
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material3.AssistChip

enum class AppSurface(val label: String, val glyph: String, val gatedIssue: String? = null) {
    Chat("Chat", "⌂"),
    Logic("Logic", "λ"),
    Health("Health", "♥"),
    Voice("Voice", "◉"),
    Projects("Projects", "◇", "#653"),
    Remote("Remote", "⇄"),
    Scheduled("Scheduled", "◷", "#654"),
    Plugins("Plugins", "⬡"),
    ChatImport("Chat import", "⇪"),
    RemoteChats("Remote Chats", "✉"),
    Themes("Themes", "◐"),
    Diagnostics("Diagnostics", "⌁"),
    Settings("Settings", "⚙"),
    About("About", "ⓘ"),
}

internal fun AppMenu.icon(): ImageVector = when (this) {
    AppMenu.Chat -> ChatBubbleIcon
    AppMenu.Workspace -> CodeIcon
    AppMenu.Settings -> SettingsIcon
}

internal fun AppRoute.icon(): ImageVector = when (this) {
    AppRoute.Chat -> ChatBubbleIcon
    AppRoute.Voice -> VoiceOrbIcon
    AppRoute.Logic -> CodeIcon
    AppRoute.Health -> HeartIcon
    AppRoute.Projects -> FolderIcon
    AppRoute.Scheduled -> ClockIcon
    AppRoute.Settings -> SettingsIcon
    AppRoute.Runtime -> BoltIcon
    AppRoute.Connection -> SwapIcon
    AppRoute.Permissions -> CheckCircleIcon
    AppRoute.Appearance -> ContrastIcon
    AppRoute.Plugins -> PluginIcon
    AppRoute.ChatImport -> PluginIcon
    AppRoute.RemoteChats -> ChatBubbleIcon
    AppRoute.Updates -> RefreshIcon
    AppRoute.Diagnostics -> TerminalIcon
    AppRoute.About -> InfoIcon
}

val LocalZaraTokens = staticCompositionLocalOf {
    themeTokens(ZaraTheme.Outrun, systemDark = true, reducedGlow = false)
}

private fun tokensColorScheme(tokens: ZaraSemanticTokens) = darkColorScheme(
    primary = tokens.primary,
    secondary = tokens.secondary,
    background = tokens.background,
    surface = tokens.surface,
    surfaceVariant = tokens.surfaceElevated,
    onPrimary = Color(0xFF160018),
    onSecondary = Color(0xFF00161A),
    onBackground = tokens.text,
    onSurface = tokens.text,
    onSurfaceVariant = tokens.textMuted,
    error = tokens.error,
)

@Composable
fun ZaraApp(
    runtimeState: RuntimeState,
    sourceSha: String,
    enrollmentPublicKey: String?,
    pinnedServerPublicKey: String?,
    conversationState: ConversationState,
    operationError: String?,
    turnFailure: TurnFailure?,
    operationBusy: Boolean,
    microphonePermissionGranted: Boolean,
    voiceState: ManualVoiceState,
    voiceStreamState: VoiceStreamState?,
    voiceStreamFailure: String?,
    voiceLoopState: VoiceLoopState,
    voiceLoopTranscript: String?,
    voiceLoopError: String?,
    voiceLoopHandsFree: Boolean,
    dictating: Boolean,
    dictationDraft: String?,
    voiceRendererId: String,
    onQueryVoiceRenderer: () -> Unit,
    symbolicMode: Boolean,
    onToggleSymbolicMode: () -> Unit,
    onToggleVoiceHandsFree: (Boolean) -> Unit,
    onVoiceOrbTap: () -> Unit,
    onMicToggle: (() -> Unit)?,
    selectedTheme: ZaraTheme,
    localServerState: LocalServerState,
    prologSources: List<PrologSource>,
    prologQueryResult: LocalQueryResult?,
    updateState: UpdateState,
    changelogVersion: String,
    changelogText: String?,
    showChangelog: Boolean,
    runtimeMode: RuntimeMode,
    localEmbedding: LocalEmbeddingConfiguration,
    localAiState: LocalAiState,
    localModels: List<LocalModelSpec>,
    localModelBusy: Boolean,
    cloudModelState: CloudModelState,
    cloudModelBusy: Boolean,
    projectState: ProjectContextState,
    healthState: SamsungHealthUiState,
    healthGoals: List<HealthGoalTarget>,
    healthGpgRecipientCount: Int,
    pluginCatalogState: PluginCatalogState? = null,
    pluginCatalogBusy: Boolean = false,
    onRefreshPluginCatalog: () -> Unit = {},
    chatImportState: ai.zara.app.chatimport.ChatImportFlowState? = null,
    onChatImportPickArchive: () -> Unit = {},
    onChatImportAction: (ai.zara.app.chatimport.ChatImportIntent) -> Unit = {},
    onChatImportStart: () -> Unit = {},
    onChatImportConfirmForget: () -> Unit = {},
    remoteChatsState: ai.zara.app.peer.RemoteChatsState? = null,
    remoteChatsBusy: Boolean = false,
    openedRemoteChat: ai.zara.app.peer.RemoteChatRecord? = null,
    openedRemoteChatError: String? = null,
    onRefreshRemoteChats: () -> Unit = {},
    onOpenRemoteChat: (String) -> Unit = {},
    pendingApprovals: List<ApprovalPrompt> = emptyList(),
    approvalInputs: Map<String, String> = emptyMap(),
    expandedApprovalRuns: Set<String> = emptySet(),
    decidedApprovalRuns: Set<String> = emptySet(),
    permissionsAvailable: Boolean = false,
    approvalPolicy: String = "ask",
    fileMode: String = "sandbox",
    allowedToolCount: Int = 0,
    onApprovalExpand: (ApprovalPrompt) -> Unit = {},
    onAllowOnce: (ApprovalPrompt) -> Unit = {},
    onAllowAlways: (ApprovalPrompt) -> Unit = {},
    onApprovalPolicySelected: (String) -> Unit = {},
    onFileModeSelected: (String) -> Unit = {},
    contextUsage: ContextUsageSnapshot? = null,
    contextCompactBusy: Boolean = false,
    onToggleContextAutoCompact: () -> Unit = {},
    onCompactContext: () -> Unit = {},
    providerCatalog: ApprovalReceipt.ProviderCatalog? = null,
    providerBusy: Boolean = false,
    providerLocalModel: String? = null,
    onProviderSelected: (String, String?) -> Unit = { _, _ -> },
    conversationPin: ApprovalReceipt.ConversationPinSnapshot? = null,
    skillCatalog: ApprovalReceipt.SkillCatalog? = null,
    chatSkills: List<String>? = null,
    chatModelBusy: Boolean = false,
    chatSkillsBusy: Boolean = false,
    onChatModelPinned: (String, String?) -> Unit = { _, _ -> },
    onChatSkillsSelected: (List<String>?) -> Unit = {},
    onSelectTheme: (ZaraTheme) -> Unit,
    onSelectRuntimeMode: (RuntimeMode) -> Unit,
    onSetLocalEmbeddingEnabled: (Boolean) -> Unit,
    onImportLocalModel: (String, String, LocalModelQuantization, Int, LocalModelBackend) -> Unit,
    onSelectLocalModel: (String, String) -> Unit,
    onUnloadLocalModel: () -> Unit,
    onConfigureCloudModel: (CloudModelConfig, String?) -> Unit,
    onClearCloudModelApiKey: () -> Unit,
    remoteBudgets: RemoteBudgetSettings,
    onSaveRemoteBudgets: (Int, Int) -> Unit,
    onCreateIdentity: () -> Unit,
    onPinServer: (String) -> Unit,
    onReplaceServerPin: (String) -> Unit,
    onConnect: (String) -> Unit,
    onScanPairingQr: () -> Unit,
    boxes: List<BoxEntry> = emptyList(),
    activeBoxName: String? = null,
    onAddBox: (BoxEntry) -> Unit = {},
    onRemoveBox: (String) -> Unit = {},
    onConnectBox: (String) -> Unit = {},
    onDisconnectBox: (String) -> Unit = {},
    onNewConversation: () -> Unit,
    onSelectConversation: (String) -> Unit,
    onToggleConversationPinned: (String, Boolean) -> Unit,
    onRenameConversation: (String, String) -> Unit,
    onMoveConversationToProject: (String, String?) -> Unit,
    onOpenProjectChat: (String, String?) -> Unit,
    onSendText: (String, ConversationRecord, ProjectContext?) -> Unit,
    onRetryTurn: (String) -> Unit,
    onReconnectRemote: () -> Unit,
    onOpenDiagnostics: () -> Unit,
    onCreateProject: (String) -> Unit,
    onSelectProject: (String?) -> Unit,
    onRefreshHealth: () -> Unit,
    onSetHealthGoal: (HealthGoalTarget) -> Unit,
    onImportHealthGpgKey: () -> Unit,
    onExportHealthGpg: () -> Unit,
    onRequestHealthPermission: (SamsungHealthMetric) -> Unit,
    onReadHealth: (SamsungHealthMetric) -> Unit,
    onRequestMicrophonePermission: () -> Unit,
    onRequestAssistantRole: () -> Unit,
    onStartVoice: () -> Unit,
    onStopVoice: () -> Unit,
    onCancelVoice: () -> Unit,
    onSavePrologSource: (String, String) -> Unit,
    onReloadLocalServer: () -> Unit,
    onRunPrologQuery: (String) -> Unit,
    onRenamePrologSource: (String, String) -> Unit,
    onDeletePrologSource: (String) -> Unit,
    onImportPrologWorkspace: (String) -> Unit,
    onExportPrologWorkspace: () -> String,
    onCheckForUpdate: () -> Unit,
    onSelectUpdate: (String) -> Unit,
    onSelectUpdateChannel: (UpdateChannel) -> Unit = {},
    onDownloadUpdate: () -> Unit,
    onInstallUpdate: () -> Unit,
    onCopyDiagnostics: () -> Unit,
    onShareDiagnostics: () -> Unit,
    onClearDiagnostics: () -> Unit,
    onExportDiagnostics: () -> String,
    onDismissChangelog: () -> Unit,
    localCompanionStatus: String = "not installed",
    localCompanionTrusted: Boolean = false,
    onOpenLocalCompanion: () -> Unit = {},
    onCancelTextReply: () -> Unit = {},
    steeringQueueEntries: List<SteeringQueue.Entry> = emptyList(),
    onSteerText: (String, ConversationRecord, ProjectContext?) -> Unit = { _, _, _ -> },
    onRemoveSteering: (String) -> Unit = {},
    onSendSteeringNow: (String) -> Unit = {},
    onCheckCloudConnection: () -> Unit = {},
    onCopyChatErrorDetails: (String) -> Boolean = { false },
    onCopyCodeSnippet: (String) -> Boolean = { false },
    onForkConversation: (String, Int) -> Unit = { _, _ -> },
    localSpeechState: LocalTtsState = LocalTtsState(LocalTtsPhase.STOPPED),
    onTestLocalSpeech: () -> Unit = {},
    onStopLocalSpeech: () -> Unit = {},
    onRefreshLocalSpeech: () -> Unit = {},
    onInstallSpeechVoices: () -> Unit = {},
    onOpenSpeechSettings: () -> Unit = {},
) {
    var navigation by rememberSaveable(stateSaver = AppNavigationSaver) {
        mutableStateOf(AppNavigation())
    }
    val selected = navigation.route.surface()
    val savedContent = rememberSaveableStateHolder()
    val drawerState = rememberDrawerState(initialValue = DrawerValue.Closed)
    val scope = rememberCoroutineScope()
    val systemDark = isSystemInDarkTheme()
    val context = androidx.compose.ui.platform.LocalContext.current
    val reducedGlow = remember(context) { ReducedMotion.isReduced(context) }
    val tokens = themeTokens(selectedTheme, systemDark, reducedGlow = reducedGlow)

    BackHandler(enabled = !drawerState.isOpen && navigation.back() != null) {
        navigation.back()?.let { navigation = it }
    }

    CompositionLocalProvider(LocalZaraTokens provides tokens) {
        MaterialTheme(colorScheme = tokensColorScheme(tokens)) {
            if (showChangelog && !changelogText.isNullOrBlank()) {
                AlertDialog(
                    onDismissRequest = onDismissChangelog,
                    confirmButton = {
                        TextButton(onClick = onDismissChangelog) { Text("Continue") }
                    },
                    title = { Text("What's new in Zara $changelogVersion") },
                    text = {
                        Column(
                            Modifier.heightIn(max = 480.dp).verticalScroll(rememberScrollState())
                        ) {
                            Text(changelogText)
                        }
                    },
                )
            }
            BoxWithConstraints(Modifier.fillMaxSize()) {
                val showRail = usesNavigationRail(maxWidth.value)
                ModalNavigationDrawer(
                    modifier = Modifier.semantics { testTagsAsResourceId = true },
                    drawerState = drawerState,
                    drawerContent = {
                        ZaraDrawer(
                            selected = navigation.menu,
                            drawerOpen = drawerState.isOpen,
                            state = runtimeState,
                            localState = localServerState,
                            conversationState = conversationState,
                            projects = projectState.projects,
                            selectedProjectId = projectState.selectedProjectId,
                            onSelect = { destination ->
                                navigation = navigation.selectMenu(destination)
                                scope.launch { drawerState.close() }
                            },
                            onNewConversation = {
                                onNewConversation()
                                navigation = navigation.selectMenu(AppMenu.Chat)
                                scope.launch { drawerState.close() }
                            },
                            onSelectConversation = { conversationId ->
                                onSelectConversation(conversationId)
                                navigation = navigation.selectMenu(AppMenu.Chat)
                                scope.launch { drawerState.close() }
                            },
                            onTogglePinned = onToggleConversationPinned,
                            onRenameConversation = onRenameConversation,
                            onMoveConversationToProject = onMoveConversationToProject,
                            onOpenProjectChat = { projectId, conversationId ->
                                onOpenProjectChat(projectId, conversationId)
                                navigation = navigation.selectRoute(AppRoute.Chat)
                                scope.launch { drawerState.close() }
                            },
                            onOpenProjectsSurface = {
                                navigation = navigation.selectRoute(AppRoute.Projects)
                                scope.launch { drawerState.close() }
                            },
                        )
                    },
                ) {
                    Row(Modifier.fillMaxSize()) {
                        if (showRail) {
                            ZaraNavigationRail(
                                selected = navigation.menu,
                                onSelect = { destination -> navigation = navigation.selectMenu(destination) },
                            )
                        }
                        Scaffold(
                            modifier = Modifier.weight(1f),
                            containerColor = tokens.background,
                            topBar = {
                                ZaraTopBar(
                                    selected = navigation.menu,
                                    state = runtimeState,
                                    localState = localServerState,
                                    drawerOpen = drawerState.isOpen,
                                    onMenu = { scope.launch { drawerState.open() } },
                                )
                            },
                        ) { padding ->
                            Column(
                                Modifier.fillMaxSize().padding(padding)
                                    .consumeWindowInsets(padding).imePadding(),
                            ) {
                                key(navigation.menu) {
                                    ZaraRouteTabs(
                                        navigation = navigation,
                                        onSelect = { destination -> navigation = navigation.selectRoute(destination) },
                                    )
                                }
                                Box(Modifier.weight(1f).fillMaxWidth()) {
                                    savedContent.SaveableStateProvider(navigation.route.name) {
                                        val padding = PaddingValues(0.dp)
                                        Box(
                                            Modifier.fillMaxSize().testTag("zara.screen.${navigation.route.name.lowercase()}")
                                                .semantics {
                                                    stateDescription = "menu=${navigation.menu.name.lowercase()};destination=${navigation.route.name.lowercase()};drawer=${if (drawerState.isOpen) "open" else "closed"}"
                                                },
                                        ) {
                                        when (selected) {
                                            AppSurface.Chat -> {
                                                val conversation = conversationState.selectedConversation
                                                val project = conversation?.projectId?.let(projectState::project)
                                                ChatSurface(
                                                    state = runtimeState,
                                                    runtimeMode = runtimeMode,
                                                    localServerState = localServerState,
                                                    conversation = conversation,
                                                    project = project,
                                                    turnFailure = turnFailure,
                                                    operationBusy = operationBusy,
                                                    onSendText = onSendText,
                                                    steeringEntries = steeringQueueEntries,
                                                    onSteer = onSteerText,
                                                    onRemoveSteering = onRemoveSteering,
                                                    onSendSteeringNow = onSendSteeringNow,
                                                    onRetryTurn = onRetryTurn,
                                                    onReconnectRemote = onReconnectRemote,
                                                    onOpenDiagnostics = onOpenDiagnostics,
                                                    onCopyChatErrorDetails = onCopyChatErrorDetails,
                                                    onCopyCodeSnippet = onCopyCodeSnippet,
                                                    onForkTurn = { turnIndex ->
                                                        conversation?.let { record ->
                                                            onForkConversation(record.id, turnIndex)
                                                        }
                                                    },
                                                    onCancelTextReply = onCancelTextReply,
                                                    onVoiceMode = { navigation = navigation.selectRoute(AppRoute.Voice) },
                                                    symbolicMode = symbolicMode,
                                                    onToggleSymbolicMode = onToggleSymbolicMode,
                                                    dictating = dictating,
                                                    onMicToggle = onMicToggle,
                                                    dictationDraft = dictationDraft,
                                                    padding = padding,
                                                    pendingApprovals = pendingApprovals,
                                                    approvalInputs = approvalInputs,
                                                    expandedApprovalRuns = expandedApprovalRuns,
                                                    decidedApprovalRuns = decidedApprovalRuns,
                                                    permissionsAvailable = permissionsAvailable,
                                                    approvalPolicy = approvalPolicy,
                                                    fileMode = fileMode,
                                                    allowedToolCount = allowedToolCount,
                                                    onApprovalExpand = onApprovalExpand,
                                                    onAllowOnce = onAllowOnce,
                                                    onAllowAlways = onAllowAlways,
                                                    onApprovalPolicySelected = onApprovalPolicySelected,
                                                    onFileModeSelected = onFileModeSelected,
                                                    contextUsage = contextUsage,
                                                    contextCompactBusy = contextCompactBusy,
                                                    onToggleContextAutoCompact = onToggleContextAutoCompact,
                                                    onCompactContext = onCompactContext,
                                                    providerCatalog = providerCatalog,
                                                    providerBusy = providerBusy,
                                                    providerLocalModel = providerLocalModel,
                                                    onProviderSelected = onProviderSelected,
                                                    conversationPin = conversationPin,
                                                    skillCatalog = skillCatalog,
                                                    chatSkills = chatSkills,
                                                    chatModelBusy = chatModelBusy,
                                                    chatSkillsBusy = chatSkillsBusy,
                                                    onChatModelPinned = onChatModelPinned,
                                                    onChatSkillsSelected = onChatSkillsSelected,
                                                )
                                            }
                                            AppSurface.Logic -> PrologStudioSurface(
                                                localState = localServerState,
                                                sources = prologSources,
                                                queryResult = prologQueryResult,
                                                operationError = operationError,
                                                operationBusy = operationBusy,
                                                onSaveSource = onSavePrologSource,
                                                onReload = onReloadLocalServer,
                                                onRunQuery = onRunPrologQuery,
                                                onRenameSource = onRenamePrologSource,
                                                onDeleteSource = onDeletePrologSource,
                                                onImportWorkspace = onImportPrologWorkspace,
                                                onExportWorkspace = onExportPrologWorkspace,
                                                padding = padding,
                                            )
                                            AppSurface.Health -> ZaraHealthSurface(
                                                state = healthState,
                                                goals = healthGoals,
                                                gpgRecipientCount = healthGpgRecipientCount,
                                                onRefresh = onRefreshHealth,
                                                onSetGoal = onSetHealthGoal,
                                                onImportGpgKey = onImportHealthGpgKey,
                                                onExportGpg = onExportHealthGpg,
                                                onRequestPermission = onRequestHealthPermission,
                                                onRead = onReadHealth,
                                                padding = padding,
                                            )
                                            AppSurface.Voice -> VoiceSurface(
                                                state = runtimeState,
                                                microphonePermissionGranted = microphonePermissionGranted,
                                                runtimeMode = runtimeMode,
                                                localServerReady = localServerState.phase == LocalServerPhase.READY,
                                                cloudModelReady = cloudModelState.config.enabled && cloudModelState.apiKeyConfigured,
                                                voiceStreamState = voiceStreamState,
                                                voiceStreamFailure = voiceStreamFailure,
                                                operationError = operationError,
                                                operationBusy = operationBusy,
                                                voiceLoopState = voiceLoopState,
                                                loopTranscript = voiceLoopTranscript,
                                                loopError = voiceLoopError,
                                                handsFree = voiceLoopHandsFree,
                                                voiceRendererId = voiceRendererId,
                                                onQueryVoiceRenderer = onQueryVoiceRenderer,
                                                onRequestMicrophonePermission = onRequestMicrophonePermission,
                                                onStartVoice = onStartVoice,
                                                onStopVoice = onStopVoice,
                                                onCancelVoice = onCancelVoice,
                                                onOrbTap = onVoiceOrbTap,
                                                onToggleHandsFree = onToggleVoiceHandsFree,
                                                padding = padding,
                                            )
                                            AppSurface.Projects -> ProjectsSurface(
                                                state = projectState,
                                                operationError = operationError,
                                                operationBusy = operationBusy,
                                                onCreateProject = onCreateProject,
                                                onSelectProject = onSelectProject,
                                                padding = padding,
                                            )
                                            AppSurface.Scheduled -> GatedSurface(selected, padding)
                                            AppSurface.Plugins -> PluginsSurface(
                                                state = pluginCatalogState,
                                                busy = pluginCatalogBusy,
                                                onRefresh = onRefreshPluginCatalog,
                                                onImportChatHistory = { navigation = navigation.selectRoute(AppRoute.ChatImport) },
                                                padding = padding,
                                            )
                                            AppSurface.ChatImport -> ChatImportSurface(
                                                state = chatImportState,
                                                onPickArchive = onChatImportPickArchive,
                                                onAction = onChatImportAction,
                                                onStartImport = onChatImportStart,
                                                onConfirmForget = onChatImportConfirmForget,
                                                padding = padding,
                                            )
                                            AppSurface.RemoteChats -> RemoteChatsSurface(
                                                state = remoteChatsState,
                                                busy = remoteChatsBusy,
                                                onRefresh = onRefreshRemoteChats,
                                                onOpenChat = onOpenRemoteChat,
                                                openedChat = openedRemoteChat,
                                                openedChatError = openedRemoteChatError,
                                                padding = padding,
                                            )
                                            AppSurface.Themes -> ThemesSurface(
                                                selected = selectedTheme,
                                                onSelectTheme = onSelectTheme,
                                                padding = padding,
                                            )
                                            AppSurface.Diagnostics -> DiagnosticsSurface(
                                                diagnosticsPreview = onExportDiagnostics,
                                                state = runtimeState,
                                                sourceSha = sourceSha,
                                                localServerState = localServerState,
                                                voiceStreamState = voiceStreamState,
                                                voiceStreamFailure = voiceStreamFailure,
                                                operationError = operationError,
                                                onCopyDiagnostics = onCopyDiagnostics,
                                                onShareDiagnostics = onShareDiagnostics,
                                                onClearDiagnostics = onClearDiagnostics,
                                                padding = padding,
                                            )
                                            AppSurface.Remote, AppSurface.Settings -> SettingsSurface(
                                                section = navigation.route,
                                                microphonePermissionGranted = microphonePermissionGranted,
                                                onRequestMicrophonePermission = onRequestMicrophonePermission,
                                                onConnect = onConnect,
                                                onScanPairingQr = onScanPairingQr,
                                                boxes = boxes,
                                                activeBoxName = activeBoxName,
                                                onAddBox = onAddBox,
                                                onRemoveBox = onRemoveBox,
                                                onConnectBox = onConnectBox,
                                                onDisconnectBox = onDisconnectBox,
                                                state = runtimeState,
                                                localServerState = localServerState,
                                                updateState = updateState,
                                                runtimeMode = runtimeMode,
                                                localEmbedding = localEmbedding,
                                                localAiState = localAiState,
                                                localCompanionStatus = localCompanionStatus,
                                                localCompanionTrusted = localCompanionTrusted,
                                                onOpenLocalCompanion = onOpenLocalCompanion,
                                                localModels = localModels,
                                                localModelBusy = localModelBusy,
                                                cloudModelState = cloudModelState,
                                                cloudModelBusy = cloudModelBusy,
                                                selectedTheme = selectedTheme,
                                                remoteBudgets = remoteBudgets,
                                                onSaveRemoteBudgets = onSaveRemoteBudgets,
                                                enrollmentPublicKey = enrollmentPublicKey,
                                                pinnedServerPublicKey = pinnedServerPublicKey,
                                                operationError = operationError,
                                                operationBusy = operationBusy,
                                                onCreateIdentity = onCreateIdentity,
                                                onPinServer = onPinServer,
                                                onReplaceServerPin = onReplaceServerPin,
                                                onRequestAssistantRole = onRequestAssistantRole,
                                                onCheckForUpdate = onCheckForUpdate,
                                                onSelectUpdate = onSelectUpdate,
                                                onSelectUpdateChannel = onSelectUpdateChannel,
                                                onDownloadUpdate = onDownloadUpdate,
                                                onInstallUpdate = onInstallUpdate,
                                                onSelectRuntimeMode = onSelectRuntimeMode,
                                                onSetLocalEmbeddingEnabled = onSetLocalEmbeddingEnabled,
                                                onImportLocalModel = onImportLocalModel,
                                                onSelectLocalModel = onSelectLocalModel,
                                                onUnloadLocalModel = onUnloadLocalModel,
                                                localSpeechState = localSpeechState,
                                                onTestLocalSpeech = onTestLocalSpeech,
                                                onStopLocalSpeech = onStopLocalSpeech,
                                                onRefreshLocalSpeech = onRefreshLocalSpeech,
                                                onInstallSpeechVoices = onInstallSpeechVoices,
                                                onOpenSpeechSettings = onOpenSpeechSettings,
                                                onConfigureCloudModel = onConfigureCloudModel,
                                                onClearCloudModelApiKey = onClearCloudModelApiKey,
                                                onCheckCloudConnection = onCheckCloudConnection,
                                                onNavigateSettings = { route -> navigation = navigation.selectRoute(route) },
                                                padding = padding,
                                            )
                                            AppSurface.About -> AboutSurface(sourceSha, padding)
                                        }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

internal fun AppRoute.surface(): AppSurface = when (this) {
    AppRoute.Chat -> AppSurface.Chat
    AppRoute.Voice -> AppSurface.Voice
    AppRoute.Logic -> AppSurface.Logic
    AppRoute.Health -> AppSurface.Health
    AppRoute.Projects -> AppSurface.Projects
    AppRoute.Scheduled -> AppSurface.Scheduled
    AppRoute.Connection -> AppSurface.Remote
    AppRoute.Appearance -> AppSurface.Themes
    AppRoute.Plugins -> AppSurface.Plugins
    AppRoute.ChatImport -> AppSurface.ChatImport
    AppRoute.RemoteChats -> AppSurface.RemoteChats
    AppRoute.Diagnostics -> AppSurface.Diagnostics
    AppRoute.About -> AppSurface.About
    AppRoute.Settings, AppRoute.Runtime, AppRoute.Permissions, AppRoute.Updates -> AppSurface.Settings
}

@Composable
private fun ZaraTopBar(
    selected: AppMenu,
    state: RuntimeState,
    localState: LocalServerState,
    drawerOpen: Boolean,
    onMenu: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.background,
        border = BorderStroke(1.dp, tokens.border),
    ) {
        Row(
            modifier = Modifier
                .fillMaxWidth()
                .windowInsetsPadding(WindowInsets.statusBars)
                .heightIn(min = 58.dp)
                .padding(horizontal = 12.dp, vertical = 6.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            IconButton(
                onClick = onMenu,
                modifier = Modifier.semantics {
                    contentDescription = "Open navigation menu"
                    stateDescription = if (drawerOpen) "Navigation drawer open" else "Navigation drawer closed"
                }
                    .testTag("zara.navigation.open-menu"),
            ) {
                Icon(
                    MenuIcon,
                    contentDescription = null,
                    tint = tokens.text,
                    modifier = Modifier.size(24.dp),
                )
            }
            Text(
                selected.label,
                modifier = Modifier.weight(1f)
                    .testTag("zara.menu.active.${selected.name.lowercase()}"),
                color = tokens.textMuted,
                style = MaterialTheme.typography.labelLarge,
            )
            Row(
                modifier = Modifier
                    .semantics(mergeDescendants = true) {
                        contentDescription = "Local runtime ${localState.phase.name.lowercase()}, " +
                            "remote connection ${state.server::class.simpleName?.lowercase()}"
                    },
            ) {
                StatusDot(if (localState.phase == LocalServerPhase.READY) tokens.success else tokens.warning)
                Spacer(Modifier.size(6.dp))
                StatusDot(connectionAccent(tokens, state.server))
            }
            Spacer(Modifier.size(8.dp))
            ZaraSigil(size = 34.dp)
        }
    }
}

@Composable
private fun ZaraDrawer(
    selected: AppMenu,
    drawerOpen: Boolean,
    state: RuntimeState,
    localState: LocalServerState,
    conversationState: ConversationState,
    projects: List<ProjectContext>,
    selectedProjectId: String?,
    onSelect: (AppMenu) -> Unit,
    onNewConversation: () -> Unit,
    onSelectConversation: (String) -> Unit,
    onTogglePinned: (String, Boolean) -> Unit,
    onRenameConversation: (String, String) -> Unit,
    onMoveConversationToProject: (String, String?) -> Unit,
    onOpenProjectChat: (String, String?) -> Unit,
    onOpenProjectsSurface: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var showAllPinned by rememberSaveable { mutableStateOf(false) }
    var showAllRecents by rememberSaveable { mutableStateOf(false) }
    ModalDrawerSheet(
        modifier = Modifier.fillMaxWidth(0.88f).widthIn(max = 360.dp)
            .testTag("zara.navigation.drawer-state")
            .semantics {
                contentDescription = if (drawerOpen) "Navigation drawer open" else "Navigation drawer closed"
            },
        drawerContainerColor = tokens.surfaceElevated,
        drawerContentColor = tokens.text,
    ) {
        Column(
            modifier = Modifier
                .fillMaxSize()
                .verticalScroll(rememberScrollState())
                .padding(horizontal = 12.dp, vertical = 18.dp),
        ) {
            Row(
                modifier = Modifier.fillMaxWidth().padding(horizontal = 10.dp, vertical = 8.dp),
                verticalAlignment = Alignment.CenterVertically,
            ) {
                ZaraSigil(size = 44.dp)
                Column(Modifier.padding(start = 12.dp).weight(1f)) {
                    Text("SYMBOLIC INTELLIGENCE", color = tokens.text, fontWeight = FontWeight.SemiBold)
                    Text("ON YOUR TERMS", color = tokens.textMuted, style = MaterialTheme.typography.labelSmall)
                }
                StatusDot(connectionAccent(tokens, state.server))
            }

            Spacer(Modifier.size(8.dp))
            AppMenu.entries.forEach { menu ->
                NavigationDrawerItem(
                    label = { Text(menu.label) },
                    icon = {
                        Icon(
                            menu.icon(),
                            contentDescription = null,
                            modifier = Modifier.size(22.dp),
                        )
                    },
                    selected = selected == menu,
                    onClick = { onSelect(menu) },
                    modifier = Modifier.testTag("zara.menu.${menu.name.lowercase()}"),
                    colors = NavigationDrawerItemDefaults.colors(
                        selectedContainerColor = tokens.ambientGlow,
                        unselectedContainerColor = Color.Transparent,
                        selectedTextColor = tokens.text,
                        unselectedTextColor = tokens.textMuted,
                        selectedIconColor = tokens.accentCyan,
                        unselectedIconColor = tokens.textMuted,
                    ),
                )
            }

            TextButton(
                onClick = onNewConversation,
                enabled = conversationState.loadFailure == null,
                modifier = Modifier.fillMaxWidth().padding(horizontal = 4.dp, vertical = 4.dp),
            ) {
                Text(
                    "＋  New chat",
                    modifier = Modifier.fillMaxWidth(),
                    color = tokens.accentCyan,
                    textAlign = TextAlign.Start,
                )
            }

            Spacer(Modifier.size(6.dp))
            DrawerDividerLabel("PROJECTS")
            val projectRows = projectDrawerItems(
                projects = projects,
                selectedProjectId = selectedProjectId,
                conversations = conversationState.conversations,
            )
            if (projectRows.isEmpty()) {
                DrawerHistoryEmpty(
                    "No projects yet",
                    "Create one in Workspace ▸ Projects",
                )
            } else {
                projectRows.forEach { item ->
                    key(item.project.id) {
                        ProjectDrawerRow(
                            item = item,
                            selectedConversationId = conversationState.selectedConversationId,
                            onOpenChat = onOpenProjectChat,
                            onSeeAll = onOpenProjectsSurface,
                        )
                    }
                }
            }

            conversationState.loadFailure?.let { failure ->
                DrawerHistoryEmpty("History unavailable", failure)
            }

            Spacer(Modifier.size(6.dp))
            DrawerDividerLabel("PINNED")
            if (conversationState.pinnedConversations.isEmpty()) {
                DrawerHistoryEmpty("No pinned conversations", "Pin a chat from its ⋮ menu")
            } else {
                val pinned = if (showAllPinned) {
                    conversationState.pinnedConversations
                } else {
                    conversationState.pinnedConversations.take(6)
                }
                pinned.forEach { conversation ->
                    key(conversation.id) {
                        ConversationDrawerRow(
                            conversation = conversation,
                            selected = conversation.id == conversationState.selectedConversationId,
                            projects = projects,
                            onSelect = onSelectConversation,
                            onTogglePinned = onTogglePinned,
                            onRenameConversation = onRenameConversation,
                            onMoveConversationToProject = onMoveConversationToProject,
                        )
                    }
                }
                if (conversationState.pinnedConversations.size > 6) {
                    HistoryExpansionAction(showAllPinned) { showAllPinned = !showAllPinned }
                }
            }

            Spacer(Modifier.size(10.dp))
            DrawerDividerLabel("RECENTS")
            if (conversationState.recentConversations.isEmpty()) {
                DrawerHistoryEmpty("No recent conversations", "Start a new chat")
            } else {
                val recents = if (showAllRecents) {
                    conversationState.recentConversations
                } else {
                    conversationState.recentConversations.take(10)
                }
                recents.forEach { conversation ->
                    key(conversation.id) {
                        ConversationDrawerRow(
                            conversation = conversation,
                            selected = conversation.id == conversationState.selectedConversationId,
                            projects = projects,
                            onSelect = onSelectConversation,
                            onTogglePinned = onTogglePinned,
                            onRenameConversation = onRenameConversation,
                            onMoveConversationToProject = onMoveConversationToProject,
                        )
                    }
                }
                if (conversationState.recentConversations.size > 10) {
                    HistoryExpansionAction(showAllRecents) { showAllRecents = !showAllRecents }
                }
            }

            Spacer(Modifier.weight(1f))
            Surface(
                color = tokens.surface,
                border = BorderStroke(1.dp, tokens.border),
                shape = MaterialTheme.shapes.medium,
                modifier = Modifier.fillMaxWidth(),
            ) {
                Column(modifier = Modifier.padding(12.dp)) {
                    Row(verticalAlignment = Alignment.CenterVertically) {
                        StatusDot(if (localState.phase == LocalServerPhase.READY) tokens.success else tokens.warning)
                        Text(
                            "local · ${localState.phase.name.lowercase()}",
                            modifier = Modifier.padding(start = 10.dp),
                            color = tokens.text,
                            style = MaterialTheme.typography.labelMedium,
                        )
                    }
                    Row(
                        modifier = Modifier.padding(top = 8.dp),
                        verticalAlignment = Alignment.CenterVertically,
                    ) {
                        StatusDot(connectionAccent(tokens, state.server))
                        Text(
                            "remote · ${connectionLabel(state.server)}",
                            modifier = Modifier.padding(start = 10.dp),
                            color = tokens.textMuted,
                            style = MaterialTheme.typography.labelMedium,
                        )
                    }
                }
            }
        }
    }
}

@Composable
private fun DrawerDividerLabel(label: String) {
    val tokens = LocalZaraTokens.current
    Text(
        label,
        modifier = Modifier.padding(horizontal = 10.dp, vertical = 4.dp),
        color = tokens.accentCyan,
        fontFamily = FontFamily.Monospace,
        fontSize = 10.sp,
        letterSpacing = 1.8.sp,
    )
}

@Composable
private fun DrawerHistoryEmpty(title: String, detail: String) {
    val tokens = LocalZaraTokens.current
    Column(Modifier.fillMaxWidth().padding(horizontal = 10.dp, vertical = 5.dp)) {
        Text(title, color = tokens.textMuted, style = MaterialTheme.typography.bodySmall)
        Text(detail, color = tokens.borderActive, style = MaterialTheme.typography.labelSmall)
    }
}

@Composable
private fun HistoryExpansionAction(
    expanded: Boolean,
    onClick: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    TextButton(
        onClick = onClick,
        modifier = Modifier.fillMaxWidth().padding(horizontal = 4.dp),
    ) {
        Text(
            if (expanded) "Show less" else "See all…",
            modifier = Modifier.fillMaxWidth(),
            color = tokens.textMuted,
            textAlign = TextAlign.Start,
        )
    }
}

@Composable
private fun ProjectDrawerRow(
    item: ProjectDrawerItem,
    selectedConversationId: String?,
    onOpenChat: (String, String?) -> Unit,
    onSeeAll: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var expanded by rememberSaveable(item.project.id) { mutableStateOf(item.active) }
    Column(
        modifier = Modifier
            .fillMaxWidth()
            .clip(MaterialTheme.shapes.medium)
            .background(if (item.active) tokens.ambientGlow else Color.Transparent)
            .padding(vertical = 2.dp),
    ) {
        Row(
            modifier = Modifier
                .fillMaxWidth()
                .clickable {
                    if (item.conversations.isNotEmpty()) {
                        expanded = !expanded
                    } else {
                        onOpenChat(item.project.id, null)
                    }
                }
                .padding(horizontal = 10.dp, vertical = 8.dp)
                .semantics {
                    contentDescription = if (expanded) "Collapse project ${item.project.name}" else "Expand project ${item.project.name}"
                }
                .testTag("zara.drawer.project.${item.project.id}"),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            Icon(
                FolderIcon,
                contentDescription = null,
                tint = if (item.active) tokens.accentCyan else tokens.textMuted,
                modifier = Modifier.size(18.dp),
            )
            Text(
                item.project.name,
                modifier = Modifier
                    .weight(1f)
                    .padding(start = 10.dp),
                color = if (item.active) tokens.text else tokens.textMuted,
                style = MaterialTheme.typography.bodyMedium,
                maxLines = 1,
            )
            if (item.conversations.isNotEmpty()) {
                Icon(
                    if (expanded) ExpandLessIcon else ExpandMoreIcon,
                    contentDescription = null,
                    tint = tokens.textMuted,
                    modifier = Modifier.size(16.dp),
                )
            }
        }
        if (expanded) {
            item.conversations.forEach { conversation ->
                Row(
                    modifier = Modifier
                        .fillMaxWidth()
                        .clickable { onOpenChat(item.project.id, conversation.id) }
                        .padding(start = 34.dp, end = 10.dp, top = 4.dp, bottom = 4.dp)
                        .semantics {
                            contentDescription = "Open project chat ${conversation.title}"
                        }
                        .testTag("zara.drawer.project-chat.${conversation.id}"),
                    verticalAlignment = Alignment.CenterVertically,
                ) {
                    Icon(
                        ChatBubbleIcon,
                        contentDescription = null,
                        tint = tokens.textMuted,
                        modifier = Modifier.size(14.dp),
                    )
                    Text(
                        conversation.title,
                        modifier = Modifier
                            .weight(1f)
                            .padding(start = 8.dp),
                        color = if (conversation.id == selectedConversationId) tokens.text else tokens.textMuted,
                        style = MaterialTheme.typography.bodySmall,
                        maxLines = 1,
                    )
                    StatusDot(
                        when (conversation.status) {
                            ConversationStatus.Running -> tokens.accentCyan
                            ConversationStatus.Success -> tokens.success
                            ConversationStatus.Failed, ConversationStatus.Interrupted -> tokens.error
                            ConversationStatus.Empty -> tokens.border
                        },
                    )
                }
            }
            TextButton(
                onClick = onSeeAll,
                modifier = Modifier
                    .fillMaxWidth()
                    .padding(start = 24.dp)
                    .testTag("zara.drawer.project-see-all.${item.project.id}"),
            ) {
                Text(
                    "See all in Projects",
                    color = tokens.accentCyan,
                    style = MaterialTheme.typography.labelMedium,
                    textAlign = TextAlign.Start,
                    modifier = Modifier.fillMaxWidth(),
                )
            }
        }
    }
}

@Composable
private fun ConversationDrawerRow(
    conversation: ConversationRecord,
    selected: Boolean,
    projects: List<ProjectContext>,
    onSelect: (String) -> Unit,
    onTogglePinned: (String, Boolean) -> Unit,
    onRenameConversation: (String, String) -> Unit,
    onMoveConversationToProject: (String, String?) -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var menuExpanded by rememberSaveable(conversation.id) { mutableStateOf(false) }
    var renameOpen by rememberSaveable(conversation.id) { mutableStateOf(false) }
    var renameDraft by rememberSaveable(conversation.id) { mutableStateOf(conversation.title) }
    var moveOpen by rememberSaveable(conversation.id) { mutableStateOf(false) }
    val projectName = conversation.projectId?.let { projectId ->
        projects.firstOrNull { it.id == projectId }?.name ?: "project"
    }
    val statusLabel = conversation.status.name.lowercase()
    val detail = listOfNotNull(projectName, statusLabel).joinToString(" · ")

    Surface(
        modifier = Modifier
            .fillMaxWidth()
            .padding(vertical = 2.dp)
            .clickable { onSelect(conversation.id) },
        color = if (selected) tokens.surface else Color.Transparent,
        border = if (selected) BorderStroke(1.dp, tokens.borderActive) else null,
        shape = MaterialTheme.shapes.medium,
    ) {
        Row(
            modifier = Modifier.fillMaxWidth().padding(start = 10.dp, top = 5.dp, bottom = 5.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            StatusDot(conversationStatusColor(tokens, conversation.status))
            Column(Modifier.padding(start = 9.dp).weight(1f)) {
                Text(conversation.title, color = tokens.text, style = MaterialTheme.typography.bodySmall)
                Text(detail, color = tokens.textMuted, style = MaterialTheme.typography.labelSmall)
            }
            Box {
                TextButton(
                    onClick = { menuExpanded = true },
                    modifier = Modifier.semantics {
                        contentDescription = "Actions for ${conversation.title}"
                    },
                ) {
                    Icon(
                        MoreVertIcon,
                        contentDescription = null,
                        tint = tokens.textMuted,
                        modifier = Modifier.size(18.dp),
                    )
                }
                DropdownMenu(
                    expanded = menuExpanded,
                    onDismissRequest = { menuExpanded = false },
                ) {
                    DropdownMenuItem(
                        text = { Text(if (conversation.pinned) "Unpin" else "Pin") },
                        onClick = {
                            menuExpanded = false
                            onTogglePinned(conversation.id, !conversation.pinned)
                        },
                    )
                    DropdownMenuItem(
                        text = { Text("Rename") },
                        onClick = {
                            menuExpanded = false
                            renameDraft = conversation.title
                            renameOpen = true
                        },
                    )
                    DropdownMenuItem(
                        text = { Text("Move to project") },
                        onClick = {
                            menuExpanded = false
                            moveOpen = true
                        },
                    )
                }
            }
        }
    }

    if (renameOpen) {
        AlertDialog(
            onDismissRequest = { renameOpen = false },
            title = { Text("Rename chat") },
            text = {
                OutlinedTextField(
                    value = renameDraft,
                    onValueChange = { renameDraft = it.take(120) },
                    singleLine = true,
                    label = { Text("Chat name") },
                )
            },
            confirmButton = {
                TextButton(
                    enabled = renameDraft.isNotBlank(),
                    onClick = {
                        onRenameConversation(conversation.id, renameDraft.trim())
                        renameOpen = false
                    },
                ) {
                    Text("Rename")
                }
            },
            dismissButton = {
                TextButton(onClick = { renameOpen = false }) { Text("Cancel") }
            },
        )
    }

    if (moveOpen) {
        AlertDialog(
            onDismissRequest = { moveOpen = false },
            title = { Text("Move chat to project") },
            text = {
                Column(
                    modifier = Modifier
                        .fillMaxWidth()
                        .heightIn(max = 360.dp)
                        .verticalScroll(rememberScrollState()),
                ) {
                    TextButton(
                        onClick = {
                            onMoveConversationToProject(conversation.id, null)
                            moveOpen = false
                        },
                        modifier = Modifier.fillMaxWidth(),
                    ) {
                        Text(
                            "No project",
                            modifier = Modifier.fillMaxWidth(),
                            textAlign = TextAlign.Start,
                        )
                    }
                    projects.forEach { project ->
                        TextButton(
                            onClick = {
                                onMoveConversationToProject(conversation.id, project.id)
                                moveOpen = false
                            },
                            modifier = Modifier.fillMaxWidth(),
                        ) {
                            Text(
                                project.name,
                                modifier = Modifier.fillMaxWidth(),
                                textAlign = TextAlign.Start,
                            )
                        }
                    }
                }
            },
            confirmButton = {
                TextButton(onClick = { moveOpen = false }) { Text("Cancel") }
            },
        )
    }
}

private fun conversationStatusColor(
    tokens: ZaraSemanticTokens,
    status: ConversationStatus,
): Color = when (status) {
    ConversationStatus.Empty -> tokens.border
    ConversationStatus.Running -> tokens.accentCyan
    ConversationStatus.Success -> tokens.success
    ConversationStatus.Failed -> tokens.error
    ConversationStatus.Interrupted -> tokens.warning
}

/** One tool run the daemon is holding for a user decision (desktop ApprovalBar row). */
data class ApprovalPrompt(
    val toolRunId: String,
    val toolName: String,
    val prompt: String,
)

private val approvalPolicyItems = listOf(
    "ask" to "Ask",
    "allow_all" to "Allow all",
)

private val approvalPolicyDescriptions = mapOf(
    "ask" to "Prompt before tools with side effects",
    "allow_all" to "Allow every command in this chat without asking (YOLO)",
)

private val fileAccessModeItems = listOf(
    "ask" to "Ask",
    "sandbox" to "Sandbox",
    "readonly" to "Read-only",
    "full" to "Full access",
)

@Composable
private fun ChatSurface(
    state: RuntimeState,
    runtimeMode: RuntimeMode,
    localServerState: LocalServerState,
    conversation: ConversationRecord?,
    project: ProjectContext?,
    turnFailure: TurnFailure?,
    operationBusy: Boolean,
    onSendText: (String, ConversationRecord, ProjectContext?) -> Unit,
    steeringEntries: List<SteeringQueue.Entry> = emptyList(),
    onSteer: (String, ConversationRecord, ProjectContext?) -> Unit = { _, _, _ -> },
    onRemoveSteering: (String) -> Unit = {},
    onSendSteeringNow: (String) -> Unit = {},
    onRetryTurn: (String) -> Unit,
    onReconnectRemote: () -> Unit,
    onOpenDiagnostics: () -> Unit,
    onCopyChatErrorDetails: (String) -> Boolean,
    onCopyCodeSnippet: (String) -> Boolean,
    onForkTurn: (Int) -> Unit = {},
    onCancelTextReply: () -> Unit,
    onVoiceMode: () -> Unit,
    symbolicMode: Boolean,
    onToggleSymbolicMode: () -> Unit,
    padding: PaddingValues,
    dictating: Boolean = false,
    onMicToggle: (() -> Unit)? = null,
    dictationDraft: String? = null,
    pendingApprovals: List<ApprovalPrompt> = emptyList(),
    approvalInputs: Map<String, String> = emptyMap(),
    expandedApprovalRuns: Set<String> = emptySet(),
    decidedApprovalRuns: Set<String> = emptySet(),
    permissionsAvailable: Boolean = false,
    approvalPolicy: String = "ask",
    fileMode: String = "sandbox",
    allowedToolCount: Int = 0,
    onApprovalExpand: (ApprovalPrompt) -> Unit = {},
    onAllowOnce: (ApprovalPrompt) -> Unit = {},
    onAllowAlways: (ApprovalPrompt) -> Unit = {},
    onApprovalPolicySelected: (String) -> Unit = {},
    onFileModeSelected: (String) -> Unit = {},
    contextUsage: ContextUsageSnapshot? = null,
    contextCompactBusy: Boolean = false,
    onToggleContextAutoCompact: () -> Unit = {},
    onCompactContext: () -> Unit = {},
    providerCatalog: ApprovalReceipt.ProviderCatalog? = null,
    providerBusy: Boolean = false,
    providerLocalModel: String? = null,
    onProviderSelected: (String, String?) -> Unit = { _, _ -> },
    conversationPin: ApprovalReceipt.ConversationPinSnapshot? = null,
    skillCatalog: ApprovalReceipt.SkillCatalog? = null,
    chatSkills: List<String>? = null,
    chatModelBusy: Boolean = false,
    chatSkillsBusy: Boolean = false,
    onChatModelPinned: (String, String?) -> Unit = { _, _ -> },
    onChatSkillsSelected: (List<String>?) -> Unit = {},
) {
    var input by rememberSaveable { mutableStateOf("") }
    val remoteReady = state.server is ServerConnection.Connected &&
        state.enrollment == EnrollmentReadiness.Ready
    val localReady = localServerState.phase == LocalServerPhase.READY
    val ready = conversation != null && (remoteReady || localReady)
    val tokens = LocalZaraTokens.current
    val items = chatListItems(conversation)
    if (dictationDraft != null) {
        LaunchedEffect(dictationDraft) {
            input = dictationDraft
        }
    }

    Column(
        modifier = Modifier
            .fillMaxSize()
            .padding(padding)
            .padding(horizontal = 16.dp),
    ) {
        project?.let { ProjectBreadcrumb(it) }
        if (items.isEmpty()) {
            Box(
                modifier = Modifier
                    .fillMaxWidth()
                    .weight(1f),
                contentAlignment = Alignment.Center,
            ) {
                Column(horizontalAlignment = Alignment.CenterHorizontally) {
                    ZaraSigil(size = 104.dp)
                    Text(
                        "SYMBOLIC INTELLIGENCE",
                        modifier = Modifier.padding(top = 20.dp),
                        color = tokens.text,
                        fontFamily = FontFamily.Monospace,
                        fontWeight = FontWeight.SemiBold,
                        letterSpacing = 2.sp,
                    )
                    Text(
                        "ON YOUR TERMS",
                        modifier = Modifier.padding(top = 5.dp),
                        color = tokens.textMuted,
                        fontFamily = FontFamily.Monospace,
                        fontSize = 11.sp,
                        letterSpacing = 3.sp,
                    )
                    Row(
                        modifier = Modifier.padding(top = 18.dp),
                        horizontalArrangement = Arrangement.spacedBy(8.dp),
                    ) {
                        StatusPill(enrollmentLabel(state.enrollment))
                        StatusPill(connectionLabel(state.server))
                    }
                }
            }
        } else {
            val turns = checkNotNull(conversation).turns
            LazyColumn(
                modifier = Modifier
                    .fillMaxWidth()
                    .weight(1f),
                reverseLayout = true,
                verticalArrangement = Arrangement.spacedBy(12.dp),
            ) {
                items(
                    items = items.asReversed(),
                    key = { it.key },
                    contentType = { it::class },
                ) { item ->
                    when (item) {
                        is ChatListItem.Turn -> {
                            val turn = turns[item.turnIndex]
                            Column(modifier = Modifier.fillMaxWidth()) {
                                Row(
                                    modifier = Modifier.fillMaxWidth(),
                                    horizontalArrangement = Arrangement.End,
                                    verticalAlignment = Alignment.CenterVertically,
                                ) {
                                    UserMessage(turn.userText)
                                    IconButton(
                                        onClick = { onForkTurn(item.turnIndex) },
                                        modifier = Modifier.size(30.dp),
                                    ) {
                                        Icon(
                                            CallSplitIcon,
                                            contentDescription = "Fork conversation",
                                            tint = tokens.textMuted,
                                            modifier = Modifier.size(16.dp),
                                        )
                                    }
                                }
                                when {
                                    item.showFailure && turnFailure != null ->
                                        TurnFailureCard(
                                            failure = turnFailure,
                                            userText = turn.userText,
                                            onRetry = onRetryTurn,
                                            onReconnect = onReconnectRemote,
                                            onOpenDiagnostics = onOpenDiagnostics,
                                        )
                                    turn.assistantText != null ->
                                        AssistantMessage(
                                            text = turn.assistantText,
                                            success = turn.success != false,
                                            activity = turn.activity,
                                            running = turn.success == null,
                                            onCopyCodeSnippet = onCopyCodeSnippet,
                                        )
                                    turn.success == null -> Unit
                                }
                                if (turn.success == false) {
                                    ChatErrorDetailsAction(turn.errorDetails, onCopyChatErrorDetails)
                                }
                            }
                        }
                        is ChatListItem.Typing -> {
                            val turn = turns[item.turnIndex]
                            Column(modifier = Modifier.fillMaxWidth()) {
                                if (turn.assistantText == null) {
                                    AssistantPendingMessage()
                                } else {
                                    TypingIndicator()
                                }
                            }
                        }
                    }
                }
            }
        }

        SteeringQueueStrip(
            entries = steeringEntries,
            onRemove = onRemoveSteering,
            onSendNow = onSendSteeringNow,
        )
        pendingApprovals.forEach { prompt ->
            ApprovalCard(
                prompt = prompt,
                inputs = approvalInputs[prompt.toolRunId],
                expanded = prompt.toolRunId in expandedApprovalRuns,
                decided = prompt.toolRunId in decidedApprovalRuns,
                onExpand = { onApprovalExpand(prompt) },
                onAllowOnce = { onAllowOnce(prompt) },
                onAllowAlways = { onAllowAlways(prompt) },
            )
        }
        CompactComposer(
            value = input,
            onValueChange = { input = it },
            ready = ready,
            operationBusy = operationBusy,
            symbolicMode = symbolicMode,
            onToggleSymbolicMode = onToggleSymbolicMode,
            onVoiceMode = onVoiceMode,
            onSend = {
                val message = input.trim()
                if (message.isNotEmpty() && conversation != null) {
                    input = ""
                    if (operationBusy) onSteer(message, conversation, project)
                    else onSendText(message, conversation, project)
                }
            },
            onQueue = {
                val message = input.trim()
                if (message.isNotEmpty() && conversation != null) {
                    input = ""
                    onSteer(message, conversation, project)
                }
            },
            onCancelReply = onCancelTextReply,
            dictating = dictating,
            onMicToggle = onMicToggle,
            permissionsAvailable = permissionsAvailable,
            approvalPolicy = approvalPolicy,
            fileMode = fileMode,
            allowedToolCount = allowedToolCount,
            onApprovalPolicySelected = onApprovalPolicySelected,
            onFileModeSelected = onFileModeSelected,
            contextUsage = contextUsage,
            contextCompactBusy = contextCompactBusy,
            onToggleContextAutoCompact = onToggleContextAutoCompact,
            onCompactContext = onCompactContext,
            providerCatalog = providerCatalog,
            providerBusy = providerBusy,
            providerLocalModel = providerLocalModel,
            providerRemoteMode = runtimeMode == RuntimeMode.Remote,
            onProviderSelected = onProviderSelected,
            conversationPin = conversationPin,
            skillCatalog = skillCatalog,
            chatSkills = chatSkills,
            chatModelBusy = chatModelBusy,
            chatSkillsBusy = chatSkillsBusy,
            onChatModelPinned = onChatModelPinned,
            onChatSkillsSelected = onChatSkillsSelected,
        )
        Text(
            chatFooter(
                mode = runtimeMode,
                server = state.server,
                enrollment = state.enrollment,
            ),
            modifier = Modifier.fillMaxWidth().padding(top = 7.dp, bottom = 10.dp),
            color = tokens.textMuted,
            textAlign = TextAlign.Center,
            fontFamily = FontFamily.Monospace,
            fontSize = 9.sp,
            letterSpacing = 1.6.sp,
        )
    }
}

@Composable
private fun TypingIndicator() {
    val tokens = LocalZaraTokens.current
    val alpha = rememberInfiniteTransition(label = "typing")
        .animateFloat(
            initialValue = 0.2f,
            targetValue = 1f,
            animationSpec = infiniteRepeatable(
                animation = tween(durationMillis = 650, easing = LinearEasing),
                repeatMode = RepeatMode.Reverse,
            ),
            label = "typing-alpha",
        ).value
    Text(
        "▍▍▍",
        modifier = Modifier.fillMaxWidth(),
        color = tokens.accentCyan.copy(alpha = alpha),
        fontFamily = FontFamily.Monospace,
        fontSize = 11.sp,
        letterSpacing = 2.sp,
    )
}

@Composable
private fun AssistantPendingMessage() {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surface,
        border = BorderStroke(1.dp, tokens.accentCyan),
        shape = MaterialTheme.shapes.large,
        modifier = Modifier.fillMaxWidth(),
    ) {
        Row(
            modifier = Modifier.padding(16.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            StatusDot(tokens.accentCyan)
            Text(
                "Working…",
                modifier = Modifier.padding(start = 10.dp),
                color = tokens.textMuted,
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.labelMedium,
            )
        }
    }
}

@Composable
private fun SteeringQueueStrip(
    entries: List<SteeringQueue.Entry>,
    onRemove: (String) -> Unit,
    onSendNow: (String) -> Unit,
) {
    if (entries.isEmpty()) return
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surfaceElevated,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.large,
        modifier = Modifier
            .fillMaxWidth()
            .padding(bottom = 6.dp)
            .testTag("zara.steering.queue"),
    ) {
        Column(
            modifier = Modifier.fillMaxWidth().padding(horizontal = 12.dp, vertical = 8.dp),
            verticalArrangement = Arrangement.spacedBy(4.dp),
        ) {
            Text(
                "Queued for after this reply (${entries.size})",
                color = tokens.textMuted,
                fontFamily = FontFamily.Monospace,
                fontSize = 10.sp,
                letterSpacing = 1.sp,
            )
            entries.forEach { entry ->
                Row(
                    modifier = Modifier
                        .fillMaxWidth()
                        .testTag("zara.steering.chip"),
                    verticalAlignment = Alignment.CenterVertically,
                    horizontalArrangement = Arrangement.spacedBy(6.dp),
                ) {
                    Text(
                        entry.text,
                        modifier = Modifier.weight(1f),
                        color = tokens.text,
                        maxLines = 2,
                        overflow = TextOverflow.Ellipsis,
                        fontFamily = FontFamily.Monospace,
                        fontSize = 12.sp,
                    )
                    IconButton(
                        onClick = { onRemove(entry.id) },
                        modifier = Modifier.semantics {
                            contentDescription = "Remove queued message"
                        },
                    ) {
                        Icon(
                            CloseIcon,
                            contentDescription = null,
                            tint = tokens.textMuted,
                        )
                    }
                    IconButton(
                        onClick = { onSendNow(entry.id) },
                        modifier = Modifier.semantics {
                            contentDescription = "Send now queued message ${entry.text}"
                        }.testTag("zara.steering.send-now"),
                    ) {
                        Icon(
                            SendIcon,
                            contentDescription = null,
                            tint = tokens.primary,
                        )
                    }
                }
            }
        }
    }
}

@Composable
private fun CompactComposer(
    value: String,
    onValueChange: (String) -> Unit,
    ready: Boolean,
    operationBusy: Boolean,
    symbolicMode: Boolean,
    onToggleSymbolicMode: () -> Unit,
    onVoiceMode: () -> Unit,
    onCancelReply: () -> Unit,
    onSend: () -> Unit,
    onQueue: () -> Unit = {},
    dictating: Boolean = false,
    onMicToggle: (() -> Unit)? = null,
    permissionsAvailable: Boolean = false,
    approvalPolicy: String = "ask",
    fileMode: String = "sandbox",
    allowedToolCount: Int = 0,
    onApprovalPolicySelected: (String) -> Unit = {},
    onFileModeSelected: (String) -> Unit = {},
    contextUsage: ContextUsageSnapshot? = null,
    contextCompactBusy: Boolean = false,
    onToggleContextAutoCompact: () -> Unit = {},
    onCompactContext: () -> Unit = {},
    providerCatalog: ApprovalReceipt.ProviderCatalog? = null,
    providerBusy: Boolean = false,
    providerLocalModel: String? = null,
    providerRemoteMode: Boolean = false,
    onProviderSelected: (String, String?) -> Unit = { _, _ -> },
    conversationPin: ApprovalReceipt.ConversationPinSnapshot? = null,
    skillCatalog: ApprovalReceipt.SkillCatalog? = null,
    chatSkills: List<String>? = null,
    chatModelBusy: Boolean = false,
    chatSkillsBusy: Boolean = false,
    onChatModelPinned: (String, String?) -> Unit = { _, _ -> },
    onChatSkillsSelected: (List<String>?) -> Unit = {},
) {
    val tokens = LocalZaraTokens.current
    Surface(
        modifier = Modifier.fillMaxWidth(),
        color = tokens.surfaceInput,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.extraLarge,
    ) {
        Column(
            modifier = Modifier.fillMaxWidth().padding(horizontal = 5.dp, vertical = 3.dp),
        ) {
            OutlinedTextField(
                value = value,
                onValueChange = onValueChange,
                modifier = Modifier.fillMaxWidth(),
                enabled = ready,
                minLines = 1,
                maxLines = 4,
                placeholder = {
                    Text(
                        when {
                            dictating -> "Listening…"
                            ready -> "Ask anything…"
                            else -> "Open Settings → Connection"
                        },
                        color = tokens.textMuted,
                    )
                },
                shape = MaterialTheme.shapes.large,
                colors = fieldColors(),
            )
            Row(
                modifier = Modifier.fillMaxWidth(),
                verticalAlignment = Alignment.CenterVertically,
                horizontalArrangement = Arrangement.spacedBy(2.dp),
            ) {
                IconButton(
                    onClick = onMicToggle ?: {},
                    enabled = ready && onMicToggle != null && !dictating,
                    modifier = Modifier.semantics {
                        contentDescription = when {
                            dictating -> "Stop dictation"
                            onMicToggle == null -> "Dictation unavailable on this device"
                            else -> "Dictate message"
                        }
                    }.testTag("zara.composer.dictate"),
                ) {
                    Icon(
                        if (onMicToggle == null) MicOffIcon else MicIcon,
                        contentDescription = null,
                        tint = when {
                            dictating -> tokens.accentCyan
                            onMicToggle == null || !ready -> tokens.textMuted.copy(alpha = 0.4f)
                            else -> tokens.textMuted
                        },
                    )
                }
                IconButton(
                    onClick = onToggleSymbolicMode,
                    enabled = ready && !operationBusy,
                    modifier = Modifier.semantics {
                        contentDescription = if (symbolicMode) {
                            "Symbolic mode on — runs the symbolic runtime only"
                        } else {
                            "Symbolic mode off — tap to run the symbolic runtime only"
                        }
                    }.testTag("zara.composer.tool-mode"),
                ) {
                    Icon(
                        CodeIcon,
                        contentDescription = null,
                        tint = if (symbolicMode) tokens.accentMagenta else tokens.textMuted,
                    )
                }
                IconButton(
                    onClick = onVoiceMode,
                    enabled = ready,
                    modifier = Modifier.semantics {
                        contentDescription = "Open voice mode"
                    }.testTag("zara.composer.voice-mode"),
                ) {
                    Icon(
                        VoiceModeIcon,
                        contentDescription = null,
                        tint = if (ready) tokens.accentCyan else tokens.textMuted,
                    )
                }
                ProviderGadgetChip(
                    catalog = providerCatalog,
                    busy = providerBusy,
                    localModel = providerLocalModel,
                    remoteMode = providerRemoteMode,
                    enabled = ready,
                    onProviderSelected = onProviderSelected,
                )
                ChatModelChip(
                    catalog = providerCatalog,
                    pin = conversationPin,
                    remoteMode = providerRemoteMode,
                    busy = chatModelBusy,
                    enabled = ready,
                    onModelPinned = onChatModelPinned,
                )
                ChatSkillsChip(
                    catalog = skillCatalog,
                    chatSkills = chatSkills,
                    remoteMode = providerRemoteMode,
                    busy = chatSkillsBusy,
                    enabled = ready,
                    onSkillsSelected = onChatSkillsSelected,
                )
                PermissionChip(
                    available = permissionsAvailable,
                    approvalPolicy = approvalPolicy,
                    fileMode = fileMode,
                    allowedToolCount = allowedToolCount,
                    enabled = ready,
                    onApprovalPolicySelected = onApprovalPolicySelected,
                    onFileModeSelected = onFileModeSelected,
                )
                ContextMeterChip(
                    usage = contextUsage,
                    enabled = ready && !contextCompactBusy,
                    onLongClick = onToggleContextAutoCompact,
                )
                IconButton(
                    onClick = onCompactContext,
                    enabled = ready && !contextCompactBusy && contextUsage?.compactionSupported == true,
                    modifier = Modifier.semantics {
                        contentDescription = when {
                            contextUsage != null && !contextUsage.compactionSupported ->
                                "Context compaction unavailable on this projection runtime"
                            else -> "Compact conversation context"
                        }
                    }.testTag("zara.composer.compact"),
                ) {
                    val compactEnabled =
                        ready && !contextCompactBusy && contextUsage?.compactionSupported == true
                    Icon(
                        CompactIcon,
                        contentDescription = null,
                        tint = if (compactEnabled) tokens.textMuted else tokens.textMuted.copy(alpha = 0.4f),
                    )
                }
                Spacer(Modifier.weight(1f))
                if (operationBusy && value.isNotBlank()) {
                    IconButton(
                        onClick = onQueue,
                        modifier = Modifier.semantics {
                            contentDescription = "Queue message for after this reply"
                        }.testTag("zara.steering.enqueue"),
                    ) {
                        Icon(
                            SendIcon,
                            contentDescription = null,
                            tint = tokens.primary,
                        )
                    }
                }
                IconButton(
                    onClick = if (operationBusy) onCancelReply else onSend,
                    enabled = if (operationBusy) true else ready && value.isNotBlank(),
                    modifier = Modifier.semantics {
                        contentDescription = if (operationBusy) "Stop reply" else "Send message"
                    }.testTag("zara.composer.send"),
                ) {
                    Icon(
                        if (operationBusy) StopIcon else SendIcon,
                        contentDescription = null,
                        tint = if (operationBusy || (ready && value.isNotBlank())) tokens.primary else tokens.textMuted,
                    )
                }
            }
        }
    }
}

@Composable
private fun ApprovalCard(
    prompt: ApprovalPrompt,
    inputs: String?,
    expanded: Boolean,
    decided: Boolean,
    onExpand: () -> Unit,
    onAllowOnce: () -> Unit,
    onAllowAlways: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    val inputsText = inputs?.ifBlank { "No inputs recorded" } ?: "Inputs not fetched yet"
    Surface(
        color = tokens.surfaceElevated,
        border = BorderStroke(1.dp, tokens.accentCyan),
        shape = MaterialTheme.shapes.large,
        modifier = Modifier
            .fillMaxWidth()
            .padding(bottom = 6.dp)
            .testTag("zara.approval.card"),
    ) {
        Column(
            modifier = Modifier.fillMaxWidth().padding(horizontal = 12.dp, vertical = 8.dp),
            verticalArrangement = Arrangement.spacedBy(4.dp),
        ) {
            Row(
                verticalAlignment = Alignment.CenterVertically,
                horizontalArrangement = Arrangement.spacedBy(4.dp),
            ) {
                Text(
                    "${prompt.toolName}: ${prompt.prompt.ifBlank { "Approve this tool?" }}",
                    modifier = Modifier.weight(1f),
                    color = tokens.text,
                    maxLines = 2,
                    overflow = TextOverflow.Ellipsis,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 12.sp,
                )
                IconButton(
                    onClick = onExpand,
                    modifier = Modifier.semantics {
                        contentDescription = if (expanded) {
                            "Hide tool inputs"
                        } else {
                            "Show tool inputs for ${prompt.toolName}"
                        }
                    }.testTag("zara.approval.expand"),
                ) {
                    Icon(
                        if (expanded) ExpandLessIcon else ExpandMoreIcon,
                        contentDescription = null,
                        tint = tokens.textMuted,
                    )
                }
            }
            if (expanded) {
                Text(
                    inputsText,
                    color = tokens.textMuted,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 11.sp,
                )
            }
            Row(horizontalArrangement = Arrangement.spacedBy(8.dp)) {
                Button(
                    onClick = onAllowOnce,
                    enabled = !decided,
                    modifier = Modifier.semantics {
                        contentDescription = "Allow once ${prompt.toolName}"
                    }.testTag("zara.approval.allow-once"),
                ) {
                    Text("Allow once", style = MaterialTheme.typography.labelMedium)
                }
                Button(
                    onClick = onAllowAlways,
                    enabled = !decided,
                    modifier = Modifier.semantics {
                        contentDescription = "Always allow ${prompt.toolName}"
                    }.testTag("zara.approval.allow-always"),
                ) {
                    Text("Always allow", style = MaterialTheme.typography.labelMedium)
                }
            }
        }
    }
}

@Composable
private fun ContextMeterChip(
    usage: ContextUsageSnapshot?,
    enabled: Boolean,
    onLongClick: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    val percent = usage?.takeIf { it.budgetTokens > 0L }?.let {
        ((it.usedTokens * 100) / it.budgetTokens).toInt()
    }
    Box(
        modifier = Modifier
            .clip(MaterialTheme.shapes.small)
            .pointerInput(enabled, usage) {
                detectTapGestures(
                    onLongPress = {
                        if (enabled) onLongClick()
                    },
                )
            }
            .testTag("zara.composer.context-meter")
            .semantics {
                contentDescription = contextMeterDescription(usage)
            },
    ) {
        Text(
            text = if (percent == null) "–" else "$percent%",
            color = when {
                usage == null || !usage.compactionSupported -> tokens.textMuted.copy(alpha = 0.5f)
                !usage.autoCompact -> tokens.textMuted
                percent != null && percent >= 100 -> tokens.error
                percent != null && percent >= usage.autoCompactThresholdPct -> tokens.warning
                else -> tokens.textMuted
            },
            fontFamily = FontFamily.Monospace,
            fontSize = 11.sp,
            letterSpacing = 0.5.sp,
        )
    }
}

private fun contextMeterDescription(usage: ContextUsageSnapshot?): String = when {
    usage == null -> "Context usage unavailable"
    !usage.compactionSupported ->
        "Projection runtime: context usage not tracked, compaction unavailable"
    usage.budgetTokens <= 0L -> "Context usage unavailable"
    else -> {
        val percent = ((usage.usedTokens * 100) / usage.budgetTokens).toInt()
        val mode = if (usage.autoCompact) {
            "auto-compaction on at ${usage.autoCompactThresholdPct} percent, long-press to turn off"
        } else {
            "auto-compaction off, long-press to turn on"
        }
        "Context: ${usage.usedTokens} of ${usage.budgetTokens} tokens, $percent percent. $mode."
    }
}

@Composable
private fun PermissionChip(
    available: Boolean,
    approvalPolicy: String,
    fileMode: String,
    allowedToolCount: Int,
    enabled: Boolean,
    onApprovalPolicySelected: (String) -> Unit,
    onFileModeSelected: (String) -> Unit,
) {
    if (!available) return
    val tokens = LocalZaraTokens.current
    var menuOpen by rememberSaveable { mutableStateOf(false) }
    val policyLabel = approvalPolicyItems
        .firstOrNull { it.first == approvalPolicy }?.second ?: approvalPolicy
    val fileLabel = fileAccessModeItems
        .firstOrNull { it.first == fileMode }?.second ?: fileMode
    val summary = buildString {
        append("Permissions: ")
        append(policyLabel)
        if (allowedToolCount > 0) append(" — $allowedToolCount tool(s) always allowed")
        append(" — files: ")
        append(fileLabel)
    }
    Box {
        IconButton(
            onClick = { menuOpen = true },
            enabled = enabled,
            modifier = Modifier.semantics {
                contentDescription = summary
            }.testTag("zara.permissions.chip"),
        ) {
            Icon(
                PermissionsIcon,
                contentDescription = null,
                tint = if (enabled) tokens.accentCyan else tokens.textMuted,
            )
        }
        DropdownMenu(expanded = menuOpen, onDismissRequest = { menuOpen = false }) {
            DropdownMenuItem(
                text = {
                    Text(
                        "Approvals for this chat",
                        color = tokens.textMuted,
                        fontFamily = FontFamily.Monospace,
                        fontSize = 10.sp,
                    )
                },
                enabled = false,
                onClick = {},
            )
            approvalPolicyItems.forEach { (policy, label) ->
                DropdownMenuItem(
                    text = {
                        Text(
                            "$label — ${approvalPolicyDescriptions[policy]}",
                            color = tokens.text,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 11.sp,
                        )
                    },
                    leadingIcon = {
                        if (approvalPolicy == policy) {
                            Icon(CheckIcon, contentDescription = null, tint = tokens.accentCyan)
                        }
                    },
                    onClick = {
                        menuOpen = false
                        onApprovalPolicySelected(policy)
                    },
                )
            }
            DropdownMenuItem(
                text = {
                    Text(
                        "File access for this chat",
                        color = tokens.textMuted,
                        fontFamily = FontFamily.Monospace,
                        fontSize = 10.sp,
                    )
                },
                enabled = false,
                onClick = {},
            )
            fileAccessModeItems.forEach { (mode, label) ->
                DropdownMenuItem(
                    text = {
                        Text(
                            label,
                            color = tokens.text,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 11.sp,
                        )
                    },
                    leadingIcon = {
                        if (fileMode == mode) {
                            Icon(CheckIcon, contentDescription = null, tint = tokens.accentCyan)
                        }
                    },
                    onClick = {
                        menuOpen = false
                        onFileModeSelected(mode)
                    },
                )
            }
        }
    }
}

/**
 * Provider gadget in the composer row (issue #619). Remote mode opens the
 * daemon provider catalog; Local/Symbolic modes stay honest by naming the
 * on-device model and refusing to claim daemon provider switching.
 */
@Composable
private fun ProviderGadgetChip(
    catalog: ApprovalReceipt.ProviderCatalog?,
    busy: Boolean,
    localModel: String?,
    remoteMode: Boolean,
    enabled: Boolean,
    onProviderSelected: (String, String?) -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var menuOpen by rememberSaveable { mutableStateOf(false) }
    val activeProvider = catalog?.activeProvider
    val activeModel = catalog?.activeModel
    val summary = when {
        !remoteMode -> "Model: on-device${localModel?.let { " $it" } ?: ""} — provider switching is a remote-runtime capability"
        catalog == null -> "Model: connect to a remote runtime to load providers"
        activeProvider == null -> "Model: remote providers available"
        else -> "Model: ${ZaraProviders.LABELS[activeProvider] ?: activeProvider}/${activeModel ?: "default"}"
    }
    Box {
        IconButton(
            onClick = { menuOpen = true },
            enabled = enabled && remoteMode && catalog != null && !busy,
            modifier = Modifier.semantics {
                contentDescription = summary
            }.testTag("zara.composer.provider"),
        ) {
            Icon(
                ProviderChipIcon,
                contentDescription = null,
                tint = when {
                    !enabled -> tokens.textMuted.copy(alpha = 0.4f)
                    remoteMode && catalog != null -> tokens.accentCyan
                    else -> tokens.textMuted
                },
            )
        }
        if (remoteMode && catalog != null) {
            DropdownMenu(expanded = menuOpen, onDismissRequest = { menuOpen = false }) {
                DropdownMenuItem(
                    text = {
                        Text(
                            "Model for this session",
                            color = tokens.textMuted,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 10.sp,
                        )
                    },
                    enabled = false,
                    onClick = {},
                )
                catalog.providers.forEach { entry ->
                    DropdownMenuItem(
                        text = {
                            Text(
                                "${ZaraProviders.LABELS[entry.id] ?: entry.id} — needs API key",
                                color = tokens.textMuted,
                                fontFamily = FontFamily.Monospace,
                                fontSize = 10.sp,
                            )
                        },
                        enabled = false,
                        onClick = {},
                    )
                    entry.models.forEach { model ->
                        DropdownMenuItem(
                            text = {
                                Text(
                                    model,
                                    color = tokens.text,
                                    fontFamily = FontFamily.Monospace,
                                    fontSize = 11.sp,
                                )
                            },
                            leadingIcon = {
                                if (entry.id == activeProvider && model == activeModel) {
                                    Icon(CheckIcon, contentDescription = null, tint = tokens.accentCyan)
                                }
                            },
                            onClick = {
                                menuOpen = false
                                onProviderSelected(entry.id, model)
                            },
                        )
                    }
                }
            }
        }
    }
}

/**
 * Per-chat model chip (settings_providers_pages parity): pins the picked
 * provider/model snapshot onto the open chat only and shows its resolved
 * provider/model/endpoint/key source, mirroring the desktop Providers page.
 */
@Composable
private fun ChatModelChip(
    catalog: ApprovalReceipt.ProviderCatalog?,
    pin: ApprovalReceipt.ConversationPinSnapshot?,
    remoteMode: Boolean,
    busy: Boolean,
    enabled: Boolean,
    onModelPinned: (String, String?) -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var menuOpen by rememberSaveable { mutableStateOf(false) }
    val summary = when {
        !remoteMode -> "Chat model: on-device — pinning is a remote-runtime capability"
        pin == null -> "Chat model: inherits the default provider/model"
        else -> "Chat model: ${ZaraProviders.LABELS[pin.provider] ?: pin.provider}/${pin.model.ifBlank { "default" }}" +
            " — endpoint ${pin.endpoint.ifBlank { "default" }}, key source ${pin.keySource.ifBlank { "default" }}"
    }
    Box {
        IconButton(
            onClick = { menuOpen = true },
            enabled = enabled && remoteMode && catalog != null && !busy,
            modifier = Modifier.semantics {
                contentDescription = summary
            }.testTag("zara.composer.chatModel"),
        ) {
            Icon(
                ProviderChipIcon,
                contentDescription = null,
                tint = when {
                    pin != null -> tokens.accentCyan
                    else -> tokens.textMuted
                },
            )
        }
        if (remoteMode && catalog != null) {
            DropdownMenu(expanded = menuOpen, onDismissRequest = { menuOpen = false }) {
                DropdownMenuItem(
                    text = {
                        Text(
                            summary,
                            color = tokens.textMuted,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 10.sp,
                        )
                    },
                    enabled = false,
                    onClick = {},
                )
                DropdownMenuItem(
                    text = {
                        Text(
                            "Model for this chat",
                            color = tokens.textMuted,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 10.sp,
                        )
                    },
                    enabled = false,
                    onClick = {},
                )
                catalog.providers.forEach { entry ->
                    entry.models.forEach { model ->
                        DropdownMenuItem(
                            text = {
                                Text(
                                    "${ZaraProviders.LABELS[entry.id] ?: entry.id}/$model",
                                    color = tokens.text,
                                    fontFamily = FontFamily.Monospace,
                                    fontSize = 11.sp,
                                )
                            },
                            leadingIcon = {
                                if (entry.id == pin?.provider && model == pin.model) {
                                    Icon(CheckIcon, contentDescription = null, tint = tokens.accentCyan)
                                }
                            },
                            onClick = {
                                menuOpen = false
                                onModelPinned(entry.id, model)
                            },
                        )
                    }
                }
            }
        }
    }
}

/**
 * Per-chat skills chip (settings_providers_pages parity): scopes the open
 * chat's loaded skills to the picked names; "Inherit default skills" clears
 * the pin and inherits the discovered default selection.
 */
@Composable
private fun ChatSkillsChip(
    catalog: ApprovalReceipt.SkillCatalog?,
    chatSkills: List<String>?,
    remoteMode: Boolean,
    busy: Boolean,
    enabled: Boolean,
    onSkillsSelected: (List<String>?) -> Unit,
) {
    val tokens = LocalZaraTokens.current
    var menuOpen by rememberSaveable { mutableStateOf(false) }
    val pinnedSkills = chatSkills.orEmpty()
    val summary = when {
        !remoteMode -> "Chat skills: on-device — selection is a remote-runtime capability"
        catalog == null -> "Chat skills: connect to a remote runtime to load the catalog"
        pinnedSkills.isEmpty() -> "Chat skills: inherit default skills"
        else -> "Chat skills: ${pinnedSkills.joinToString(", ")}"
    }
    Box {
        IconButton(
            onClick = { menuOpen = true },
            enabled = enabled && remoteMode && catalog != null && !busy,
            modifier = Modifier.semantics {
                contentDescription = summary
            }.testTag("zara.composer.chatSkills"),
        ) {
            Icon(
                CodeIcon,
                contentDescription = null,
                tint = when {
                    pinnedSkills.isNotEmpty() -> tokens.accentCyan
                    else -> tokens.textMuted
                },
            )
        }
        if (remoteMode && catalog != null) {
            DropdownMenu(expanded = menuOpen, onDismissRequest = { menuOpen = false }) {
                DropdownMenuItem(
                    text = {
                        Text(
                            summary,
                            color = tokens.textMuted,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 10.sp,
                        )
                    },
                    enabled = false,
                    onClick = {},
                )
                DropdownMenuItem(
                    text = {
                        Text(
                            "Inherit default skills",
                            color = tokens.text,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 11.sp,
                        )
                    },
                    onClick = {
                        menuOpen = false
                        onSkillsSelected(null)
                    },
                )
                catalog.skills.forEach { entry ->
                    DropdownMenuItem(
                        text = {
                            Text(
                                entry.name,
                                color = tokens.text,
                                fontFamily = FontFamily.Monospace,
                                fontSize = 11.sp,
                            )
                        },
                        leadingIcon = {
                            if (entry.name in pinnedSkills) {
                                Icon(CheckIcon, contentDescription = null, tint = tokens.accentCyan)
                            }
                        },
                        onClick = {
                            menuOpen = false
                            onSkillsSelected((pinnedSkills + entry.name).distinct())
                        },
                    )
                }
            }
        }
    }
}

/** Layered-arc provider glyph (24dp monochrome, desktop `provider` icon mirror). */
private val ProviderChipIcon: ImageVector = ImageVector.Builder(    name = "ZaraProvider",
    defaultWidth = 24.dp,
    defaultHeight = 24.dp,
    viewportWidth = 24f,
    viewportHeight = 24f,
).addPath(
    pathData = addPathNodes(
        "M3 8c0-2.2 2.5-4 5.5-2.5C10.5 3.5 14 4 14 8" +
            "M3 8h5.5v8.5M6.5 16.5h4",
    ),
    name = "Provider",
    fill = SolidColor(Color.Black),
).build()

/** Lock+person permissions glyph (24dp monochrome, desktop `permissions` icon mirror). */
private val PermissionsIcon: ImageVector = ImageVector.Builder(
    name = "ZaraPermissions",
    defaultWidth = 24.dp,
    defaultHeight = 24.dp,
    viewportWidth = 24f,
    viewportHeight = 24f,
).addPath(
    pathData = addPathNodes(
        "M6.5 2.5a4 4 0 0 0-4 4V12h2V6.5a2 2 0 0 1 4 0V12h2V6.5a4 4 0 0 0-4-4z" +
            "M2 10h9v11H2zM17.5 12.5c2.21 0 4-1.79 4-4s-1.79-4-4-4-4 1.79-4 4 1.79 4 4 4z" +
            "M22 21v-1.5c0-2-2.67-3-4.5-3s-4.5 1-4.5 3V21h9z",
    ),
    name = "Permissions",
    fill = SolidColor(Color.Black),
).build()

@Composable
private fun UserMessage(text: String) {
    val tokens = LocalZaraTokens.current
    // Wrap-content row: the caller (the chat turn's fork row) owns the
    // fillMaxWidth and end arrangement; a nested fillMaxWidth here would
    // starve the trailing fork icon to zero width.
    Row(horizontalArrangement = Arrangement.End) {
        Surface(
            color = tokens.surfaceElevated,
            border = BorderStroke(1.dp, tokens.borderActive),
            shape = MaterialTheme.shapes.large,
            modifier = Modifier.widthIn(max = 320.dp),
        ) {
            Text(text, modifier = Modifier.padding(14.dp), color = tokens.text)
        }
    }
}

@Composable
private fun AssistantMessage(
    text: String,
    success: Boolean,
    activity: List<TurnActivityBlock> = emptyList(),
    running: Boolean = false,
    onCopyCodeSnippet: (String) -> Boolean = { false },
) {
    val tokens = LocalZaraTokens.current
    val activityExpansionMemory = remember { TurnActivityExpansionMemory() }
    val blocksState = remember(activity) { TurnActivityBlocksState(activity, activityExpansionMemory) }
    val orgNodes = remember(text) { parseOrgDocument(text) }
    // Full-width column, no bubble wrapper (#444 parity): assistant output
    // spans the chat column like the desktop renderer; failures stay
    // signaled by the ASSISTANT ERROR label color.
    Column(Modifier.fillMaxWidth().padding(16.dp)) {
        Row(verticalAlignment = Alignment.CenterVertically) {
            ZaraSigil(size = 26.dp)
            Text(
                if (success) "ASSISTANT" else "ASSISTANT ERROR",
                modifier = Modifier.padding(start = 9.dp),
                color = if (success) tokens.accentCyan else tokens.error,
                fontFamily = FontFamily.Monospace,
                fontSize = 10.sp,
                letterSpacing = 1.4.sp,
            )
        }
        OrgDocument(
            nodes = orgNodes,
            onCopyCodeSnippet = onCopyCodeSnippet,
            modifier = Modifier.padding(top = 12.dp),
        )
        if (blocksState.hasActivity) {
            ActivityBlocks(
                state = blocksState,
                modifier = Modifier.padding(top = 12.dp),
            )
        }
    }
}

@Composable
private fun ActivityBlocks(state: TurnActivityBlocksState, modifier: Modifier = Modifier) {
    val tokens = LocalZaraTokens.current
    Column(modifier = modifier.animateContentSize()) {
        Row(
            modifier = Modifier
                .fillMaxWidth()
                .clip(MaterialTheme.shapes.small)
                .clickable { state.toggle() }
                .padding(vertical = 6.dp),
            verticalAlignment = Alignment.CenterVertically,
        ) {
            Icon(
                ThoughtIcon,
                contentDescription = null,
                tint = tokens.accentMagenta,
                modifier = Modifier.size(15.dp),
            )
            Text(
                state.chipLabel.orEmpty(),
                modifier = Modifier
                    .weight(1f)
                    .padding(start = 8.dp)
                    .semantics {
                        if (state.expanded) {
                            contentDescription = "Collapse activity"
                        } else {
                            contentDescription = "Expand activity"
                        }
                    },                color = tokens.textMuted,
                fontFamily = FontFamily.Monospace,
                fontSize = 10.sp,
                letterSpacing = 0.8.sp,
            )
            Icon(
                if (state.expanded) ExpandLessIcon else ExpandMoreIcon,
                contentDescription = null,
                tint = tokens.textMuted,
                modifier = Modifier.size(18.dp),
            )
        }
        if (state.expanded) {
            state.visibleBlocks.forEach { block ->
                val kind = block.kind
                val expanded = state.isRowExpanded(block)
                val command = kind as? TurnActivityBlock.Kind.Command
                Column(modifier = Modifier.fillMaxWidth()) {
                    Row(
                        modifier = Modifier
                            .fillMaxWidth()
                            .clip(MaterialTheme.shapes.small)
                            .clickable(
                                onClickLabel = if (expanded) "collapse" else "expand",
                                onClick = { state.toggleRow(block) },
                            )
                            .padding(vertical = 4.dp)
                            .testTag(
                                if (command != null) "zara.activity.command-row" else "zara.activity.thought-row"
                            ),
                        verticalAlignment = Alignment.Top,
                    ) {
                        Icon(
                            kind.icon(),
                            contentDescription = null,
                            tint = when (kind) {
                                is TurnActivityBlock.Kind.Thought -> tokens.accentMagenta
                                is TurnActivityBlock.Kind.Command -> when (kind.state) {
                                    TurnActivityBlock.CommandState.Succeeded -> tokens.success
                                    TurnActivityBlock.CommandState.Failed -> tokens.error
                                    TurnActivityBlock.CommandState.Cancelled -> tokens.warning
                                    else -> tokens.accentCyan
                                }
                            },
                            modifier = Modifier.size(15.dp),
                        )
                        Text(
                            if (kind is TurnActivityBlock.Kind.Thought && !expanded) kind.preview() else kind.label(),
                            modifier = Modifier
                                .padding(start = 8.dp)
                                .semantics {
                                    if (command != null) {
                                        contentDescription =
                                            "Command ${command.toolName} ${command.state.name.lowercase()}" +
                                                if (expanded) ", collapse" else ", expand"
                                    }
                                },
                            color = if (kind is TurnActivityBlock.Kind.Thought) tokens.textMuted else tokens.text,
                            fontFamily = FontFamily.Monospace,
                            fontSize = 11.sp,
                        )
                    }
                    if (expanded) {
                        ActivityBlockDetail(
                            kind,
                            modifier = Modifier.padding(start = 23.dp, top = 2.dp, bottom = 4.dp),
                        )
                    }
                }
            }
        }
    }
}

@Composable
private fun ActivityBlockDetail(kind: TurnActivityBlock.Kind, modifier: Modifier = Modifier) {
    val tokens = LocalZaraTokens.current
    when (kind) {
        is TurnActivityBlock.Kind.Thought -> ActivityDetailText(
            kind.text,
            color = tokens.textMuted,
            modifier = modifier.testTag("zara.activity.thought-detail"),
        )
        is TurnActivityBlock.Kind.Command -> Column(modifier = modifier.testTag("zara.activity.command-detail")) {
            kind.inputs?.let { ActivityDetailSection("Inputs", it) }
            kind.output?.let { ActivityDetailSection("Output", it, Modifier.padding(top = 4.dp)) }
            kind.diff?.let { ActivityDiff(it, Modifier.padding(top = 4.dp)) }
        }
    }
}

@Composable
private fun ActivityDetailSection(label: String, text: String, modifier: Modifier = Modifier) {
    val tokens = LocalZaraTokens.current
    Column(modifier = modifier) {
        Text(
            label,
            color = tokens.textMuted,
            fontFamily = FontFamily.Monospace,
            fontSize = 9.sp,
            letterSpacing = 0.8.sp,
        )
        ActivityDetailText(text, color = tokens.text)
    }
}

@Composable
private fun ActivityDetailText(text: String, color: Color, modifier: Modifier = Modifier) {
    Text(
        text,
        modifier = modifier,
        color = color,
        fontFamily = FontFamily.Monospace,
        fontSize = 11.sp,
    )
}

@Composable
private fun ActivityDiff(diff: String, modifier: Modifier = Modifier) {
    val tokens = LocalZaraTokens.current
    Column(modifier = modifier.testTag("zara.activity.diff")) {
        Text(
            "Diff",
            color = tokens.textMuted,
            fontFamily = FontFamily.Monospace,
            fontSize = 9.sp,
            letterSpacing = 0.8.sp,
        )
        Surface(
            color = tokens.surfaceElevated,
            border = BorderStroke(1.dp, tokens.border),
            shape = MaterialTheme.shapes.small,
            modifier = Modifier.padding(top = 4.dp),
        ) {
            Column(Modifier.padding(8.dp)) {
                val (rendered, withheld) = diffRenderSlice(diff)
                rendered.forEach { line ->
                    Text(
                        line.ifEmpty { " " },
                        color = when (diffLineRole(line)) {
                            DiffLineRole.Addition -> tokens.success
                            DiffLineRole.Deletion -> tokens.error
                            DiffLineRole.Hunk -> tokens.warning
                            DiffLineRole.Meta -> tokens.textMuted
                            DiffLineRole.Context -> tokens.text
                        },
                        fontFamily = FontFamily.Monospace,
                        fontSize = 10.sp,
                    )
                }
                withheld?.let { remaining ->
                    Text(
                        "… $remaining more lines",
                        color = tokens.textMuted,
                        fontFamily = FontFamily.Monospace,
                        fontSize = 10.sp,
                    )
                }
            }
        }
    }
}

@Composable
private fun ChatErrorDetailsAction(details: String?, onCopy: (String) -> Boolean) {
    val tokens = LocalZaraTokens.current
    if (details == null) {
        Text("Error details were not saved for this message.", color = tokens.textMuted, fontSize = 12.sp)
        return
    }
    var copied by remember(details) { mutableStateOf<Boolean?>(null) }
    TextButton(onClick = { copied = onCopy(details) }) { Text("Copy error details") }
    copied?.let { success ->
        Text(
            if (success) "Error details copied" else "Could not copy error details",
            color = if (success) tokens.success else tokens.error,
            modifier = Modifier.semantics { liveRegion = LiveRegionMode.Polite },
            fontSize = 12.sp,
        )
    }
}

@Composable
private fun VoiceSurface(
    state: RuntimeState,
    microphonePermissionGranted: Boolean,
    runtimeMode: RuntimeMode,
    localServerReady: Boolean,
    cloudModelReady: Boolean,
    voiceStreamState: VoiceStreamState?,
    voiceStreamFailure: String?,
    operationError: String?,
    operationBusy: Boolean,
    voiceLoopState: VoiceLoopState,
    loopTranscript: String?,
    loopError: String?,
    handsFree: Boolean,
    voiceRendererId: String,
    onQueryVoiceRenderer: () -> Unit,
    onRequestMicrophonePermission: () -> Unit,
    onStartVoice: () -> Unit,
    onStopVoice: () -> Unit,
    onCancelVoice: () -> Unit,
    onOrbTap: () -> Unit,
    onToggleHandsFree: (Boolean) -> Unit,
    padding: PaddingValues,
) {
    val tokens = LocalZaraTokens.current
    val voiceRenderer = VoiceRendererRegistry.resolve(voiceRendererId)
    val loopReady = canStartManualVoice(
        state = state,
        microphonePermissionGranted = microphonePermissionGranted,
        mode = runtimeMode,
        localServerReady = localServerReady,
        cloudModelReady = cloudModelReady,
    )
    val orbActive = voiceLoopState != VoiceLoopState.Idle && voiceLoopState != VoiceLoopState.Error

    androidx.compose.runtime.LaunchedEffect(Unit) { onQueryVoiceRenderer() }

    Box(
        modifier = Modifier
            .fillMaxSize()
            .padding(padding),
        contentAlignment = Alignment.Center,
    ) {
        Column(
            horizontalAlignment = Alignment.CenterHorizontally,
            modifier = Modifier.fillMaxWidth().padding(horizontal = 24.dp),
        ) {
            Box(
                modifier = Modifier
                    .clickable(enabled = !operationBusy && (loopReady || orbActive)) { onOrbTap() }
                    .testTag("zara.voice.orb"),
                contentAlignment = Alignment.Center,
            ) {
                voiceRenderer.Render(
                    state = voiceLoopState.toOrbState(),
                    tokens = tokens,
                    reducedGlow = false,
                )
                Icon(
                    when {
                        voiceLoopState == VoiceLoopState.Listening -> StopIcon
                        orbActive -> WaveformIcon
                        else -> MicIcon
                    },
                    contentDescription = null,
                    tint = tokens.text,
                    modifier = Modifier.size(46.dp),
                )
            }
            Text(
                voiceLoopState.name.lowercase(),
                modifier = Modifier.padding(top = 18.dp),
                color = tokens.accentCyan,
                fontFamily = FontFamily.Monospace,
                fontSize = 12.sp,
                letterSpacing = 3.sp,
            )
            Text(
                loopTranscript?.takeIf { it.isNotBlank() } ?: "tap the orb and speak",
                modifier = Modifier
                    .padding(top = 10.dp)
                    .fillMaxWidth(),
                color = if (loopTranscript?.isNotBlank() == true) tokens.text else tokens.textMuted,
                textAlign = TextAlign.Center,
                style = MaterialTheme.typography.bodyLarge,
                maxLines = 4,
            )
            Row(
                modifier = Modifier.padding(top = 20.dp),
                horizontalArrangement = Arrangement.spacedBy(10.dp),
            ) {
                IconButton(
                    onClick = { onToggleHandsFree(!handsFree) },
                    modifier = Modifier
                        .semantics { contentDescription = if (handsFree) "Hands-free loop on" else "Hands-free loop off" }
                        .testTag("zara.voice.hands-free"),
                ) {
                    Icon(
                        if (handsFree) AutoRenewIcon else PauseCircleIcon,
                        contentDescription = null,
                        tint = if (handsFree) tokens.accentCyan else tokens.textMuted,
                    )
                }
                IconButton(
                    onClick = onCancelVoice,
                    enabled = orbActive,
                    modifier = Modifier.semantics { contentDescription = "Cancel voice session" },
                ) {
                    Icon(CloseIcon, contentDescription = null, tint = tokens.textMuted)
                }
                IconButton(
                    onClick = onStopVoice,
                    enabled = voiceLoopState == VoiceLoopState.Listening,
                    modifier = Modifier.semantics { contentDescription = "Stop and send" },
                ) {
                    Icon(StopIcon, contentDescription = null, tint = tokens.primary)
                }
            }
            when {
                !microphonePermissionGranted -> {
                    Spacer(Modifier.size(10.dp))
                    PrimaryAction("Grant microphone permission", !operationBusy, onRequestMicrophonePermission)
                }
                !loopReady && !orbActive -> {
                    Spacer(Modifier.size(10.dp))
                    MutedNotice(
                        "Voice needs a ready local symbolic runtime, an authenticated Zara server, " +
                            "or an enabled Remote model provider for the selected mode.",
                    )
                }
            }
            loopError?.let {
                Spacer(Modifier.size(10.dp))
                ErrorBanner(it)
            }
            voiceStreamFailure?.let {
                Spacer(Modifier.size(10.dp))
                ErrorBanner(it)
            }
            operationError?.let {
                Spacer(Modifier.size(10.dp))
                ErrorBanner(it)
            }
        }
    }
}

private fun VoiceLoopState.toOrbState(): OrbState = OrbState.valueOf(name)

@Composable
private fun ConnectionControls(
    state: RuntimeState,
    operationBusy: Boolean,
    onConnect: (String) -> Unit,
    onScanPairingQr: () -> Unit = {},
) {
    var endpoint by rememberSaveable {
        mutableStateOf(state.configuredProfile?.endpoint.orEmpty())
    }
    SectionCard("STATUS") {
        KeyValueRow("connection", connectionLabel(state.server))
        KeyValueRow("enrollment", enrollmentLabel(state.enrollment))
        KeyValueRow("session", state.sessionId ?: "none")
    }
    SectionCard("DIRECT ENDPOINT") {
        OutlinedTextField(
            value = endpoint,
            onValueChange = { endpoint = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("tcp://host:port") },
            enabled = !operationBusy && canRequestConnect(state.server),
            singleLine = true,
            colors = fieldColors(),
        )
        if (state.enrollment != EnrollmentReadiness.Ready) {
            MutedNotice("Complete the identity and server trust steps above first.")
        }
        PrimaryAction(
            label = if (operationBusy) "Connecting…" else "Connect",
            enabled = endpoint.isNotBlank() &&
                state.enrollment == EnrollmentReadiness.Ready &&
                canRequestConnect(state.server) &&
                !operationBusy,
            onClick = { onConnect(endpoint) },
        )
        SecondaryAction("Scan pairing QR", !operationBusy, onScanPairingQr)
    }
}

@Composable
private fun BoxPickerControls(
    boxes: List<BoxEntry>,
    activeBoxName: String?,
    enrollmentReady: Boolean,
    operationBusy: Boolean,
    onAddBox: (BoxEntry) -> Unit,
    onRemoveBox: (String) -> Unit,
    onConnectBox: (String) -> Unit,
    onDisconnectBox: (String) -> Unit,
) {
    SectionCard("BOXES") {
        if (boxes.isEmpty()) {
            MutedNotice("No remote boxes yet. Add an SSH box to reach a remote daemon off-LAN.")
        }
        boxes.forEach { box ->
            val tunnelUp = box.name == activeBoxName
            KeyValueRow(box.name, "${box.sshDestination}:${box.sshPort} -> ${box.remotePort}")
            KeyValueRow("state", if (tunnelUp) "tunnel active" else "idle")
            if (tunnelUp) {
                SecondaryAction("Disconnect", !operationBusy) { onDisconnectBox(box.name) }
            } else {
                PrimaryAction(
                    label = "Connect",
                    enabled = enrollmentReady && !operationBusy,
                    onClick = { onConnectBox(box.name) },
                )
            }
            SecondaryAction("Remove", !operationBusy) { onRemoveBox(box.name) }
        }
        var name by rememberSaveable { mutableStateOf("") }
        var host by rememberSaveable { mutableStateOf("") }
        var user by rememberSaveable { mutableStateOf("") }
        var sshPort by rememberSaveable { mutableStateOf(DEFAULT_BOX_SSH_PORT.toString()) }
        var remotePort by rememberSaveable { mutableStateOf(DEFAULT_BOX_REMOTE_PORT.toString()) }
        val addFailure = try {
            BoxEntry.create(
                name = name,
                host = host,
                user = user.takeIf { it.isNotBlank() },
                sshPort = sshPort.toIntOrNull() ?: 0,
                remotePort = remotePort.toIntOrNull() ?: 0,
            )
            null
        } catch (error: IllegalArgumentException) {
            error.message
        }
        OutlinedTextField(
            value = name,
            onValueChange = { name = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("Box name") },
            enabled = !operationBusy,
            singleLine = true,
            colors = fieldColors(),
        )
        OutlinedTextField(
            value = host,
            onValueChange = { host = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("SSH host") },
            enabled = !operationBusy,
            singleLine = true,
            colors = fieldColors(),
        )
        OutlinedTextField(
            value = user,
            onValueChange = { user = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("SSH user (optional)") },
            enabled = !operationBusy,
            singleLine = true,
            colors = fieldColors(),
        )
        OutlinedTextField(
            value = sshPort,
            onValueChange = { sshPort = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("SSH port") },
            enabled = !operationBusy,
            singleLine = true,
            colors = fieldColors(),
        )
        OutlinedTextField(
            value = remotePort,
            onValueChange = { remotePort = it },
            modifier = Modifier.fillMaxWidth(),
            label = { Text("Daemon port") },
            enabled = !operationBusy,
            singleLine = true,
            colors = fieldColors(),
        )
        if (addFailure != null) {
            MutedNotice(addFailure)
        }
        PrimaryAction(
            label = "Add box",
            enabled = addFailure == null && !operationBusy,
            onClick = {
                onAddBox(
                    BoxEntry.create(
                        name = name,
                        host = host,
                        user = user.takeIf { it.isNotBlank() },
                        sshPort = sshPort.toInt(),
                        remotePort = remotePort.toInt(),
                    ),
                )
                name = ""
                host = ""
                user = ""
                sshPort = DEFAULT_BOX_SSH_PORT.toString()
                remotePort = DEFAULT_BOX_REMOTE_PORT.toString()
            },
        )
        MutedNotice("Tunnels provide SSH reachability only; ZARA/1 CURVE trust stays end-to-end.")
    }
}

@Composable
private fun SettingsSurface(
    section: AppRoute,
    microphonePermissionGranted: Boolean,
    onRequestMicrophonePermission: () -> Unit,
    onConnect: (String) -> Unit,
    onScanPairingQr: () -> Unit = {},
    boxes: List<BoxEntry> = emptyList(),
    activeBoxName: String? = null,
    onAddBox: (BoxEntry) -> Unit = {},
    onRemoveBox: (String) -> Unit = {},
    onConnectBox: (String) -> Unit = {},
    onDisconnectBox: (String) -> Unit = {},
    state: RuntimeState,
    localServerState: LocalServerState,
    updateState: UpdateState,
    runtimeMode: RuntimeMode,
    localEmbedding: LocalEmbeddingConfiguration,
    localAiState: LocalAiState,
    localModels: List<LocalModelSpec>,
    localModelBusy: Boolean,
    cloudModelState: CloudModelState,
    cloudModelBusy: Boolean,
    selectedTheme: ZaraTheme,
    enrollmentPublicKey: String?,
    pinnedServerPublicKey: String?,
    operationError: String?,
    operationBusy: Boolean,
    onCreateIdentity: () -> Unit,
    onPinServer: (String) -> Unit,
    onReplaceServerPin: (String) -> Unit,
    onRequestAssistantRole: () -> Unit,
    onCheckForUpdate: () -> Unit,
    onSelectUpdate: (String) -> Unit,
    onSelectUpdateChannel: (UpdateChannel) -> Unit = {},
    onDownloadUpdate: () -> Unit,
    onInstallUpdate: () -> Unit,
    onSelectRuntimeMode: (RuntimeMode) -> Unit,
    onSetLocalEmbeddingEnabled: (Boolean) -> Unit,
    onImportLocalModel: (String, String, LocalModelQuantization, Int, LocalModelBackend) -> Unit,
    onSelectLocalModel: (String, String) -> Unit,
    onUnloadLocalModel: () -> Unit,
    onConfigureCloudModel: (CloudModelConfig, String?) -> Unit,
    onClearCloudModelApiKey: () -> Unit,
    remoteBudgets: RemoteBudgetSettings,
    onSaveRemoteBudgets: (Int, Int) -> Unit,
    localCompanionStatus: String,
    localCompanionTrusted: Boolean,
    onOpenLocalCompanion: () -> Unit,
    onCheckCloudConnection: () -> Unit,
    localSpeechState: LocalTtsState,
    onTestLocalSpeech: () -> Unit,
    onStopLocalSpeech: () -> Unit,
    onRefreshLocalSpeech: () -> Unit,
    onInstallSpeechVoices: () -> Unit,
    onOpenSpeechSettings: () -> Unit,
    onNavigateSettings: (AppRoute) -> Unit,
    padding: PaddingValues,
) {
    var serverPin by rememberSaveable { mutableStateOf("") }
    var replacementServerPin by rememberSaveable { mutableStateOf("") }
    var showServerPinReplacement by rememberSaveable { mutableStateOf(false) }
    var showAssistantHelp by rememberSaveable { mutableStateOf(false) }
    val tokens = LocalZaraTokens.current

    ScreenBody(padding) {
        if (section != AppRoute.Settings) {
            TextButton(onClick = { onNavigateSettings(AppRoute.Settings) }) {
                Text("‹ Settings")
            }
        }
        ScreenTitle(
            if (section == AppRoute.Settings) "Settings" else section.label,
            if (section == AppRoute.Settings) "Private, explicit, device-first controls" else "Settings",
        )
        when (section) {
            AppRoute.Settings -> {
                SettingsOverviewContent(
                    runtimeMode = runtimeMode,
                    localAiState = localAiState,
                    localModels = localModels,
                    runtimeState = state,
                    microphonePermissionGranted = microphonePermissionGranted,
                    selectedTheme = selectedTheme,
                    updateState = updateState,
                    onNavigate = onNavigateSettings,
                )
            }
            AppRoute.Runtime -> {
                SectionCard("LOCAL RUNTIME") {
                    KeyValueRow("state", localServerState.phase.name.lowercase())
                    KeyValueRow("generation", localServerState.generation.toString())
                    KeyValueRow("knowledge sources", localServerState.loadedSources.size.toString())
                    MutedNotice("The symbolic runtime is app-private and works with no account or network.")
                    localServerState.failure?.let { ErrorBanner(it) }
                }
                SectionCard("CHAT ROUTING") {
                    RuntimeMode.entries.forEach { mode ->
                        Row(
                            modifier = Modifier
                                .fillMaxWidth()
                                .selectable(
                                    selected = mode == runtimeMode,
                                    onClick = { onSelectRuntimeMode(mode) },
                                )
                                .padding(vertical = 4.dp),
                            verticalAlignment = Alignment.CenterVertically,
                        ) {
                            RadioButton(
                                selected = mode == runtimeMode,
                                onClick = { onSelectRuntimeMode(mode) },
                            )
                            Column(modifier = Modifier.padding(start = 8.dp)) {
                                Text(
                                    mode.name,
                                    color = if (mode == runtimeMode) tokens.text else tokens.textMuted,
                                )
                                Text(
                                    when (mode) {
                                        RuntimeMode.Auto -> "Prefer authenticated remote; fall back to local"
                                        RuntimeMode.Symbolic -> "Prolog/tools/KB only; never call a model or provider"
                                        RuntimeMode.Local -> "Prolog first, then the verified on-device model; never use network inference"
                                        RuntimeMode.Remote -> "Require an authenticated remote session or configured remote provider"
                                    },
                                    color = tokens.textMuted,
                                    style = MaterialTheme.typography.bodySmall,
                                )
                            }
                        }
                    }
                }
                LocalSpeechSettingsCard(
                    state = localSpeechState,
                    onTest = onTestLocalSpeech,
                    onStop = onStopLocalSpeech,
                    onRefresh = onRefreshLocalSpeech,
                    onInstallVoices = onInstallSpeechVoices,
                    onOpenSettings = onOpenSpeechSettings,
                )
                LocalModelSettingsCard(
                    state = localAiState,
                    models = localModels,
                    busy = localModelBusy,
                    onImport = onImportLocalModel,
                    onSelect = onSelectLocalModel,
                    onUnload = onUnloadLocalModel,
                    companionStatus = localCompanionStatus,
                    companionTrusted = localCompanionTrusted,
                    onOpenCompanion = onOpenLocalCompanion,
                )
                RemoteModelSettingsCard(
                    state = cloudModelState,
                    busy = cloudModelBusy,
                    onConfigure = onConfigureCloudModel,
                    onClearApiKey = onClearCloudModelApiKey,
                    onCheckConnection = onCheckCloudConnection,
                )
                SectionCard("LOCAL EMBEDDINGS") {
                    Row(
                        modifier = Modifier.fillMaxWidth(),
                        verticalAlignment = Alignment.CenterVertically,
                    ) {
                        Column(modifier = Modifier.weight(1f)) {
                            Text("Semantic indexing", color = tokens.text)
                            Text(
                                "On-device only",
                                color = tokens.textMuted,
                                style = MaterialTheme.typography.bodySmall,
                            )
                        }
                        Switch(
                            checked = localEmbedding.enabled,
                            onCheckedChange = onSetLocalEmbeddingEnabled,
                        )
                    }
                    KeyValueRow("model", localEmbedding.modelVersion)
                    KeyValueRow("dimensions", localEmbedding.dimensions.toString())
                    MutedNotice("Turning this off returns no vectors and prevents local semantic indexing.")
                }
            }
            AppRoute.Permissions -> {
                SectionCard("ASSISTANT") {
                    KeyValueRow("role", assistantRoleLabel(state.assistantRole))
                    when (state.assistantRole) {
                        AssistantRole.NotYetAssessed -> MutedNotice("Checking Android Assistant role availability.")
                        AssistantRole.Held -> MutedNotice("Zara is the current Android Assistant.")
                        AssistantRole.NotHeld -> {
                            PrimaryAction("Make Zara assistant", !operationBusy, onRequestAssistantRole)
                            TextButton(onClick = { showAssistantHelp = !showAssistantHelp }) {
                                Text(if (showAssistantHelp) "Hide Samsung setup help" else "Samsung setup help")
                            }
                            if (showAssistantHelp) {
                                Text(
                                    samsungAssistantSetupGuidance(),
                                    color = tokens.textMuted,
                                    style = MaterialTheme.typography.bodySmall,
                                )
                            }
                        }
                        AssistantRole.PlatformUnavailable ->
                            MutedNotice("This Android configuration does not expose the public Assistant role.")
                    }
                }
                SectionCard("MICROPHONE") {
                    KeyValueRow("permission", if (microphonePermissionGranted) "granted" else "required")
                    if (!microphonePermissionGranted) {
                        PrimaryAction("Grant microphone permission", !operationBusy, onRequestMicrophonePermission)
                    }
                    MutedNotice("Permission allows voice capture; opening this tab does not start listening.")
                }
            }
            AppRoute.Connection -> {
                SectionCard("IDENTITY") {
                    KeyValueRow("enrollment", enrollmentLabel(state.enrollment))
                    enrollmentPublicKey?.let {
                        Text("CLIENT PUBLIC KEY", color = tokens.accentCyan, style = MaterialTheme.typography.labelSmall)
                        SelectionContainer {
                            Text(
                                it,
                                modifier = Modifier.fillMaxWidth().padding(top = 6.dp),
                                color = tokens.text,
                                fontFamily = FontFamily.Monospace,
                                style = MaterialTheme.typography.bodySmall,
                            )
                        }
                        MutedNotice("Enroll only this public key on the server. The private key remains in Android Keystore-backed storage.")
                    }
                    when (state.enrollment) {
                        EnrollmentReadiness.Unenrolled -> PrimaryAction(
                            "Create client identity",
                            !operationBusy,
                            onCreateIdentity,
                        )
                        EnrollmentReadiness.AwaitingServerPin -> {
                            OutlinedTextField(
                                value = serverPin,
                                onValueChange = { serverPin = it },
                                modifier = Modifier.fillMaxWidth(),
                                label = { Text("Server CURVE public key") },
                                enabled = !operationBusy,
                                singleLine = true,
                                colors = fieldColors(),
                            )
                            PrimaryAction(
                                "Pin server key",
                                serverPin.isNotBlank() && !operationBusy,
                            ) { onPinServer(serverPin) }
                        }
                        EnrollmentReadiness.Ready -> {
                            MutedNotice("Client identity and server pin are ready. Server-side enrollment is still required.")
                            pinnedServerPublicKey?.let { publicKey ->
                                Text("SAVED SERVER PUBLIC KEY", color = tokens.accentCyan, style = MaterialTheme.typography.labelSmall)
                                SelectionContainer {
                                    Text(
                                        publicKey,
                                        modifier = Modifier.fillMaxWidth().padding(top = 6.dp),
                                        color = tokens.text,
                                        fontFamily = FontFamily.Monospace,
                                        style = MaterialTheme.typography.bodySmall,
                                    )
                                }
                            }
                            TextButton(onClick = { showServerPinReplacement = !showServerPinReplacement }) {
                                Text(if (showServerPinReplacement) "Cancel server key change" else "Change trusted server key")
                            }
                            if (showServerPinReplacement) {
                                MutedNotice("Verify the new key with your server. Changing trust disconnects the old session; reconnect below afterward.")
                                OutlinedTextField(
                                    value = replacementServerPin,
                                    onValueChange = { replacementServerPin = it },
                                    modifier = Modifier.fillMaxWidth(),
                                    label = { Text("New server CURVE public key") },
                                    enabled = !operationBusy,
                                    singleLine = true,
                                    colors = fieldColors(),
                                )
                                PrimaryAction(
                                    "Replace trusted server key",
                                    replacementServerPin.length == 40 && !operationBusy,
                                ) { onReplaceServerPin(replacementServerPin) }
                            }
                        }
                        EnrollmentReadiness.Corrupt ->
                            ErrorBanner("Enrollment storage is corrupt; connection is disabled.")
                    }
                }

                state.configuredProfile?.endpoint?.let {
                    SectionCard("REMOTE PROFILE") {
                        KeyValueRow("endpoint", it)
                    }
                }
                SectionCard("REMOTE BUDGETS") {
                    var requestDraft by rememberSaveable(remoteBudgets.requestTimeoutMillis) {
                        mutableStateOf(remoteBudgets.requestTimeoutMillis.toString())
                    }
                    var turnDraft by rememberSaveable(remoteBudgets.turnWaitMillis) {
                        mutableStateOf(remoteBudgets.turnWaitMillis.toString())
                    }
                    val requestValid = requestDraft.toIntOrNull() in 1_000..600_000
                    val turnValid = turnDraft.toIntOrNull() in 5_000..3_600_000
                    OutlinedTextField(
                        value = requestDraft,
                        onValueChange = { requestDraft = it },
                        modifier = Modifier.fillMaxWidth(),
                        label = { Text("Ack wait budget (ms)") },
                        enabled = !operationBusy,
                        singleLine = true,
                        colors = fieldColors(),
                    )
                    OutlinedTextField(
                        value = turnDraft,
                        onValueChange = { turnDraft = it },
                        modifier = Modifier.fillMaxWidth(),
                        label = { Text("Turn stream wait (ms)") },
                        enabled = !operationBusy,
                        singleLine = true,
                        colors = fieldColors(),
                    )
                    MutedNotice("Stored as Prolog facts in the device workspace; applied on the next connect. Defaults: 15000 and 60000.")
                    PrimaryAction(
                        "Save budgets",
                        requestValid && turnValid && !operationBusy,
                    ) { onSaveRemoteBudgets(requestDraft.toInt(), turnDraft.toInt()) }
                }
                ConnectionControls(state, operationBusy, onConnect, onScanPairingQr)
                BoxPickerControls(
                    boxes = boxes,
                    activeBoxName = activeBoxName,
                    enrollmentReady = state.enrollment == EnrollmentReadiness.Ready,
                    operationBusy = operationBusy,
                    onAddBox = onAddBox,
                    onRemoveBox = onRemoveBox,
                    onConnectBox = onConnectBox,
                    onDisconnectBox = onDisconnectBox,
                )
            }
            AppRoute.Updates -> {
                SectionCard("SELF UPDATE") {
                    KeyValueRow("installed", BuildConfig.VERSION_NAME)
                    KeyValueRow("source", BuildConfig.SOURCE_SHA.take(12))
                    KeyValueRow("status", updateState.phase.name.lowercase())

                    val updateBusy = updateState.phase in setOf(
                        UpdatePhase.CHECKING, UpdatePhase.DOWNLOADING, UpdatePhase.INSTALLING,
                    )
                    Text("UPDATE CHANNEL", color = tokens.accentCyan,
                        style = MaterialTheme.typography.labelSmall)
                    updateState.channels.forEach { channel ->
                        SecondaryAction(
                            label = if (channel == updateState.channel) "✓ ${channel.label}" else channel.label,
                            enabled = !updateBusy,
                        ) { onSelectUpdateChannel(channel) }
                    }
                    SecondaryAction("Refresh versions", !updateBusy, onCheckForUpdate)
                    val channelChoices = updateState.choices.filter { it.channel == updateState.channel }
                    if (channelChoices.isNotEmpty()) {
                        Text(
                            "VERSION",
                            color = tokens.accentCyan,
                            style = MaterialTheme.typography.labelSmall,
                        )
                        channelChoices.forEach { release ->
                            val selected = updateState.selectedId == release.selectionId
                            SecondaryAction(
                                label = if (selected) "✓ ${release.displayName}" else release.displayName,
                                enabled = updateState.phase !in setOf(
                                    UpdatePhase.CHECKING,
                                    UpdatePhase.DOWNLOADING,
                                    UpdatePhase.INSTALLING,
                                ),
                            ) { onSelectUpdate(release.selectionId) }
                        }
                    }

                    updateState.release?.let { release ->
                        KeyValueRow("selected", release.displayName)
                        KeyValueRow("selected version", release.productVersion)
                        release.versionCode?.let { KeyValueRow("version code", it.toString()) }
                        KeyValueRow("selected source", release.sourceSha.take(12))
                    }
                    updateState.progressPercent?.let { progress ->
                        KeyValueRow("download", "$progress%")
                    }
                    updateState.message?.let { MutedNotice(it) }
                    when (updateState.phase) {
                        UpdatePhase.AVAILABLE -> PrimaryAction("Download verified APK", true, onDownloadUpdate)
                        UpdatePhase.READY -> PrimaryAction("Install update", true, onInstallUpdate)
                        UpdatePhase.CHECKING, UpdatePhase.DOWNLOADING, UpdatePhase.INSTALLING ->
                            PrimaryAction("Working…", false) { }
                        else -> Unit
                    }
                    MutedNotice(
                        "The rolling Master channel tracks the newest fully green master build and installs " +
                            "side-by-side as Zara Debug; versioned entries are release-signed immutable releases " +
                            "for the mainlined app. Each build is offered only the channel it can install, and " +
                            "Zara verifies the exact source SHA and SHA-256 before Android installation."
                    )
                }
            }
            else -> error("Not a settings form: $section")
        }
        operationError?.let { failure ->
            ErrorBanner(failure)
            if (section == AppRoute.Connection && failure == "server_hello_timeout") {
                MutedNotice("The server did not accept the authenticated hello. Compare the saved server key above and confirm this client key is enrolled.")
            }
        }
    }
}

@Composable
private fun DiagnosticsSurface(
    state: RuntimeState,
    sourceSha: String,
    localServerState: LocalServerState,
    voiceStreamState: VoiceStreamState?,
    voiceStreamFailure: String?,
    operationError: String?,
    diagnosticsPreview: () -> String,
    onCopyDiagnostics: () -> Unit,
    onShareDiagnostics: () -> Unit,
    onClearDiagnostics: () -> Unit,
    padding: PaddingValues,
) {
    ScreenBody(padding) {
        val preview = diagnosticsPreview()
        ScreenTitle("Diagnostics", "Bounded runtime state")
        SectionCard("BUILD") {
            KeyValueRow("source", sourceSha.take(12))
        }
        SectionCard("RUNTIME") {
            KeyValueRow("local server", localServerState.phase.name.lowercase())
            KeyValueRow("local generation", localServerState.generation.toString())
            KeyValueRow("local sources", localServerState.loadedSources.size.toString())
            KeyValueRow("local failure", localServerState.failure ?: "none")
            KeyValueRow("connection", connectionLabel(state.server))
            KeyValueRow("generation", state.generation.toString())
            KeyValueRow("session", state.sessionId ?: "none")
            KeyValueRow("conversation", state.selectedConversationId ?: "none")
            KeyValueRow("enrollment", enrollmentLabel(state.enrollment))
            KeyValueRow("assistant role", assistantRoleLabel(state.assistantRole))
        }
        if (preview.contains("ZARA-LOCAL-DIAGNOSTICS/2")) {
            SectionCard("DIAGNOSTICS V2") {
                Text(
                    preview.lineSequence().takeWhile { it != "--- timeline ---" }
                        .take(56).joinToString("\n"),
                    color = LocalZaraTokens.current.textMuted,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 10.sp,
                )
            }
        }
        SectionCard("LOCAL LOG") {
            MutedNotice(
                "The log is stored only in app-private storage and records runtime stages, bounded exception chains, build/source identity, and model/runtime state. Prompt text, credentials, private keys, and model bytes are not logged."
            )
            PrimaryAction("Copy diagnostics", true, onCopyDiagnostics)
            SecondaryAction("Share diagnostics", true, onShareDiagnostics)
            SecondaryAction("Clear diagnostics", true, onClearDiagnostics)
            MutedNotice("For support: tap Copy diagnostics, return to ChatGPT, and paste the block into this chat.")
        }
        voiceStreamState?.let { stream ->
            SectionCard("VOICE") {
                KeyValueRow("session", stream.sessionId)
                KeyValueRow("transcript stream", stream.transcriptStreamId ?: "none")
                KeyValueRow("audio stream", stream.audio?.streamId ?: "none")
            }
        }
        voiceStreamFailure?.let { ErrorBanner(it) }
        operationError?.let { ErrorBanner(it) }
    }
}

@Composable
private fun ThemesSurface(
    selected: ZaraTheme,
    onSelectTheme: (ZaraTheme) -> Unit,
    padding: PaddingValues,
) {
    val systemDark = isSystemInDarkTheme()
    ScreenBody(padding) {
        ScreenTitle("Themes", "Appearance")
        SectionCard("Appearance") {
            ZaraTheme.entries.forEach { theme ->
                ThemePreviewCard(
                    theme = theme,
                    selected = theme == selected,
                    systemDark = systemDark,
                    onClick = { onSelectTheme(theme) },
                )
            }
        }
    }
}

@Composable
private fun ThemePreviewCard(
    theme: ZaraTheme,
    selected: Boolean,
    systemDark: Boolean,
    onClick: () -> Unit,
) {
    val tokens = LocalZaraTokens.current
    val palette = themeTokens(theme, systemDark, reducedGlow = false)
    Surface(
        modifier = Modifier.fillMaxWidth(),
        onClick = onClick,
        color = palette.surface,
        border = BorderStroke(
            width = if (selected) 2.dp else 1.dp,
            color = if (selected) palette.borderActive else tokens.border,
        ),
        shape = MaterialTheme.shapes.medium,
    ) {
        Row(
            modifier = Modifier.padding(horizontal = 12.dp, vertical = 10.dp),
            verticalAlignment = Alignment.CenterVertically,
            horizontalArrangement = Arrangement.spacedBy(10.dp),
        ) {
            Row(horizontalArrangement = Arrangement.spacedBy(4.dp)) {
                listOf(
                    palette.background,
                    palette.primary,
                    palette.accentMagenta,
                    palette.accentCyan,
                    palette.text,
                ).forEach { swatch ->
                    Box(
                        modifier = Modifier
                            .size(16.dp)
                            .background(swatch, MaterialTheme.shapes.extraSmall)
                    )
                }
            }
            Text(
                theme.name,
                color = palette.text,
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.bodyMedium,
            )
            Spacer(modifier = Modifier.weight(1f))
            if (selected) {
                Text(
                    "ACTIVE",
                    color = palette.borderActive,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 10.sp,
                    letterSpacing = 1.5.sp,
                )
            }
        }
    }
}

@Composable
private fun GatedSurface(surface: AppSurface, padding: PaddingValues) {
    val tokens = LocalZaraTokens.current
    ScreenBody(padding) {
        ScreenTitle(surface.label, "Product surface")
        SectionCard("NOT YET WIRED") {
            Text(
                "This route is intentionally visible but disabled until ${surface.gatedIssue ?: "its implementation issue"}. No fake backend is running behind it.",
                color = tokens.textMuted,
            )
        }
    }
}

@Composable
private fun AboutSurface(sourceSha: String, padding: PaddingValues) {
    ScreenBody(padding) {
        ScreenTitle("About", "Zara Android")
        SectionCard("BUILD") {
            KeyValueRow("source", sourceSha.take(12))
            KeyValueRow("design", "frozen 2026-09-07")
            MutedNotice("Chat-first symbolic assistant. Native Compose, shared semantic runtime contracts.")
        }
    }
}

@Composable
internal fun ScreenBody(
    padding: PaddingValues,
    content: @Composable () -> Unit,
) {
    Column(
        modifier = Modifier
            .fillMaxSize()
            .padding(padding)
            .verticalScroll(rememberScrollState())
            .padding(horizontal = 18.dp, vertical = 16.dp),
        verticalArrangement = Arrangement.spacedBy(14.dp),
    ) {
        content()
    }
}

@Composable
internal fun ScreenTitle(title: String, subtitle: String) {
    val tokens = LocalZaraTokens.current
    Text(title, color = tokens.text, style = MaterialTheme.typography.headlineSmall)
    Text(
        subtitle,
        modifier = Modifier.padding(top = 2.dp),
        color = tokens.textMuted,
        style = MaterialTheme.typography.bodySmall,
    )
}

@Composable
internal fun SectionCard(title: String, content: @Composable () -> Unit) {
    val tokens = LocalZaraTokens.current
    Surface(
        modifier = Modifier.fillMaxWidth(),
        color = tokens.surface,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.large,
    ) {
        Column(
            modifier = Modifier.padding(16.dp),
            verticalArrangement = Arrangement.spacedBy(10.dp),
        ) {
            Text(
                title,
                color = tokens.accentCyan,
                fontFamily = FontFamily.Monospace,
                fontSize = 10.sp,
                letterSpacing = 1.5.sp,
            )
            content()
        }
    }
}

@Composable
internal fun KeyValueRow(label: String, value: String) {
    val tokens = LocalZaraTokens.current
    Row(modifier = Modifier.fillMaxWidth(), verticalAlignment = Alignment.Top) {
        Text(
            label,
            modifier = Modifier.weight(0.38f),
            color = tokens.textMuted,
            style = MaterialTheme.typography.bodySmall,
        )
        SelectionContainer {
            Text(
                value,
                modifier = Modifier.weight(0.62f),
                color = tokens.text,
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.bodySmall,
                textAlign = TextAlign.End,
            )
        }
    }
}

@Composable
private fun StatusPill(label: String) {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surface,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.extraLarge,
    ) {
        Text(
            label.uppercase(),
            modifier = Modifier.padding(horizontal = 10.dp, vertical = 6.dp),
            color = tokens.textMuted,
            fontFamily = FontFamily.Monospace,
            fontSize = 9.sp,
            letterSpacing = 1.sp,
        )
    }
}

@Composable
internal fun PrimaryAction(label: String, enabled: Boolean, onClick: () -> Unit) {
    val tokens = LocalZaraTokens.current
    Button(
        onClick = onClick,
        enabled = enabled,
        colors = ButtonDefaults.buttonColors(
            containerColor = tokens.primary,
            contentColor = Color(0xFF160018),
        ),
    ) {
        Text(label)
    }
}

@Composable
internal fun SecondaryAction(label: String, enabled: Boolean, onClick: () -> Unit) {
    val tokens = LocalZaraTokens.current
    TextButton(onClick = onClick, enabled = enabled) {
        Text(label, color = tokens.secondary)
    }
}

@Composable
internal fun MutedNotice(text: String) {
    val tokens = LocalZaraTokens.current
    Text(text, color = tokens.textMuted, style = MaterialTheme.typography.bodySmall)
}

@Composable
internal fun ErrorBanner(text: String) {
    val tokens = LocalZaraTokens.current
    Surface(
        modifier = Modifier.fillMaxWidth().padding(top = 10.dp),
        color = tokens.surface,
        border = BorderStroke(1.dp, tokens.error),
        shape = MaterialTheme.shapes.medium,
    ) {
        Text(text, modifier = Modifier.padding(12.dp), color = tokens.error)
    }
}

@Composable
private fun StatusDot(color: Color) {
    Canvas(Modifier.size(8.dp)) {
        drawCircle(color = color, radius = size.minDimension / 2f)
    }
}

@Composable
private fun ZaraSigil(size: Dp) {
    val tokens = LocalZaraTokens.current
    Canvas(Modifier.size(size)) {
        val center = Offset(this.size.width / 2f, this.size.height / 2f)
        val stroke = this.size.minDimension * 0.028f
        val radius = this.size.minDimension * 0.34f
        drawCircle(
            color = tokens.borderActive,
            radius = radius,
            center = center,
            style = androidx.compose.ui.graphics.drawscope.Stroke(width = stroke),
        )
        drawLine(
            color = tokens.accentMagenta,
            start = Offset(center.x, center.y - radius * 1.35f),
            end = Offset(center.x, center.y + radius * 1.35f),
            strokeWidth = stroke,
        )
        drawCircle(
            color = tokens.accentCyan,
            radius = stroke * 1.5f,
            center = Offset(center.x, center.y + radius * 1.35f),
        )
        drawCircle(
            color = tokens.accentMagenta,
            radius = stroke * 1.5f,
            center = Offset(center.x, center.y - radius * 1.35f),
        )
        drawLine(
            color = tokens.accentCyan,
            start = Offset(center.x - radius, center.y),
            end = Offset(center.x + radius, center.y),
            strokeWidth = stroke * 0.65f,
        )
    }
}

@Composable
private fun fieldColors() = run {
    val tokens = LocalZaraTokens.current
    OutlinedTextFieldDefaults.colors(
        focusedTextColor = tokens.text,
        unfocusedTextColor = tokens.text,
        disabledTextColor = tokens.textMuted,
        focusedBorderColor = tokens.borderActive,
        unfocusedBorderColor = tokens.border,
        disabledBorderColor = tokens.border,
        focusedLabelColor = tokens.secondary,
        unfocusedLabelColor = tokens.textMuted,
        cursorColor = tokens.secondary,
        focusedContainerColor = tokens.surfaceInput,
        unfocusedContainerColor = tokens.surfaceInput,
        disabledContainerColor = tokens.surfaceInput,
    )
}

private fun connectionAccent(tokens: ZaraSemanticTokens, connection: ServerConnection): Color = when (connection) {
    is ServerConnection.Connected -> tokens.success
    is ServerConnection.Connecting, is ServerConnection.Reconnecting -> tokens.warning
    is ServerConnection.OfflineDegraded -> tokens.warning
    ServerConnection.Disconnected -> tokens.textMuted
}

internal fun canRequestConnect(connection: ServerConnection): Boolean =
    connection is ServerConnection.Disconnected || connection is ServerConnection.OfflineDegraded

internal fun canRequestAssistantRole(role: AssistantRole): Boolean = role is AssistantRole.NotHeld

internal fun canStartManualVoice(
    state: RuntimeState,
    microphonePermissionGranted: Boolean,
    mode: RuntimeMode,
    localServerReady: Boolean,
    cloudModelReady: Boolean,
): Boolean {
    if (!microphonePermissionGranted) return false
    val remoteReady =
        state.enrollment == EnrollmentReadiness.Ready &&
            state.server is ServerConnection.Connected &&
            state.sessionId != null
    return when (mode) {
        RuntimeMode.Symbolic, RuntimeMode.Local -> localServerReady
        RuntimeMode.Remote -> remoteReady || (localServerReady && cloudModelReady)
        RuntimeMode.Auto -> remoteReady || localServerReady
    }
}

internal fun connectionLabel(connection: ServerConnection): String = when (connection) {
    ServerConnection.Disconnected -> "disconnected"
    is ServerConnection.Connecting -> "connecting"
    is ServerConnection.Connected -> "connected"
    is ServerConnection.Reconnecting -> "reconnecting (attempt ${connection.attempt})"
    is ServerConnection.OfflineDegraded -> "offline (${connection.reason})"
}

internal fun chatFooter(
    mode: RuntimeMode,
    server: ServerConnection,
    enrollment: EnrollmentReadiness,
): String {
    val authenticated = enrollment == EnrollmentReadiness.Ready
    val transport = when (server) {
        is ServerConnection.Connected -> "CONNECTED"
        is ServerConnection.Connecting -> "CONNECTING"
        is ServerConnection.Reconnecting -> "RECONNECTING (${server.attempt})"
        is ServerConnection.OfflineDegraded -> "OFFLINE — RECONNECT AVAILABLE"
        ServerConnection.Disconnected -> "DISCONNECTED"
    }
    val symbolic = "SYMBOLIC"
    return when (mode) {
        RuntimeMode.Remote -> "REMOTE  •  " +
            (if (authenticated) "AUTHENTICATED" else "UNENROLLED") +
            "  •  $transport  •  $symbolic"
        RuntimeMode.Symbolic -> "SYMBOLIC ONLY  •  PRIVATE  •  NO MODEL"
        RuntimeMode.Local -> "LOCAL AI  •  $symbolic FIRST  •  PRIVATE"
        RuntimeMode.Auto -> if (server is ServerConnection.Connected) {
            "REMOTE AVAILABLE  •  LOCAL $symbolic  •  PRIVATE"
        } else {
            "LOCAL $symbolic  •  REMOTE $transport  •  PRIVATE"
        }
    }
}

internal fun enrollmentLabel(readiness: EnrollmentReadiness): String = when (readiness) {
    EnrollmentReadiness.Unenrolled -> "unenrolled"
    EnrollmentReadiness.AwaitingServerPin -> "awaiting server pin"
    EnrollmentReadiness.Ready -> "ready"
    EnrollmentReadiness.Corrupt -> "corrupt"
}

internal fun assistantRoleLabel(role: AssistantRole): String = when (role) {
    AssistantRole.NotYetAssessed -> "not assessed"
    AssistantRole.Held -> "held"
    AssistantRole.NotHeld -> "not held"
    AssistantRole.PlatformUnavailable -> "platform unavailable"
}
