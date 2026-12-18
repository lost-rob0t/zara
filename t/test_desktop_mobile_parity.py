from __future__ import annotations

import json
import os
import re
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QSettings
from PySide6.QtGui import QColor
from PySide6.QtWidgets import QApplication

from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.theme import (
    ANDROID_ROLE_DERIVATIONS,
    ANDROID_THEME_SOURCE,
    ANDROID_THEME_TOKENS,
    MIN_TEXT_CONTRAST,
    THEME_REGISTRY,
    contrast_ratio,
    desktop_stylesheet,
    resolve_theme,
)
from zara.desktop.windows import CopilotPresentation, CopilotWindow
from zara.runtime.frame_summary import format_frame_summary
from zara.runtime.frames import (
    BoolValue,
    DateTimeValue,
    DurationValue,
    FilledSlot,
    FrameStatus,
    IntentFrame,
    NumberValue,
    RefValue,
    SlotOrigin,
    SlotValue,
    TextValue,
)


REPO_ROOT = Path(__file__).resolve().parents[1]
KOTLIN_THEME = REPO_ROOT / ANDROID_THEME_SOURCE
ANDROID_THEME_KEYS = ("outrun", "starintel", "midnight", "terminal", "light")
ANDROID_TOKEN_KEYS = {
    "background",
    "surface",
    "surfaceElevated",
    "surfaceInput",
    "border",
    "borderActive",
    "primary",
    "secondary",
    "accentMagenta",
    "accentCyan",
    "text",
    "textMuted",
    "success",
    "warning",
    "error",
    "focus",
    "ambientGlow",
}
DESKTOP_ROLE_KEYS = {
    "ground",
    "panel_deep",
    "panel",
    "panel_lift",
    "line",
    "line_strong",
    "text",
    "text_muted",
    "primary",
    "primary_hover",
    "primary_deep",
    "on_primary",
    "active",
    "danger",
    "danger_deep",
}


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


class RecordingBridge:
    def submit(self, _command):
        raise AssertionError("visual parity checks must not submit runtime commands")


def _token_values(block: str) -> dict[str, str]:
    return {
        name: f"#{rgb.upper()}"
        for name, rgb in re.findall(
            r"(\w+)\s*=\s*Color\(0xFF([0-9A-Fa-f]{6})\)",
            block,
        )
    }


def _android_kotlin_tokens() -> dict[str, dict[str, str]]:
    source = KOTLIN_THEME.read_text(encoding="utf-8")
    base_match = re.search(
        r"private val OutrunTokens = ZaraSemanticTokens\((.*?)\n\)",
        source,
        re.DOTALL,
    )
    assert base_match is not None
    outrun = _token_values(base_match.group(1))
    result = {"outrun": outrun}
    for kotlin_name, key in (
        ("StarIntel", "starintel"),
        ("Midnight", "midnight"),
        ("Terminal", "terminal"),
        ("Light", "light"),
    ):
        match = re.search(
            rf"ZaraTheme\.{kotlin_name} -> OutrunTokens\.copy\((.*?)\n\s{{8}}\)",
            source,
            re.DOTALL,
        )
        assert match is not None
        result[key] = {**outrun, **_token_values(match.group(1))}
    return result


def test_desktop_android_theme_tokens_match_canonical_kotlin_source() -> None:
    assert tuple(ANDROID_THEME_TOKENS) == ANDROID_THEME_KEYS
    assert ANDROID_THEME_TOKENS == _android_kotlin_tokens()
    assert all(set(tokens) == ANDROID_TOKEN_KEYS for tokens in ANDROID_THEME_TOKENS.values())


def test_all_desktop_roles_have_queryable_android_derivation_provenance() -> None:
    assert set(ANDROID_ROLE_DERIVATIONS) == DESKTOP_ROLE_KEYS
    assert ANDROID_ROLE_DERIVATIONS["ground"].source_tokens == ("background",)
    assert ANDROID_ROLE_DERIVATIONS["panel_lift"].source_tokens == ("surfaceElevated",)
    assert ANDROID_ROLE_DERIVATIONS["on_primary"].operation == "contrast_text"
    assert ANDROID_ROLE_DERIVATIONS["on_primary"].source_tokens == ("primary",)
    assert ANDROID_ROLE_DERIVATIONS["danger_deep"].operation == "mix"
    assert ANDROID_ROLE_DERIVATIONS["danger_deep"].source_tokens == ("surfaceInput", "error")
    assert ANDROID_ROLE_DERIVATIONS["danger_deep"].weight == 0.18
    assert all(set(THEME_REGISTRY[key].colors) == DESKTOP_ROLE_KEYS for key in ANDROID_THEME_KEYS)


def test_android_parity_themes_are_first_class_and_outrun_is_default() -> None:
    assert tuple(THEME_REGISTRY)[:5] == ANDROID_THEME_KEYS
    assert resolve_theme(None).key == "outrun"
    assert resolve_theme("missing").key == "outrun"
    assert THEME_REGISTRY["outrun"].colors["ground"] == "#02040B"
    assert THEME_REGISTRY["outrun"].colors["primary"] == "#E21CF2"
    assert {"signal-cabin", "dotfiles-outrun", "nord", "dracula", "chatgpt-neutral"} <= set(
        THEME_REGISTRY
    )


def test_android_parity_themes_pass_raw_wcag_conformance_without_repair() -> None:
    for key in ANDROID_THEME_KEYS:
        colors = THEME_REGISTRY[key].colors
        for foreground, background in (
            ("text", "ground"),
            ("text", "panel_deep"),
            ("text", "panel"),
            ("text", "panel_lift"),
            ("text_muted", "panel_deep"),
            ("on_primary", "primary"),
        ):
            assert (
                contrast_ratio(QColor(colors[foreground]), QColor(colors[background]))
                >= MIN_TEXT_CONTRAST
            ), f"{key}: {foreground} on {background}"


def test_outrun_stylesheet_uses_android_surface_and_density_vocabulary() -> None:
    stylesheet = desktop_stylesheet("outrun")
    runtime_rule = stylesheet.split("QFrame#zaraRuntimeRail {", 1)[1].split("}", 1)[0]
    composer_rule = stylesheet.split("QFrame#zaraComposerShell {", 1)[1].split("}", 1)[0]
    history_rule = stylesheet.split("QWidget#zaraConversationHistoryPanel {", 1)[1].split("}", 1)[0]

    assert "background: #07101B" in runtime_rule
    assert "border: 1px solid #1A2A49" in runtime_rule
    assert "background: #080F1E" in composer_rule
    assert "border-radius: 20px" in composer_rule
    assert "background: #07101B" in history_rule
    assert "border: 1px solid #1A2A49" in history_rule
    assert "QScrollArea#zaraThemeStrip" in stylesheet


ANDROID_STEERING_QUEUE = REPO_ROOT / "android/app/src/main/java/ai/zara/app/ui/SteeringQueue.kt"


def test_android_steering_send_now_mirrors_desktop_row_and_flow() -> None:
    zara_app = (REPO_ROOT / "android/app/src/main/java/ai/zara/app/ui/ZaraApp.kt").read_text(
        encoding="utf-8"
    )
    strip = zara_app.split("private fun SteeringQueueStrip(", 1)[1].split(
        "private fun CompactComposer(", 1
    )[0]
    assert strip.index("onRemove(entry.id)") < strip.index("onSendNow(entry.id)")
    assert strip.index('contentDescription = "Remove queued message"') < strip.index(
        'contentDescription = "Send now queued message ${entry.text}"'
    )
    assert strip.count("onSendNow: (String) -> Unit") == 1
    assert 'testTag("zara.steering.send-now")' in strip
    assert zara_app.count("onSendSteeringNow: (String) -> Unit = {}") == 2
    assert "onSendNow = onSendSteeringNow" in zara_app

    main_activity = (
        REPO_ROOT / "android/app/src/main/java/ai/zara/app/MainActivity.kt"
    ).read_text(encoding="utf-8")
    assert "onSendSteeringNow = { entryId ->" in main_activity
    assert "steeringQueue.prioritize(conversationId, entryId)" in main_activity
    assert "fun cancelActiveTextReply()" in main_activity
    assert "onCancelTextReply = { cancelActiveTextReply() }" in main_activity
    assert "if (operationBusy) {\n                            cancelActiveTextReply()" in main_activity

    queue = ANDROID_STEERING_QUEUE.read_text(encoding="utf-8")
    assert "fun prioritize(conversationId: String, entryId: String): Boolean" in queue


def test_provider_gadget_is_present_and_wired_on_both_surfaces() -> None:
    desktop_widgets = (REPO_ROOT / "zara/desktop/chat_widgets.py").read_text(
        encoding="utf-8"
    )
    quick = (REPO_ROOT / "zara/desktop/windows/quick.py").read_text(encoding="utf-8")
    chat = (REPO_ROOT / "zara/desktop/windows/chat.py").read_text(encoding="utf-8")
    provider_actions = (REPO_ROOT / "zara/desktop/provider_actions.py").read_text(
        encoding="utf-8"
    )
    assert "class ProviderMenuButton" in desktop_widgets
    assert 'setObjectName("zaraProviderGadget")' in desktop_widgets
    assert quick.count("composer_row.addWidget(self.provider_gadget") == 1
    assert chat.count("composer_row.addWidget(self.provider_gadget") == 1
    assert "SelectProvider(" in provider_actions
    assert "RequestProviderCatalog(" in provider_actions
    assert "ProviderSelectionReceipt" in provider_actions
    assert "ProviderCatalogReceipt" in provider_actions

    quick_source = (REPO_ROOT / "zara/desktop/windows/quick.py").read_text(encoding="utf-8")
    desktop_row = quick_source.split("composer_row = QHBoxLayout()", 1)[1].split(
        "shell_layout.addLayout(composer_row)", 1
    )[0]
    assert "self.context_meter" in desktop_row
    assert desktop_row.index("self.provider_gadget") < desktop_row.index(
        "self.context_meter"
    )

    main_activity = (
        REPO_ROOT / "android/app/src/main/java/ai/zara/app/MainActivity.kt"
    ).read_text(encoding="utf-8")
    zara_app = (REPO_ROOT / "android/app/src/main/java/ai/zara/app/ui/ZaraApp.kt").read_text(
        encoding="utf-8"
    )
    codec = (
        REPO_ROOT / "android/app/src/main/java/ai/zara/app/runtime/ZaraTextCodec.kt"
    ).read_text(encoding="utf-8")
    controller = (
        REPO_ROOT
        / "android/app/src/main/java/ai/zara/app/runtime/AndroidTextSessionController.kt"
    ).read_text(encoding="utf-8")
    assert 'testTag("zara.composer.provider")' in zara_app
    composer = zara_app.split("private fun CompactComposer(", 1)[1].split(
        "private fun ApprovalCard(", 1
    )[0]
    assert "ProviderGadgetChip(" in composer
    assert "ContextMeterChip(" in composer
    assert composer.index("ProviderGadgetChip(") < composer.index("ContextMeterChip(")
    assert composer.index("ProviderGadgetChip(") < composer.index("Spacer(Modifier.weight(1f))")
    assert '"provider.select"' in codec
    assert '"provider.catalog"' in codec
    assert '"provider.selected"' in codec
    assert '"provider.catalog.completed"' in codec
    assert "fun providerCatalog(" in controller
    assert "fun providerSelect(" in controller
    assert "onProviderSelected = ::onProviderSelected" in main_activity
    assert "providerCatalog =" in main_activity or "providerCatalog()" in main_activity
    assert "RuntimeMode.Remote" in zara_app.split("private fun ProviderGadgetChip(", 1)[1]


def test_android_fork_turn_row_mirrors_the_desktop_user_row() -> None:
    desktop_widgets = (
        REPO_ROOT / "zara/desktop/chat_widgets.py"
    ).read_text(encoding="utf-8")
    assert 'setAccessibleName("Fork conversation")' in desktop_widgets
    assert 'setToolTip("Fork conversation")' in desktop_widgets

    zara_app = (REPO_ROOT / "android/app/src/main/java/ai/zara/app/ui/ZaraApp.kt").read_text(
        encoding="utf-8"
    )
    turn_row = zara_app.split("is ChatListItem.Turn ->", 1)[1].split(
        "is ChatListItem.Activity", 1
    )[0]
    assert "horizontalArrangement = Arrangement.End" in turn_row
    assert turn_row.index("UserMessage(turn.userText)") < turn_row.index("IconButton(")
    before_fork = turn_row.split("IconButton(", 1)[0]
    assert "turn.success" not in before_fork, (
        "desktop shows the fork on every user message; Android must not gate it"
    )
    assert 'contentDescription = "Fork conversation"' in turn_row


def test_adaptive_copilot_uses_mobile_first_header_hierarchy(tmp_path) -> None:
    qt_app = app()
    settings = QSettings(str(tmp_path / "desktop-mobile-header.ini"), QSettings.Format.IniFormat)
    database = DatabaseManager(tmp_path / "desktop-mobile-header.db")
    conversations = ConversationService(ConversationStore(database))
    window = CopilotWindow(RecordingBridge(), conversations, settings=settings)
    try:
        window.resize(900, 640)
        window.show()
        qt_app.processEvents()
        assert window.brand_label.isHidden()
        assert window.expand_button.text() == ""
        assert not window.expand_button.icon().isNull()

        window.set_presentation(CopilotPresentation.EXPANDED)
        qt_app.processEvents()
        assert window.brand_label.isHidden()
        assert window.expand_button.text() == ""
        assert not window.expand_button.icon().isNull()

        # The header history affordance summons the palette, not a collapse.
        window.expand_button.click()
        qt_app.processEvents()
        assert not window.history_panel.isHidden()
        assert window.history_panel.parent() is window, "palette floats"
        window.expand_button.click()
        qt_app.processEvents()
        assert window.history_panel.parent() is window.copilot_body, (
            "dismiss restores the docked sidebar per its persisted visibility"
        )
        assert not window.history_panel.isHidden()
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        qt_app.processEvents()


DESKTOP_CHAT_IMPORT_SOURCE = REPO_ROOT / "zara/desktop/windows/chat_import.py"
ANDROID_CHAT_IMPORT_DIR = REPO_ROOT / "android/app/src/main/java/ai/zara/app"
ANDROID_IMPORT_FLOW_SOURCES = (
    "chatimport/ChatImportModels.kt",
    "chatimport/ChatImportStages.kt",
    "chatimport/SafArchiveStream.kt",
    "chatimport/ChatImportUploader.kt",
    "chatimport/ChatImportRunJournal.kt",
    "ui/ChatImportSurface.kt",
    "runtime/ZaraImportWire.kt",
    "AndroidAppSession.kt",
    "MainActivity.kt",
)
CHAT_IMPORT_STAGES = (
    "detect",
    "preview",
    "consent",
    "exclusions",
    "progress",
    "report",
    "forget",
)
CHAT_IMPORT_SHARED_PAYLOAD_KEYS = frozenset(
    {
        "account_email_masked",
        "consent_hint",
        "conversation_count",
        "conversation_id",
        "conversations",
        "date_window",
        "deleted",
        "do_not_remember",
        "earliest",
        "error",
        "export_sha",
        "forget_hint",
        "is_do_not_remember",
        "latest",
        "memory_scope",
        "model_eras",
        "partial_state",
        "path",
        "personal",
        "provider",
        "records",
        "recovery_hint",
        "scopes",
        "skipped_do_not_remember",
        "skipped_excluded",
        "social",
        "source",
        "status",
        "stored",
        "title",
        "undated",
        "would_purge",
    }
)
DESKTOP_ONLY_PAYLOAD_KEYS = frozenset({"error_kind", "sources"})
ANDROID_ONLY_PAYLOAD_KEYS = frozenset(
    {"conversations_truncated", "dated", "excluded", "msg_counts"}
)
DESKTOP_PAYLOAD_KEYS = CHAT_IMPORT_SHARED_PAYLOAD_KEYS | DESKTOP_ONLY_PAYLOAD_KEYS
ANDROID_PAYLOAD_KEYS = CHAT_IMPORT_SHARED_PAYLOAD_KEYS | ANDROID_ONLY_PAYLOAD_KEYS


def _desktop_chat_import_source() -> str:
    return DESKTOP_CHAT_IMPORT_SOURCE.read_text(encoding="utf-8")


def _android_chat_import_source(*parts: str) -> str:
    return ANDROID_CHAT_IMPORT_DIR.joinpath(*parts).read_text(encoding="utf-8")


def _desktop_import_stages(source: str) -> tuple[str, ...]:
    match = re.search(r"IMPORT_STAGES = \((.*?)\)", source, re.DOTALL)
    assert match is not None
    return tuple(re.findall(r'"([a-z_]+)"', match.group(1)))


def _android_import_stages(source: str) -> tuple[str, ...]:
    match = re.search(r"enum class ChatImportStage\(val wire: String\) \{(.*?)\n\}", source, re.DOTALL)
    assert match is not None
    return tuple(re.findall(r'\w+\("([a-z_]+)"\)', match.group(1)))


def _android_stage_labels(surface: str) -> list[tuple[str, str]]:
    match = re.search(
        r"internal fun stageLabel\(stage: ChatImportStage\): String = when \(stage\) \{(.*?)\n\}",
        surface,
        re.DOTALL,
    )
    assert match is not None
    return re.findall(r"ChatImportStage\.(\w+) -> \"([a-z_]+)\"", match.group(1))


def _desktop_stage_pages(source: str) -> set[str]:
    match = re.search(r"_STAGE_PAGE = \{(.*?)\}", source, re.DOTALL)
    assert match is not None
    return set(re.findall(r'"([a-z_]+)":', match.group(1)))


def _wire_type(command: str) -> str:
    return '\\"type\\":\\"' + command + '\\"'


def _desktop_payload_keys(source: str) -> set[str]:
    region = source[source.index("def classify_payload"):]
    return set(re.findall(r'\.get\(["\']([a-z_]+)["\']', region))


def _android_payload_keys(source: str) -> set[str]:
    return set(
        re.findall(
            r'(?:opt(?:String|JSONObject|JSONArray|Int|Boolean|Long)\("|optionalText\(body, ")([a-z_]+)"',
            source,
        )
    )


def test_chat_import_stage_inventory_is_identical_on_both_surfaces() -> None:
    desktop = _desktop_import_stages(_desktop_chat_import_source())
    stages_source = _android_chat_import_source("chatimport/ChatImportStages.kt")
    surface = _android_chat_import_source("ui/ChatImportSurface.kt")
    assert desktop == CHAT_IMPORT_STAGES, f"desktop: {desktop}"
    assert _android_import_stages(stages_source) == CHAT_IMPORT_STAGES
    labels = _android_stage_labels(surface)
    assert [label for _, label in labels] == list(CHAT_IMPORT_STAGES), f"labels: {labels}"
    for constant, wire in labels:
        assert f'{constant}("{wire}")' in stages_source, constant


def test_chat_import_stages_render_exhaustively_on_both_surfaces() -> None:
    desktop = _desktop_chat_import_source()
    surface = _android_chat_import_source("ui/ChatImportSurface.kt")
    assert _desktop_stage_pages(desktop) == set(CHAT_IMPORT_STAGES)
    assert 'testTag("zara.chatimport.stage.${stageLabel(stage)}")' in surface
    assert "for stage in IMPORT_STAGES" in desktop


def test_masked_preview_email_rule_is_shared_and_has_no_unmasked_path() -> None:
    desktop = _desktop_chat_import_source()
    models = _android_chat_import_source("chatimport/ChatImportModels.kt")
    surface = _android_chat_import_source("ui/ChatImportSurface.kt")
    assert re.findall(r'"(account_email[a-z_]*)"', desktop) == ["account_email_masked"], desktop
    assert re.findall(r'"(account_email[a-z_]*)"', models) == ["account_email_masked"]
    assert 'email = payload.get("account_email_masked")' in desktop
    assert "maskedEmail" in surface
    assert 'KeyValueRow("account", it)' in surface
    for source in (desktop, models, surface):
        assert "unmask" not in source.lower(), "the raw address must never be reconstructed"


def test_both_surfaces_drive_the_plugin_without_parsing_internals() -> None:
    desktop = _desktop_chat_import_source()
    assert "class InstalledChatImportDriver" in desktop
    for tool in ("chat_import.import", "chat_import.status", "chat_import.forget"):
        assert f'"{tool}"' in desktop, tool
    assert "zara.chat_import" not in desktop, "no surface-local import of parsing internals"
    wire = _android_chat_import_source("runtime/ZaraImportWire.kt")
    for command in (
        "import.run",
        "import.forget",
        "import.upload.begin",
        "import.upload.chunk",
        "import.upload.commit",
        "import.upload.cancel",
    ):
        assert _wire_type(command) in wire, command
    for name in ANDROID_IMPORT_FLOW_SOURCES:
        source = _android_chat_import_source(name)
        for marker in ("java.util.zip", "ZipInputStream", "ZipFile", "GZIPInputStream", "readBytes()", "readAllBytes"):
            assert marker not in source, (name, marker)


def test_streaming_transport_is_transport_only_and_parsing_stays_daemon_side() -> None:
    stream = _android_chat_import_source("chatimport/SafArchiveStream.kt")
    session = _android_chat_import_source("AndroidAppSession.kt")
    models = _android_chat_import_source("chatimport/ChatImportModels.kt")
    surface = _android_chat_import_source("ui/ChatImportSurface.kt")
    assert "MessageDigest.getInstance" in stream
    assert "sink.sendChunk(sequence, chunk.copyOf(filled))" in stream
    assert "contentResolver.openInputStream" in session
    assert "JSONObject" in models, "the plugin-result decode is the one allowed parse site"
    assert "JSONObject" not in surface
    assert "org.json" not in surface


def test_consent_gate_is_dual_flag_on_both_surfaces() -> None:
    desktop = _desktop_chat_import_source()
    stages = _android_chat_import_source("chatimport/ChatImportStages.kt")
    session = _android_chat_import_source("AndroidAppSession.kt")
    wire = _android_chat_import_source("runtime/ZaraImportWire.kt")
    assert "self.dry_run_checkbox" in desktop
    assert "self.consent_checkbox" in desktop
    assert "if not (self._dry_run_confirmed and self._consent_confirmed):" in desktop
    assert "Real import requires BOTH confirmations" in desktop
    assert "stage == ChatImportStage.Exclusions && consentAcknowledged && !busy" in stages
    assert 'body\\":{\\"consent\\":' in wire
    assert '\\"dry_run\\":' in wire
    assert "dryRun = false," in session
    assert "consent = true," in session


def test_partial_failure_and_forget_render_distinctly_with_affordances() -> None:
    desktop = _desktop_chat_import_source()
    models = _android_chat_import_source("chatimport/ChatImportModels.kt")
    surface = _android_chat_import_source("ui/ChatImportSurface.kt")
    assert 'if isinstance(payload.get("partial_state"), dict):' in desktop
    assert "def _render_partial_failure" in desktop
    assert "recovery_hint" in desktop
    assert "forget_partial_button" in desktop
    assert "def _render_forget_preview" in desktop
    assert "def _render_purged" in desktop
    assert '"partial_state"' in models
    assert '"recovery_hint"' in models
    assert "is ChatImportReport.Partial" in surface
    assert 'testTag("zara.chatimport.partial")' in surface
    assert 'testTag("zara.chatimport.forget")' in surface
    assert "recoveryHint" in surface


def test_payload_consumer_sets_match_the_pinned_contract_inventory() -> None:
    desktop = _desktop_payload_keys(_desktop_chat_import_source())
    android = _android_payload_keys(_android_chat_import_source("chatimport/ChatImportModels.kt"))
    assert CHAT_IMPORT_SHARED_PAYLOAD_KEYS <= desktop, sorted(CHAT_IMPORT_SHARED_PAYLOAD_KEYS - desktop)
    assert CHAT_IMPORT_SHARED_PAYLOAD_KEYS <= android, sorted(CHAT_IMPORT_SHARED_PAYLOAD_KEYS - android)
    assert desktop == DESKTOP_PAYLOAD_KEYS, sorted(desktop ^ DESKTOP_PAYLOAD_KEYS)
    assert android == ANDROID_PAYLOAD_KEYS, sorted(android ^ ANDROID_PAYLOAD_KEYS)
    assert desktop - android == DESKTOP_ONLY_PAYLOAD_KEYS
    assert android - desktop == ANDROID_ONLY_PAYLOAD_KEYS


# --- remote chats parity (#569): Kotlin chats codecs + Compose browse surface --

ANDROID_APP_ROOT = REPO_ROOT / "android" / "app" / "src" / "main" / "java" / "ai" / "zara" / "app"
DESKTOP_REMOTE_CHATS = REPO_ROOT / "zara" / "desktop" / "windows" / "remote_chats.py"


def _android_kotlin_source(relative: str) -> str:
    return (ANDROID_APP_ROOT / relative).read_text(encoding="utf-8")


CHAT_WIRE_FIELDS = (
    "chats",
    "truncated",
    "chat",
    "conversation_id",
    "title",
    "principal_id",
    "device_id",
    "started_at",
    "updated_at",
    "message_count",
    "messages",
    "role",
    "text",
    "timestamp",
)


def test_android_chats_codec_mirrors_the_python_wire_schema() -> None:
    codec = _android_kotlin_source("runtime/ZaraTextCodec.kt")
    wire = _android_kotlin_source("peer/RemoteChats.kt")

    assert '"type" to "chats.list"' in codec
    assert '"type" to "chats.read"' in codec
    assert '"chats.list.completed" ->' in codec
    assert '"chats.read.completed" ->' in codec
    for field in CHAT_WIRE_FIELDS:
        assert f'"{field}"' in wire, field
    assert "MAX_CHAT_SUMMARIES = 256" in wire
    assert "MAX_CHAT_MESSAGES = 500" in wire
    assert "MAX_CHAT_MESSAGE_CHARS = 8192" in wire
    for role in ("user", "assistant", "tool", "system"):
        assert f'"{role}"' in wire


def test_android_remote_chats_surface_mirrors_the_desktop_dialog() -> None:
    assert "class RemoteChatsDialog" in DESKTOP_REMOTE_CHATS.read_text(encoding="utf-8")
    surface = _android_kotlin_source("ui/RemoteChatsSurface.kt")
    assert "fun RemoteChatsSurface" in surface
    assert "Remote chats" in surface
    assert "onRefresh" in surface
    assert "RemoteChatsOrigin.LOCAL_UNAVAILABLE" in surface or "unavailable" in surface


def test_android_remote_chats_is_reachable_and_wired() -> None:
    navigation = _android_kotlin_source("ui/AppNavigation.kt")
    zara_app = _android_kotlin_source("ui/ZaraApp.kt")
    codec = _android_kotlin_source("runtime/ZaraTextCodec.kt")
    actor = _android_kotlin_source("runtime/ZaraTextClientActor.kt")
    controller = _android_kotlin_source("runtime/AndroidTextSessionController.kt")
    session = _android_kotlin_source("AndroidAppSession.kt")
    activity = _android_kotlin_source("MainActivity.kt")

    assert 'RemoteChats(AppMenu.Settings, "Remote chats")' in navigation
    assert "AppSurface.RemoteChats" in zara_app
    assert "AppSurface.RemoteChats -> RemoteChatsSurface(" in zara_app
    assert "fun encodeChatsList(" in codec
    assert "fun encodeChatsRead(" in codec
    assert "TextServerMessage.ChatsListCompleted ->" in actor
    assert "TextServerMessage.ChatsReadCompleted ->" in actor
    assert "fun remoteChats(" in controller
    assert "fun readRemoteChat(" in controller
    assert "fun remoteChats(" in session
    assert "fun readRemoteChat(" in session
    assert "remoteChatsState" in activity
    assert "onRefreshRemoteChats" in activity
    assert "onOpenRemoteChat" in activity


# --- zara-interpret summary parity (#154): Python formatter + shared fixture --

ZARA_INTERPRET_CONTRACT_DOC = REPO_ROOT / "docs" / "intentframe-contract.md"
ZARA_INTERPRET_SUMMARY_FORMATTER = (
    REPO_ROOT / "zara" / "runtime" / "frame_summary.py"
)
ZARA_INTERPRET_SUMMARY_FIXTURE = (
    REPO_ROOT / "t" / "fixtures" / "zara_interpret_summaries.json"
)


def _summary_slot_value(tagged: dict) -> SlotValue:
    if "text" in tagged:
        return TextValue(text=tagged["text"])
    if "number" in tagged:
        return NumberValue(value=tagged["number"])
    if "duration" in tagged:
        return DurationValue(seconds=tagged["duration"])
    if "datetime" in tagged:
        return DateTimeValue(**tagged["datetime"])
    if "ref" in tagged:
        return RefValue(kind=tagged["ref"]["kind"], id=tagged["ref"]["id"])
    if "boolean" in tagged:
        return BoolValue(value=tagged["boolean"])
    return object()


def _summary_frame(case_frame: dict) -> IntentFrame:
    slots = tuple(
        FilledSlot(
            name=slot["name"],
            value=_summary_slot_value(slot["value"]),
            origin=SlotOrigin.UTTERANCE,
        )
        for slot in case_frame.get("slots", ())
    )
    return IntentFrame(
        intent_ns=case_frame["intent_ns"],
        intent_name=case_frame["intent_name"],
        slots=slots,
        status=FrameStatus(case_frame["status"]),
        missing=tuple(case_frame.get("missing", ())),
        alternatives=tuple(case_frame.get("alternatives", ())),
        invalid_slot=case_frame.get("invalid_slot"),
        invalid_reason=case_frame.get("invalid_reason"),
    )


def test_zara_interpret_summary_contract_is_pinned() -> None:
    doc = ZARA_INTERPRET_CONTRACT_DOC.read_text(encoding="utf-8")
    for marker in (
        "zara-interpret summary grammar (v1)",
        "missing=",
        "alternatives=",
        "invalid=",
        "tool_name",
        "280-character",
        "event layer",
        "t/fixtures/zara_interpret_summaries.json",
    ):
        assert marker in doc, marker

    formatter = ZARA_INTERPRET_SUMMARY_FORMATTER.read_text(encoding="utf-8")
    assert "def format_frame_summary(frames: Sequence[IntentFrame]) -> str:" in formatter

    fixture = json.loads(ZARA_INTERPRET_SUMMARY_FIXTURE.read_text(encoding="utf-8"))
    assert fixture["grammar"] == "zara-interpret-summary-v1"
    for case in fixture["cases"]:
        frames = [_summary_frame(case_frame) for case_frame in case["frames"]]
        if "error" in case:
            with pytest.raises(ValueError):
                format_frame_summary(frames)
        else:
            assert format_frame_summary(frames) == case["expected"], case["name"]


ANDROID_SUMMARY_FIXTURE = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "test"
    / "resources"
    / "zara_interpret_summaries.json"
)
ANDROID_SUMMARY_FORMATTER = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "prolog"
    / "FrameSummary.kt"
)
ANDROID_SYMBOLIC_CONTROLLER = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "prolog"
    / "PureSymbolicConversationController.kt"
)


def test_android_zara_interpret_fixture_is_byte_identical() -> None:
    assert ANDROID_SUMMARY_FIXTURE.read_bytes() == ZARA_INTERPRET_SUMMARY_FIXTURE.read_bytes()


def test_android_symbolic_controller_renders_resolver_route_as_zara_interpret_block() -> None:
    source = ANDROID_SYMBOLIC_CONTROLLER.read_text(encoding="utf-8")

    resolver_start = source.index("private fun resolverTurn")
    explicit_start = source.index("private fun explicitTurn")
    interpret = source.index('"zara-interpret"', resolver_start)
    raw_join = source.index('joinToString("\\n")', explicit_start)

    assert resolver_start < interpret < explicit_start < raw_join
    resolver_region = source[resolver_start:explicit_start]
    assert 'joinToString("\\n")' not in resolver_region
    assert "TurnActivityBlock.Kind.Command(" in resolver_region
    assert "CommandState.Succeeded" in resolver_region
    assert "CommandState.Failed" in source


def test_android_frame_summary_formatter_carries_canonical_grammar_markers() -> None:
    formatter = ANDROID_SUMMARY_FORMATTER.read_text(encoding="utf-8")
    for marker in (
        "fun formatZaraInterpretSummary(",
        'joinToString(", ")',
        'joinToString("\\n")',
        "missing=",
        "alternatives=",
        "invalid=",
    ):
        assert marker in formatter, marker


# --- SSH box parity (#664 sibling of desktop `zara box`): both surfaces own ---
# --- a named box inventory plus a managed tunnel to tcp://127.0.0.1:<port> ---

DESKTOP_BOX_SOURCE = REPO_ROOT / "zara" / "remote" / "boxes.py"
ANDROID_BOX_INVENTORY = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "runtime"
    / "BoxInventory.kt"
)
ANDROID_BOX_TUNNEL = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "runtime"
    / "BoxTunnel.kt"
)
ANDROID_BOX_UI = REPO_ROOT / "android/app/src/main/java/ai/zara/app/ui/ZaraApp.kt"
ANDROID_BOX_CATALOG = REPO_ROOT / "android" / "gradle" / "libs.versions.toml"
ANDROID_BOX_BUILD = REPO_ROOT / "android" / "app" / "build.gradle.kts"


def test_both_surfaces_own_a_named_box_inventory_and_tunnel() -> None:
    desktop = DESKTOP_BOX_SOURCE.read_text(encoding="utf-8")
    for marker in (
        "class BoxStore",
        "class BoxTunnel",
        "def connect_box",
        "def disconnect_box",
    ):
        assert marker in desktop, marker

    inventory = ANDROID_BOX_INVENTORY.read_text(encoding="utf-8")
    for marker in (
        "class BoxInventory",
        "fun add(",
        "fun remove(",
        "fun setActive(",
    ):
        assert marker in inventory, marker

    tunnel = ANDROID_BOX_TUNNEL.read_text(encoding="utf-8")
    for marker in (
        "class BoxTunnel",
        "fun start(",
        "fun stop(",
        "fun assignedEndpoint(",
    ):
        assert marker in tunnel, marker

    ui = ANDROID_BOX_UI.read_text(encoding="utf-8")
    for marker in ("BOXES", "tunnel active", "DIRECT ENDPOINT"):
        assert marker in ui, marker


def test_loopback_tunnel_endpoint_form_is_shared_by_both_surfaces() -> None:
    desktop = DESKTOP_BOX_SOURCE.read_text(encoding="utf-8")
    assert 'f"tcp://127.0.0.1:{local_port}"' in desktop
    android_tunnel = ANDROID_BOX_TUNNEL.read_text(encoding="utf-8")
    assert 'String.format("tcp://127.0.0.1:%d", ' in android_tunnel


def test_android_tunnels_use_the_sanctioned_jsch_dependency() -> None:
    catalog = ANDROID_BOX_CATALOG.read_text(encoding="utf-8")
    assert 'group = "com.github.mwiede"' in catalog
    assert 'name = "jsch"' in catalog
    assert "Apache-2.0" in catalog

    build = ANDROID_BOX_BUILD.read_text(encoding="utf-8")
    assert "implementation(libs.jsch)" in build


# --- context usage meter + compaction controls parity (#618): the prompt ---
# --- area shows one runtime-owned usage snapshot on both surfaces, with ---
# --- compaction disabled honestly on projection (prolog_rlm) runtimes ---

DESKTOP_CHAT_WIDGETS = REPO_ROOT / "zara" / "desktop" / "chat_widgets.py"
DESKTOP_QUICK_WINDOW = REPO_ROOT / "zara" / "desktop" / "windows" / "quick.py"
DESKTOP_CHAT_WINDOW = REPO_ROOT / "zara" / "desktop" / "windows" / "chat.py"
ANDROID_ZARA_APP = REPO_ROOT / "android" / "app" / "src" / "main" / "java" / "ai" / "zara" / "app" / "ui" / "ZaraApp.kt"
ANDROID_MAIN_ACTIVITY = REPO_ROOT / "android" / "app" / "src" / "main" / "java" / "ai" / "zara" / "app" / "MainActivity.kt"
ANDROID_TEXT_CODEC = REPO_ROOT / "android" / "app" / "src" / "main" / "java" / "ai" / "zara" / "app" / "runtime" / "ZaraTextCodec.kt"
ANDROID_TEXT_ACTOR = REPO_ROOT / "android" / "app" / "src" / "main" / "java" / "ai" / "zara" / "app" / "runtime" / "ZaraTextClientActor.kt"
CONTEXT_USAGE_WIRE_COMMANDS = ("context.usage", "context.compact", "context.compaction")
CONTEXT_USAGE_WIRE_RECEIPTS = (
    "context.usage.ok",
    "context.compact.ok",
    "context.compaction.ok",
)


def test_context_meter_lives_in_the_prompt_area_on_both_surfaces() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    zara_app = ANDROID_ZARA_APP.read_text(encoding="utf-8")

    assert "class ContextMeter(QLabel):" in widgets
    assert "auto_compact_toggled = Signal()" in widgets
    composer_row = quick.split("composer_row = QHBoxLayout()", 1)[1].split(
        "shell_layout.addLayout(composer_row)", 1
    )[0]
    assert "self.context_meter" in composer_row
    assert "self.context_compact_button" in composer_row
    assert composer_row.index("self.context_meter") < composer_row.index("self.composer,")
    assert composer_row.index("self.context_compact_button") < composer_row.index(
        "self.composer,"
    )

    android_row = zara_app.split("private fun CompactComposer(", 1)[1].split(
        "private fun ContextMeterChip(", 1
    )[0]
    assert 'testTag("zara.composer.context-meter")' in zara_app
    assert 'testTag("zara.composer.compact")' in android_row
    assert android_row.index("ContextMeterChip(") < android_row.index("Spacer(Modifier.weight(1f))")
    assert android_row.index("ContextMeterChip(") < android_row.index("CompactIcon")


def test_context_meter_numbers_come_from_the_runtime_snapshot_on_both_surfaces() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    zara_app = ANDROID_ZARA_APP.read_text(encoding="utf-8")
    main_activity = ANDROID_MAIN_ACTIVITY.read_text(encoding="utf-8")

    assert "def set_usage(self, usage: Optional[ContextUsageSnapshot]) -> None:" in widgets
    assert "FetchContextUsage(conversation_id=self.current_conversation_id)" in quick
    assert "ContextUsageReceipt" in quick
    assert "snapshot.active_conversation_id != self.current_conversation_id" in quick

    assert "appSession.fetchContextUsage(conversationId)" in main_activity
    assert "applyContextUsageSnapshot(snapshot: ContextUsageSnapshot)" in main_activity
    assert "snapshot.activeConversationId != conversationId" in main_activity
    meter_chip = zara_app.split("private fun ContextMeterChip(", 1)[1].split(
        "private fun contextMeterDescription(", 1
    )[0]
    assert "it.budgetTokens > 0L" in meter_chip
    assert "(it.usedTokens * 100) / it.budgetTokens" in meter_chip


def test_context_compaction_toggle_gesture_is_symmetric_and_deliberate() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    zara_app = ANDROID_ZARA_APP.read_text(encoding="utf-8")
    main_activity = ANDROID_MAIN_ACTIVITY.read_text(encoding="utf-8")

    assert "Qt.MouseButton.RightButton" in widgets
    assert "self.auto_compact_toggled.emit()" in widgets
    assert "SetContextAutoCompact(enabled=not enabled)" in quick

    chip = zara_app.split("private fun ContextMeterChip(", 1)[1].split(
        "private fun contextMeterDescription(", 1
    )[0]
    assert "detectTapGestures(" in chip
    assert "onLongPress = {" in chip
    assert "onToggleContextAutoCompact" in main_activity
    assert "setContextAutoCompact(next)" in main_activity
    assert "contextUsage = previous" in main_activity, "a failed toggle rolls back"


def test_projection_runtimes_disable_compaction_honestly_on_both_surfaces() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    zara_app = ANDROID_ZARA_APP.read_text(encoding="utf-8")

    assert "compaction is unavailable" in widgets
    assert "supported = usage is not None and usage.compaction_supported" in widgets
    assert "snapshot.compaction_supported" in quick
    assert (
        "Context compaction unavailable on this projection runtime" in zara_app
    )
    description = zara_app.split("private fun contextMeterDescription(", 1)[1].split(
        "@Composable", 1
    )[0]
    assert '"Projection runtime: context usage not tracked, compaction unavailable"' in description


def test_context_usage_wire_vocabulary_matches_on_both_surfaces() -> None:
    desktop = (REPO_ROOT / "zara" / "zmq_transport.py").read_text(encoding="utf-8")
    desktop_codec = (REPO_ROOT / "zara" / "protocol_runtime.py").read_text(encoding="utf-8")
    android_codec = ANDROID_TEXT_CODEC.read_text(encoding="utf-8")
    android_actor = ANDROID_TEXT_ACTOR.read_text(encoding="utf-8")

    for command in CONTEXT_USAGE_WIRE_COMMANDS:
        assert f'"{command}"' in desktop, command
        assert f'"{command}"' in android_codec, command
    for receipt in CONTEXT_USAGE_WIRE_RECEIPTS:
        assert f'"{receipt}"' in desktop, receipt
        assert f'"{receipt}"' in android_codec, receipt
    for field in (
        "used_tokens",
        "budget_tokens",
        "auto_compact",
        "auto_compact_threshold_pct",
        "compaction_supported",
        "active_conversation_id",
    ):
        assert f'"{field}"' in desktop_codec, field
        assert f'"{field}"' in android_codec, field
    assert "sealed interface ContextReceipt" in android_actor
    assert "ContextCompactedReceipt" in desktop
    assert "ContextReceipt.Compacted" in android_actor


def test_turn_failure_reason_is_carried_on_both_surfaces() -> None:
    desktop_service = (REPO_ROOT / "zara" / "desktop" / "conversation" / "service.py").read_text(
        encoding="utf-8"
    )
    android_codec = ANDROID_TEXT_CODEC.read_text(encoding="utf-8")
    android_actor = ANDROID_TEXT_ACTOR.read_text(encoding="utf-8")
    main_activity = ANDROID_MAIN_ACTIVITY.read_text(encoding="utf-8")

    # Desktop: the message-row error field carries the wire failure reason,
    # falling back to the generic text when the daemon sends none.
    assert 'reason = event.reason or "assistant failed"' in desktop_service
    assert "message.error = reason" in desktop_service

    # Android: the codec accepts the extended failure body {"success", "reason"}
    # and parses the reason as an optional bounded string.
    assert 'rejectUnknown(body, setOf("success", "reason"), "turn.completed body")' in android_codec
    assert 'reason = body["reason"]?.let { requireBoundedText(body, "reason") }' in android_codec

    # Android: the decoded reason becomes the failed-turn terminal error details;
    # successes never carry error details and blank reasons keep the fallback.
    assert "errorDetails = event.reason?.takeIf { !event.success && it.isNotBlank() }?.let(::truncateToErrorDetailsLimit)" in android_actor

    # Android back-compat: a reason-less failure keeps the legacy body shape
    # (optional parse, no wireRequired) and the generic diagnostic fallback.
    assert "result?.success == false -> result.errorDetails ?: appSession.captureChatError(" in main_activity

    # Android: the reason is truncated to the persisted error-details bound —
    # ConversationStore.completeTurn throws beyond ChatErrorDetails.MAX_BYTES,
    # so an oversized daemon reason must never reach the store untruncated.
    assert "import ai.zara.app.diagnostics.ChatErrorDetails" in android_actor
    assert "if (bytes.size <= ChatErrorDetails.MAX_BYTES) return reason" in android_actor
    assert "(bytes[limit].toInt() and 0xC0) == 0x80" in android_actor


def test_wire_protocol_v4_negotiation_and_post_v3_vocabulary_match_on_both_surfaces() -> None:
    """#643 (on the #639/v3 precedent): both surfaces advertise v4; the
    post-v3 expandable-activity vocabulary (bounded tool inputs/diff
    previews) is gated at the daemon encoder and mirrored by the Android
    codec, while assistant.thought stays v3-gated (#651) and v2/v3 floor
    peers keep exactly today's shapes."""
    zmq_transport = (REPO_ROOT / "zara" / "zmq_transport.py").read_text(encoding="utf-8")
    protocol_runtime = (REPO_ROOT / "zara" / "protocol_runtime.py").read_text(encoding="utf-8")
    protocol_source = (REPO_ROOT / "zara" / "protocol.py").read_text(encoding="utf-8")
    android_codec = ANDROID_TEXT_CODEC.read_text(encoding="utf-8")

    # Both surfaces advertise protocol v4 in their hello.
    assert '"versions": [1, 2, 3, 4]' in zmq_transport
    assert '"versions" to listOf(1L, 2L, 3L, 4L)' in android_codec

    # The daemon negotiates the highest mutually supported version.
    assert "SUPPORTED_PROTOCOL_VERSIONS = (1, 2, 3, 4)" in protocol_source
    assert (
        "version for version in SUPPORTED_PROTOCOL_VERSIONS if version in versions" in zmq_transport
    )

    # Post-v2 unsolicited vocabulary stays gated on the negotiated version
    # (the v2/v3 floor keeps pre-#589 shapes).
    assert "carry_post_v2_vocabulary" in protocol_runtime
    assert "if carry_post_v2_vocabulary and event.reason:" in protocol_runtime
    assert "if carry_post_v2_vocabulary:\n                body[\"result\"]" in protocol_runtime

    # Post-v3 expandable-activity vocabulary is gated on negotiated v4 with
    # named bounded constants (#643).
    assert "carry_post_v3_vocabulary" in protocol_runtime
    assert "if carry_post_v3_vocabulary and event.inputs:" in protocol_runtime
    assert "if carry_post_v3_vocabulary and event.diff:" in protocol_runtime
    assert "MAX_TOOL_INPUTS_CHARS = 1024" in protocol_source
    assert "MAX_TOOL_DIFF_CHARS = 4096" in protocol_source
    assert '"assistant.thought"' in protocol_source
    assert '"assistant.thought"' in zmq_transport
    assert '"assistant.thought"' in android_codec

    # The desktop client still decodes the new fields leniently and the
    # Android codec mirrors the v4 optional bounded previews.
    assert "optionalBoundedToolResult" in android_codec
    assert "optionalBoundedToolInputs" in android_codec
    assert "optionalBoundedToolDiff" in android_codec
    assert 'setOf("tool_run_id", "tool_name", "inputs")' in android_codec
    assert 'setOf("tool_run_id", "tool_name", "success", "result", "diff")' in android_codec
    assert 'setOf("tool_run_id", "tool_name", "reason", "result")' in android_codec


# --- provider reasoning + thinking blocks (#471/#643/#651): the daemon ---
# --- captures hidden reasoning and streams it as the v3-gated ---
# --- assistant.thought delta; desktop reduces it into the same ---
# --- expandable activity layers as Android's TurnActivityBlock model ---

DESKTOP_CONVERSATION_SERVICE = (
    REPO_ROOT / "zara" / "desktop" / "conversation" / "service.py"
)
ANDROID_TURN_ACTIVITY = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "conversations"
    / "TurnActivity.kt"
)


def test_provider_reasoning_is_captured_and_wire_gated_on_both_surfaces() -> None:
    graph = (REPO_ROOT / "zara" / "agent" / "graph.py").read_text(encoding="utf-8")
    stream = (REPO_ROOT / "zara" / "agent" / "stream_events.py").read_text(
        encoding="utf-8"
    )
    protocol_source = (REPO_ROOT / "zara" / "protocol.py").read_text(encoding="utf-8")
    protocol_runtime = (REPO_ROOT / "zara" / "protocol_runtime.py").read_text(
        encoding="utf-8"
    )
    zmq_transport = (REPO_ROOT / "zara" / "zmq_transport.py").read_text(encoding="utf-8")
    service = DESKTOP_CONVERSATION_SERVICE.read_text(encoding="utf-8")
    android_codec = ANDROID_TEXT_CODEC.read_text(encoding="utf-8")
    android_actor = ANDROID_TEXT_ACTOR.read_text(encoding="utf-8")
    android_tracker = ANDROID_TURN_ACTIVITY.read_text(encoding="utf-8")

    # Runtime: all provider reasoning shapes are captured instead of being
    # dropped by _content_text (Anthropic thinking blocks, DeepSeek-style
    # reasoning_content kwargs, and generic reasoning content blocks).
    assert "def _reasoning_text(chunk: Any) -> str:" in graph
    assert 'kwargs.get("reasoning_content")' in graph
    assert 'block_type == "thinking"' in graph
    assert 'block_type == "reasoning"' in graph

    # The typed stream event carries reasoning deltas; nothing
    # provider-specific escapes the runtime contract.
    assert "class ThoughtDelta(LLMStreamEvent):" in stream
    assert "class ThoughtCompleted(LLMStreamEvent):" in stream

    # Wire (#643): the pinned assistant.thought {text} delta, bounded and
    # v3-gated — v2 floor peers never receive the unknown type.
    assert '"assistant.thought"' in protocol_source
    assert "assistant.thought requires protocol v3" in protocol_runtime
    assert "_wire_thought_text" in protocol_runtime
    assert "reasoning lifecycle boundaries stay in process" in protocol_runtime
    assert '"assistant.thought"' in zmq_transport

    # Desktop reduction mirrors Android's existing TurnActivityBlock.Kind.
    # Thought model: bounded reasoning segments as expandable activity.
    assert "MAX_THOUGHT_CHARS" in zmq_transport
    assert '"Thought: "' in service
    assert "events.ReasoningStarted" in service
    assert "events.ReasoningDelta" in service
    assert "events.ReasoningCompleted" in service
    assert "MAX_THOUGHT_CHARS = 4_096" in android_tracker
    assert "data class Thought(val text: String) : Kind" in android_tracker

    # Android parity remainder (#651/#643): the codec parses the bounded
    # assistant.thought delta and the parsed deltas are wired into the
    # TurnActivityTracker as Thought blocks (desktop mirror, not display
    # model only).
    assert '"assistant.thought"' in android_codec
    assert "data class ThoughtDelta(" in android_codec
    assert 'rejectUnknown(body, setOf("text"), "assistant.thought body")' in android_codec
    assert "maxThoughtChars = 4096" in android_codec
    assert "data class Thought(val text: String) : TurnActivityEvent" in android_tracker
    assert "is TurnActivityEvent.Thought ->" in android_tracker
    assert "TurnActivityEvent.Thought(event.text)" in android_actor

    # #659: the Android-half v4 bound constants themselves, not just the
    # validator helper names — the char/byte pair is the accept-set contract
    # the producer clamps are checked against.
    assert "maxToolInputsChars = 1024" in android_codec
    assert "maxToolInputsBytes = 1024 * 4" in android_codec
    assert "maxToolDiffChars = 4096" in android_codec
    assert "maxToolDiffBytes = 4096 * 4" in android_codec
    assert "maxApprovalInputsBytes = 1024" in android_codec


def test_desktop_thinking_blocks_use_the_activity_expansion_layers() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    assert 'THOUGHT_TOOL_NAMES = frozenset({"thought"})' in widgets
    assert "def is_thought_record(record) -> bool:" in widgets
    assert 'f"Thought for {seconds}s"' in widgets, "the header ticks live (#651)"
    assert "_THOUGHT_CLOCK_INTERVAL_MS" in widgets


# --- subagent activity parity (#647): both surfaces classify the existing ---
# --- tool_name "subagent" token — no new wire vocabulary; the #653 summary ---
# --- and the expanded layers distinguish subagent runs on both surfaces ---

ANDROID_TURN_ACTIVITY_BLOCKS = (
    REPO_ROOT
    / "android"
    / "app"
    / "src"
    / "main"
    / "java"
    / "ai"
    / "zara"
    / "app"
    / "ui"
    / "TurnActivityBlocks.kt"
)


def test_subagent_activity_parity_is_pinned_on_both_surfaces() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    android_tracker = ANDROID_TURN_ACTIVITY.read_text(encoding="utf-8")
    android_blocks = ANDROID_TURN_ACTIVITY_BLOCKS.read_text(encoding="utf-8")

    # Both surfaces classify the SAME existing wire token; the wire family
    # (tool.started/completed/failed/cancelled) is unchanged.
    assert 'SUBAGENT_TOOL_NAMES = frozenset({"subagent"})' in widgets
    assert 'SUBAGENT_TOOL_NAME = "subagent"' in android_tracker

    # Desktop: summary row segment (#653 layer) + inspectable segment.
    assert "def is_subagent_record(record) -> bool:" in widgets
    assert "def subagent_child_call_counts(messages)" in widgets
    assert '(counts.subagents, "subagent", "subagents"),' in widgets
    assert "def subagent_status_text(status: MessageStatus) -> str:" in widgets
    assert '"Status: {subagent_status_text(message.status)}"' in widgets
    assert "child {noun}" in widgets

    # Android: chip segment + lifecycle wording with the same status words.
    assert "val TurnActivityBlock.Kind.Command.isSubagent: Boolean" in android_tracker
    assert '"1 subagent"' in android_tracker
    assert '"$subagents subagents"' in android_tracker
    assert '"Subagent running"' in android_blocks
    assert '"Subagent completed"' in android_blocks
    assert '"Subagent failed' in android_blocks
    assert '"Subagent cancelled"' in android_blocks
    assert "isSubagent -> subagentLabel()" in android_blocks

    # Stale-running parity: cancellation settles in-flight rows on both
    # surfaces (desktop TurnCancelled reduction; Android tracker settling).
    service = DESKTOP_CONVERSATION_SERVICE.read_text(encoding="utf-8")
    assert "message.status = MessageStatus.CANCELLED" in service
    assert "fun cancelInFlight(reason: String)" in android_tracker
    android_actor = ANDROID_TEXT_ACTOR.read_text(encoding="utf-8")
    assert "activityTracker.cancelInFlight(" in android_actor


# --- tool revoke affordance parity (#526 slice 3): desktop chips right-click ---
# --- a previously-allowed tool row to revoke it; Android lands the wire codec ---
# --- pair now and the mirror surface (its own revoke UI) with the UI slice ---

DESKTOP_APPROVAL_ACTIONS = REPO_ROOT / "zara" / "desktop" / "approval_actions.py"


def test_tool_revoke_affordance_and_wire_pair_match_on_both_surfaces() -> None:
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    actions = DESKTOP_APPROVAL_ACTIONS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    chat = (REPO_ROOT / "zara" / "desktop" / "windows" / "chat.py").read_text(encoding="utf-8")
    android_codec = ANDROID_TEXT_CODEC.read_text(encoding="utf-8")
    android_actor = ANDROID_TEXT_ACTOR.read_text(encoding="utf-8")

    # Desktop affordance: rows for always-allowed tools + right-click revoke.
    assert "tool_revoke_requested = Signal(str)" in widgets
    assert "class PermissionMenu(QMenu)" in widgets
    assert "Revoke always-allow" in widgets
    assert "right-click a tool to revoke" in widgets
    # The command goes through the trusted bridge path, not store mutation.
    assert "ClearToolAlways(" in actions
    assert "def revoke_tool_always(self, tool_name: str) -> None:" in actions
    assert "_revocation_requests" in actions
    assert "if receipt.revoked:" in actions
    for window_source in (quick, chat):
        assert (
            "self.permission_chip.tool_revoke_requested.connect(self.revoke_tool_always)"
            in window_source
        )

    # Android codec pair mirrors the frozen desktop wire contract (#526 slice 2).
    for wire_type in ("approval.always.clear", "approval.always.clear.accepted"):
        assert f'"{wire_type}"' in android_codec, wire_type
    assert "fun encodeApprovalAlwaysClear(" in android_codec
    assert "ApprovalAlwaysCleared(" in android_codec
    assert 'requireBoolean(body, "revoked")' in android_codec
    assert "ApprovalAlwaysCleared" in android_actor


# --- per-chat model pin + skill selection parity (settings_providers_pages) ---

PIN_SKILL_WIRE_TYPES = (
    "conversation.pin",
    "conversation.pin.fetch",
    "conversation.pinned",
    "conversation.pin.snapshot",
    "conversation.skills",
    "conversation.skills.accepted",
    "skill.catalog",
    "skill.catalog.completed",
)

ANDROID_HISTORY_STORE = (
    ANDROID_APP_ROOT / "history" / "PortableConversationStore.kt"
)


def test_android_pin_and_skill_codec_mirrors_the_python_wire_schema() -> None:
    python_codec = "\n".join(
        (REPO_ROOT / "zara" / name).read_text(encoding="utf-8")
        for name in ("protocol_runtime.py", "zmq_transport.py")
    )
    android_codec = _android_kotlin_source("runtime/ZaraTextCodec.kt")
    android_actor = _android_kotlin_source("runtime/ZaraTextClientActor.kt")

    for wire_type in PIN_SKILL_WIRE_TYPES:
        assert f'"{wire_type}"' in python_codec, wire_type
        assert f'"{wire_type}"' in android_codec, wire_type

    # The typed receipt bodies must stay closed on both platforms.
    for body_key in ("conversation_id", "endpoint", "key_source", "applied", "skills"):
        assert body_key in python_codec, body_key
        assert f'"{body_key}"' in android_codec, body_key

    # The actor routes the receipts like the desktop bridge does.
    for receipt in ("ConversationPin", "ConversationPinSnapshot", "ConversationSkills", "SkillCatalog"):
        assert f"ApprovalReceipt.{receipt}(" in android_actor, receipt


def test_android_pin_mirror_persists_the_shared_snapshot_columns() -> None:
    schema = (REPO_ROOT / "zara" / "conversation_schema.sql").read_text(encoding="utf-8")
    store = ANDROID_HISTORY_STORE.read_text(encoding="utf-8")

    assert "schema v5" in schema
    for column in ("provider_endpoint", "provider_key_source", "skills"):
        assert column in schema, column
        assert column in store, column

    # Both platforms upgrade legacy v4 databases in place; neither drops rows.
    assert "repairPinColumns" in store
    assert "ALTER TABLE" in store
    assert "DROP TABLE" not in store
    assert "val providerEndpoint" in store
    assert "fun recordPinSnapshot(" in store


def test_android_chat_pin_ui_mirrors_the_desktop_providers_skills_pages() -> None:
    desktop_providers = "\n".join(
        (REPO_ROOT / "zara" / "desktop" / name).read_text(encoding="utf-8")
        for name in ("windows/chat.py", "provider_actions.py")
    )
    android_activity = (
        ANDROID_APP_ROOT / "MainActivity.kt"
    ).read_text(encoding="utf-8")
    android_ui = _android_kotlin_source("ui/ZaraApp.kt")

    # Desktop: pin/skills commands are submitted and receipts consumed.
    for marker in (
        "PinConversation(",
        "RequestConversationPin(",
        "SetConversationSkills(",
        "RequestSkillCatalog(",
    ):
        assert marker in desktop_providers, marker

    # Android: same commands over the wire with the same inherit semantics.
    for marker in (
        "fun onChatModelPinned(",
        "fun onChatSkillsSelected(",
        "appSession.conversationPin(",
        "appSession.conversationSkills(",
    ):
        assert marker in android_activity, marker
    assert "Model for this chat" in android_ui
    assert "Inherit default skills" in android_ui


def test_slash_command_menu_is_registry_driven_above_both_desktop_prompts() -> None:
    """#652 contract: the composer slash menu reads the Prolog command
    registry through the same runtime seam the submissions resolve against,
    and it is wired above the composer shell on every desktop chat surface
    (full chat, quick copilot, copilot).

    Android remainder: the Compose command sheet reading the same registry
    is tracked with #652 and lands as its own Android slice; this contract
    pins the desktop projection it must mirror.
    """
    widgets = DESKTOP_CHAT_WIDGETS.read_text(encoding="utf-8")
    quick = DESKTOP_QUICK_WINDOW.read_text(encoding="utf-8")
    chat = DESKTOP_CHAT_WINDOW.read_text(encoding="utf-8")
    copilot = (REPO_ROOT / "zara" / "desktop" / "windows" / "copilot.py").read_text(
        encoding="utf-8"
    )
    support = (REPO_ROOT / "zara" / "desktop" / "slash_support.py").read_text(
        encoding="utf-8"
    )

    # One shared menu widget and one shared resolution controller.
    assert "class SlashCommandMenu(QFrame)" in widgets
    assert 'setObjectName("zaraSlashMenu")' in widgets
    assert "command_chosen = Signal(object)" in widgets
    assert "class SlashCommandController(QObject)" in support
    assert "slash_commands:resolve_slash_decision(" in support
    assert "slash_commands:slash_command_summary(N, D, K, A)" in support
    # Invoke actions never bypass the effect gate: classification happens in
    # Prolog before execution, gated runs need explicit confirmation.
    assert "command_loop:query_touches_effects(" in support
    assert "def _confirm_invoke_dialog" in support

    # Every desktop chat surface owns the menu directly above the composer:
    # chat and quick construct it, the copilot inherits it and re-takes the
    # widget into its adaptive chat column.
    assert "self.slash_menu = SlashCommandMenu()" in chat
    assert "self.slash_menu = SlashCommandMenu()" in quick
    assert "self.slash_menu," in copilot
    assert "SlashCommandController(" in chat
    assert "SlashCommandController(" in quick
    assert "addWidget(self.slash_menu)" in chat
    assert "addWidget(self.slash_menu)" in quick
    assert "chat_layout.addWidget(widget)" in copilot

    # The composer routes slash keys to the menu: Enter completes or submits,
    # arrows move the selection, Escape dismisses.
    assert "menu.completion_text(active)" in widgets
    assert "menu.move_selection(-1)" in widgets
    assert "menu.move_selection(1)" in widgets
    assert "menu.dismiss()" in widgets

    # Submissions starting with '/' resolve through the registry first and
    # are never sent to the model as turns.
    assert "if self.slash_controller.handle_submission(text):" in chat
    assert "if self.slash_controller.handle_submission(text):" in quick
