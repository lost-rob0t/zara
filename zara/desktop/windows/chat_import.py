"""Desktop chat-history import flow over the zara-chat-import plugin tools.

THESIS: Importing a chat export into memory is one consent-gated route with
the plugin's own tool payloads as the only source of truth.
OWN-WORLD: detect → preview → consent → exclusions → progress → report, with
forget as the always-available recovery stage; the UI parses nothing.
STORY: Pick an export, read the honest preview, tick both consent flags,
exclude conversations, watch the tool run, act on the report.
"""

from __future__ import annotations

import json
import logging
import threading
from dataclasses import dataclass
from typing import Any, Callable, Iterable, Optional

from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import (
    QCheckBox,
    QDialog,
    QFileDialog,
    QFrame,
    QHBoxLayout,
    QLabel,
    QProgressBar,
    QPushButton,
    QStackedWidget,
    QVBoxLayout,
    QWidget,
)

from zara.plugins.loader import iter_plugin_files, load_plugin_module

try:
    from zara.memory import _CHROMADB_AVAILABLE
except ImportError:
    _CHROMADB_AVAILABLE = False

LOG = logging.getLogger(__name__)

PLUGIN_NAME = "zara-chat-import"

IMPORT_STAGES = (
    "detect",
    "preview",
    "consent",
    "exclusions",
    "progress",
    "report",
    "forget",
)

IMPORT_TOOL_SLOW_STAGES = "parse → distill → embed → index"

PLUGIN_UNAVAILABLE_HINT = (
    f"Install or enable the {PLUGIN_NAME} plugin "
    "(registry: github:lost-rob0t/zara-plugins#zara-chat-import), then "
    "restart Zara. The desktop drives that plugin's chat_import tools."
)

_CONSENT_STATEMENT = (
    "What is stored: dated, provenance-stamped memory records for each kept "
    "conversation (title, distilled gist, message census, real timestamps, "
    "export hash), plus social records where the export carries them and the "
    "authors are opted in.\n"
    "Where: your local Zara memory store (per-principal Chroma collections) "
    "on this machine — nothing leaves it.\n"
    "Local-only: the import runs entirely offline with zero network access. "
    "Excluded conversations are never stored."
)


class ChatImportDriverUnavailable(RuntimeError):
    """The zara-chat-import plugin is not installed, enabled, or loadable."""


@dataclass(frozen=True)
class ImportOutcome:
    """One settled plugin-tool result; the payload is always verbatim."""

    stage: str
    kind: str
    payload: dict
    detail: str = ""
    after_cancel: bool = False


@dataclass(frozen=True)
class ExclusionRow:
    conversation_id: str
    title: str
    checkbox: QCheckBox


def memory_preflight(config) -> tuple[str, ...]:
    """Actionable memory warnings shown before any import work starts."""

    try:
        section = dict(config.get_section("memory") or {})
    except Exception:
        section = {}
    warnings: list[str] = []
    enabled = section.get("enabled", True)
    if enabled is False:
        warnings.append(
            "Long-term memory is disabled (memory.enabled=false) — imports "
            "would not persist. Enable Long-term memory under Tools & "
            "Privacy, save, and restart Zara."
        )
    elif not isinstance(enabled, bool):
        warnings.append(
            "memory.enabled must be true or false — fix it in config.toml "
            "before importing."
        )
    if not _CHROMADB_AVAILABLE:
        warnings.append(
            "ChromaDB is unavailable — memory is using the volatile local "
            "fallback (the memory manager's fallback warning). Imported "
            "history will not survive a restart."
        )
    return tuple(warnings)


def classify_payload(payload: dict) -> str:
    status = str(payload.get("status", ""))
    if status == "preview":
        return "preview"
    if status == "imported":
        return "imported"
    if status == "purged":
        return "purged"
    if status == "error":
        if isinstance(payload.get("partial_state"), dict):
            return "partial_failure"
        return "error"
    return "error"


def _detail_for(kind: str, payload: dict) -> str:
    if kind == "error":
        if payload.get("error_kind") == "plugin_unavailable":
            return PLUGIN_UNAVAILABLE_HINT
        message = str(payload.get("error", ""))
        if "recognize" in message:
            return (
                "Zara could not detect this file as a chat export. Pick a "
                "supported archive: a ChatGPT, Claude, Discord, or opencode "
                "export."
            )
        if "could not be parsed" in message:
            return (
                "The archive is damaged or unreadable — re-export it and "
                "try again."
            )
    return ""


def _join_detail(prefix: str, detail: str) -> str:
    if not detail:
        return prefix
    return f"{prefix} {detail}"


def _stored_count(scope_result: Any) -> int:
    return int(scope_result.get("stored", 0) or 0)


def report_lines(flow: "ChatImportFlow") -> list[str]:
    """Render the completion report from the retained tool payloads."""

    payload = flow.report_payload or {}
    preview = flow.preview or {}
    personal = payload.get("personal") or {}
    social = payload.get("social") or {}
    lines: list[str] = []
    stored = _stored_count(personal) + _stored_count(social)
    lines.append(f"{stored} conversation records imported into memory")
    excluded = int(personal.get("skipped_excluded", 0) or 0)
    lines.append(
        f"{excluded} conversation{'s' if excluded != 1 else ''} excluded by you"
    )
    do_not_remember = int(personal.get("skipped_do_not_remember", 0) or 0)
    lines.append(
        f"{do_not_remember} conversation{'s' if do_not_remember != 1 else ''} "
        "skipped as do-not-remember"
    )
    window = preview.get("date_window") or {}
    earliest = str(window.get("earliest") or "")
    latest = str(window.get("latest") or "")
    undated = window.get("undated", 0)
    if earliest and latest:
        lines.append(
            f"Date window: {earliest[:10]} → {latest[:10]} ({undated} undated)"
        )
    export_sha = str(payload.get("export_sha", "") or preview.get("export_sha", ""))
    if export_sha:
        lines.append(f"export_sha: {export_sha}")
    forget_hint = str(payload.get("forget_hint", "") or "")
    if forget_hint:
        lines.append(f"Forget this import later with: {forget_hint}")
    source = str(payload.get("source", "") or "")
    if source:
        lines.append(
            f"Fetch a conversation verbatim with fetch_chat_conversation("
            f"source='{source}', conversation_id='<id>')"
        )
    return lines


def _plugin_entry_hint(path) -> bool:
    normalized = str(path).replace("_", "-").lower()
    return "chat" in normalized and "import" in normalized


def _thread_executor(fn: Callable[[], None]) -> None:
    threading.Thread(target=fn, name="zara-chat-import", daemon=True).start()


def _default_file_chooser(parent) -> str:
    chosen, _filter = QFileDialog.getOpenFileName(
        parent,
        "Choose a chat export archive",
        "",
        "Chat exports (*.zip *.json);;All files (*)",
    )
    return chosen


class InstalledChatImportDriver:
    """Drive the installed zara-chat-import plugin's tool surface by name.

    Discovery scans the configured module search paths for the plugin's
    registry-derived entrypoint, loads it with the shared plugin loader,
    and matches its metadata name. Tool calls go through the plugin's own
    schema-validated StructuredTools — the exact calls an agent makes.
    """

    def __init__(self, plugin: Any) -> None:
        self.plugin = plugin
        self._tools = {tool.name: tool for tool in plugin.tools()}

    @classmethod
    def discover(
        cls,
        config,
        *,
        search_paths: Optional[Iterable[Any]] = None,
    ) -> "InstalledChatImportDriver":
        paths = (
            list(search_paths)
            if search_paths is not None
            else config.get_module_search_paths()
        )
        for entry in iter_plugin_files(paths):
            if not _plugin_entry_hint(entry):
                continue
            try:
                module = load_plugin_module(entry)
                factory = getattr(module, "create_plugin", None)
                plugin = factory() if callable(factory) else None
            except Exception as error:
                LOG.warning(
                    "chat-import plugin entry %s failed to load: %s", entry, error
                )
                continue
            metadata = getattr(plugin, "metadata", None)
            if getattr(metadata, "name", "") == PLUGIN_NAME:
                return cls(plugin)
        raise ChatImportDriverUnavailable(
            f"the {PLUGIN_NAME} plugin is not installed or is disabled"
        )

    def _invoke(self, name: str, arguments: dict) -> dict:
        payload = json.loads(self._tools[name].invoke(arguments))
        if isinstance(payload, dict):
            return payload
        return {"status": "error", "error": f"tool {name} returned a non-object payload"}

    def import_export(
        self,
        path_or_uri: str,
        provider: str = "auto",
        dry_run: bool = True,
        consent: bool = False,
        exclude_conversation_ids: Optional[Iterable[str]] = None,
    ) -> dict:
        return self._invoke(
            "chat_import.import",
            {
                "path_or_uri": path_or_uri,
                "provider": provider,
                "dry_run": dry_run,
                "consent": consent,
                "exclude_conversation_ids": list(exclude_conversation_ids or []),
            },
        )

    def status(self) -> dict:
        return self._invoke("chat_import.status", {})

    def forget(self, source: str, channel_id: str = "", consent: bool = False) -> dict:
        return self._invoke(
            "chat_import.forget",
            {"source": source, "channel_id": channel_id, "consent": consent},
        )


class ChatImportFlow(QObject):
    """Stage machine over the plugin tools; one blocking call at a time.

    Heavy driver calls run on the caller's thread — the dialog launches them
    off the Qt thread. Cancel is honest: the plugin tool call cannot be
    interrupted, so cancel stops any FURTHER stage from launching and the
    late true payload renders marked ``after_cancel``.
    """

    stage_changed = Signal(str)
    outcome_ready = Signal(object)
    status_changed = Signal(str)

    def __init__(
        self,
        driver_factory: Callable[[], Any],
        parent: Optional[QObject] = None,
    ) -> None:
        super().__init__(parent)
        self._driver_factory = driver_factory
        self._driver: Optional[Any] = None
        self._stage = "detect"
        self._preview: Optional[dict] = None
        self._report_payload: Optional[dict] = None
        self._dry_run_confirmed = False
        self._consent_confirmed = False
        self._excluded_ids: list[str] = []
        self._busy = False
        self._cancel_requested = False
        self._cancelled_run = False
        self._forget_source: Optional[str] = None

    @property
    def stage(self) -> str:
        return self._stage

    @property
    def preview(self) -> Optional[dict]:
        return self._preview

    @property
    def report_payload(self) -> Optional[dict]:
        return self._report_payload

    @property
    def dry_run_confirmed(self) -> bool:
        return self._dry_run_confirmed

    @property
    def consent_confirmed(self) -> bool:
        return self._consent_confirmed

    @property
    def excluded_ids(self) -> list[str]:
        return list(self._excluded_ids)

    @property
    def busy(self) -> bool:
        return self._busy

    @property
    def cancel_requested(self) -> bool:
        return self._cancel_requested

    @property
    def forget_source(self) -> Optional[str]:
        return self._forget_source

    def _resolve_driver(self) -> Any:
        if self._driver is None:
            self._driver = self._driver_factory()
        return self._driver

    def _set_stage(self, stage: str) -> None:
        self._stage = stage
        self.stage_changed.emit(stage)

    def _refuse(self, detail: str) -> None:
        self._emit_outcome(
            ImportOutcome(
                self._stage,
                "refused",
                {"status": "error", "error": detail},
                detail,
            )
        )

    def _emit_outcome(self, outcome: ImportOutcome) -> None:
        self.outcome_ready.emit(outcome)

    def _driver_error(self, error: BaseException) -> dict:
        if isinstance(error, ChatImportDriverUnavailable):
            return {
                "status": "error",
                "error_kind": "plugin_unavailable",
                "error": str(error),
            }
        return {"status": "error", "error": f"chat import tool failed: {error}"}

    def _call_driver(self, method: str, *args, **kwargs) -> dict:
        try:
            return getattr(self._resolve_driver(), method)(*args, **kwargs)
        except Exception as error:
            return self._driver_error(error)

    def start_preview(self, path: str) -> None:
        if self._busy:
            self._refuse("One import call runs at a time; wait for it to finish.")
            return
        path = str(path or "").strip()
        if not path:
            self._refuse("Choose a chat export archive first.")
            return
        self._cancelled_run = False
        self._cancel_requested = False
        self._dry_run_confirmed = False
        self._consent_confirmed = False
        self._set_stage("detect")
        self._busy = True
        self.status_changed.emit("Detecting the export provider…")
        payload = self._call_driver("import_export", path)
        self._busy = False
        self._apply_payload(payload, success_stage="preview", error_stage="detect")

    def confirm_import(self) -> None:
        if self._busy:
            self._refuse("An import call is already running.")
            return
        if self._cancelled_run:
            self._refuse("Cancel stopped this run — start again from a fresh preview.")
            return
        if not (self._dry_run_confirmed and self._consent_confirmed):
            self._set_stage("consent")
            self._refuse(
                "Real import requires BOTH confirmations (run the real import, "
                "and consent to storing locally). Nothing was stored."
            )
            return
        preview = self._preview
        if preview is None:
            self._refuse("Run a preview first.")
            return
        self._set_stage("progress")
        self._busy = True
        self.status_changed.emit(
            f"Import tool running: {IMPORT_TOOL_SLOW_STAGES}…"
        )
        payload = self._call_driver(
            "import_export",
            str(preview.get("path", "")),
            provider=str(preview.get("provider", "") or "auto"),
            dry_run=False,
            consent=True,
            exclude_conversation_ids=list(self._excluded_ids),
        )
        self._busy = False
        if self._cancel_requested:
            self._cancelled_run = True
        self._apply_payload(payload, success_stage="report", error_stage="report")

    def cancel(self) -> None:
        if not self._busy:
            return
        self._cancel_requested = True
        self.status_changed.emit(
            "Cancel requested — the running import tool call cannot be "
            "interrupted; its real result will be shown when it returns and "
            "no further stage will launch."
        )

    def set_exclusions(self, conversation_ids: Iterable[str]) -> list[str]:
        if isinstance(conversation_ids, str):
            raise ValueError(
                "exclusions must be a list of conversation ids, not a single string"
            )
        cleaned: list[str] = []
        for item in conversation_ids or ():
            value = str(item).strip()
            if value and value not in cleaned:
                cleaned.append(value)
        self._excluded_ids = cleaned
        self._set_stage("exclusions")
        return list(cleaned)

    def enter_consent_gate(self) -> None:
        self._set_stage("consent")

    def set_dry_run_confirmed(self, confirmed: bool) -> None:
        self._dry_run_confirmed = bool(confirmed)

    def set_consent_confirmed(self, confirmed: bool) -> None:
        self._consent_confirmed = bool(confirmed)

    def refresh_status(self) -> None:
        if self._busy:
            self._refuse("An import call is already running.")
            return
        self._busy = True
        payload = self._call_driver("status")
        self._busy = False
        kind = "status" if payload.get("status") == "ok" else "error"
        self._emit_outcome(
            ImportOutcome(self._stage, kind, payload, _detail_for(kind, payload))
        )

    def preview_forget(self, source: str) -> None:
        self._run_forget(source, consent=False)

    def confirm_forget(self, source: str, channel_id: str = "") -> None:
        self._run_forget(source, channel_id=channel_id, consent=True)

    def _run_forget(
        self, source: str, channel_id: str = "", consent: bool = False
    ) -> None:
        if self._busy:
            self._refuse("An import call is already running.")
            return
        source = str(source or "").strip()
        if not source:
            self._refuse("Name the source to forget (for example the provider id).")
            return
        self._forget_source = source
        self._set_stage("forget")
        self._busy = True
        payload = self._call_driver(
            "forget", source, channel_id=channel_id, consent=consent
        )
        self._busy = False
        kind = classify_payload(payload)
        self._emit_outcome(
            ImportOutcome("forget", kind, payload, _detail_for(kind, payload))
        )

    def _apply_payload(
        self, payload: dict, *, success_stage: str, error_stage: str
    ) -> None:
        after_cancel = self._cancel_requested
        self._cancel_requested = False
        kind = classify_payload(payload)
        detail = _detail_for(kind, payload)
        stage = error_stage
        if kind == "preview":
            self._preview = payload
            self._excluded_ids = [
                str(item) for item in payload.get("do_not_remember", []) or []
            ]
            stage = success_stage
        elif kind in {"imported", "partial_failure"}:
            self._report_payload = payload
            source = str(payload.get("source", "") or "").strip()
            if source:
                self._forget_source = source
            stage = "report"
        if after_cancel and kind in {"imported", "partial_failure", "error"}:
            detail = _join_detail(
                "Cancel was requested while the import tool was running; the "
                "result below is its real outcome.",
                detail,
            )
        self._set_stage(stage)
        self._emit_outcome(ImportOutcome(stage, kind, payload, detail, after_cancel))


_STAGE_PAGE = {
    "detect": 0,
    "preview": 1,
    "exclusions": 2,
    "consent": 3,
    "progress": 4,
    "report": 5,
    "forget": 6,
}


class ChatImportDialog(QDialog):
    """The settings "Import chat history" wizard over ChatImportFlow."""

    def __init__(
        self,
        config,
        *,
        parent: Optional[QWidget] = None,
        driver_factory: Optional[Callable[[], Any]] = None,
        executor: Optional[Callable[[Callable[[], None]], None]] = None,
        file_chooser: Optional[Callable[[QWidget], str]] = None,
    ) -> None:
        super().__init__(parent)
        self.setWindowTitle("Import chat history")
        self.setMinimumWidth(680)
        self.config = config
        self._driver_factory = driver_factory or (
            lambda: InstalledChatImportDriver.discover(config)
        )
        self._executor = executor or _thread_executor
        self._file_chooser = file_chooser or _default_file_chooser
        self._closing = False
        self._exclusion_rows: list[ExclusionRow] = []
        self.flow = ChatImportFlow(self._driver_factory)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(22, 20, 22, 18)
        layout.setSpacing(10)

        title = QLabel("Import chat history")
        title.setObjectName("zaraSectionTitle")
        layout.addWidget(title)

        strip = QWidget()
        strip_layout = QHBoxLayout(strip)
        strip_layout.setContentsMargins(0, 0, 0, 0)
        self._stage_labels: dict[str, QLabel] = {}
        for stage in IMPORT_STAGES:
            label = QLabel(stage)
            label.setObjectName("zaraSettingsHint")
            strip_layout.addWidget(label)
            self._stage_labels[stage] = label
        strip_layout.addStretch(1)
        layout.addWidget(strip)

        self.preflight_label = QLabel("\n".join(memory_preflight(config)))
        self.preflight_label.setObjectName("zaraSettingsHint")
        self.preflight_label.setWordWrap(True)
        self.preflight_label.setVisible(bool(self.preflight_label.text()))
        layout.addWidget(self.preflight_label)

        self.status_label = QLabel("Pick a chat export archive to begin.")
        self.status_label.setObjectName("zaraSettingsHint")
        self.status_label.setWordWrap(True)
        layout.addWidget(self.status_label)

        self.stack = QStackedWidget()
        self.stack.addWidget(self._detect_page())
        self.stack.addWidget(self._preview_page())
        self.stack.addWidget(self._exclusions_page())
        self.stack.addWidget(self._consent_page())
        self.stack.addWidget(self._progress_page())
        self.stack.addWidget(self._report_page())
        self.stack.addWidget(self._forget_page())
        layout.addWidget(self.stack, 1)

        self.flow.stage_changed.connect(self._on_stage_changed)
        self.flow.outcome_ready.connect(self._on_outcome)
        self.flow.status_changed.connect(self.status_label.setText)

    # ------------------------------------------------------------------
    # Pages

    def _detect_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        self.choose_button = QPushButton("Choose export file…")
        self.choose_button.setObjectName("zaraPrimaryAction")
        self.choose_button.clicked.connect(self.choose_file)
        self.path_label = QLabel("No file chosen")
        self.path_label.setObjectName("zaraSettingsHint")
        self.path_label.setWordWrap(True)
        self.detect_error_label = QLabel()
        self.detect_error_label.setObjectName("zaraSettingsHint")
        self.detect_error_label.setWordWrap(True)
        layout.addWidget(self.choose_button)
        layout.addWidget(self.path_label)
        layout.addWidget(self.detect_error_label)
        layout.addStretch(1)
        return page

    def _preview_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        self.preview_summary = QLabel()
        self.preview_summary.setWordWrap(True)
        self.exclusions_button = QPushButton("Review exclusions…")
        self.exclusions_button.setObjectName("zaraSecondaryAction")
        self.exclusions_button.clicked.connect(self.open_exclusions)
        layout.addWidget(self.preview_summary)
        layout.addWidget(self.exclusions_button)
        layout.addStretch(1)
        return page

    def _exclusions_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        header = QLabel(
            "Uncheck conversations to exclude them from the import. "
            "Do-not-remember-marked conversations start excluded."
        )
        header.setObjectName("zaraSectionDescription")
        header.setWordWrap(True)
        layout.addWidget(header)
        self.exclusions_host = QWidget()
        self._exclusions_layout = QVBoxLayout(self.exclusions_host)
        self._exclusions_layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(self.exclusions_host, 1)
        self.apply_exclusions_button = QPushButton("Continue")
        self.apply_exclusions_button.setObjectName("zaraPrimaryAction")
        self.apply_exclusions_button.clicked.connect(self.apply_exclusions)
        layout.addWidget(self.apply_exclusions_button)
        return page

    def _consent_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        statement = QLabel(_CONSENT_STATEMENT)
        statement.setWordWrap(True)
        layout.addWidget(statement)
        self.consent_hint_label = QLabel()
        self.consent_hint_label.setObjectName("zaraSettingsHint")
        self.consent_hint_label.setWordWrap(True)
        layout.addWidget(self.consent_hint_label)
        self.dry_run_checkbox = QCheckBox("Run the real import (not a preview)")
        self.consent_checkbox = QCheckBox(
            "I consent to storing this history in my local Zara memory"
        )
        layout.addWidget(self.dry_run_checkbox)
        layout.addWidget(self.consent_checkbox)
        self.import_button = QPushButton("Import now")
        self.import_button.setObjectName("zaraPrimaryAction")
        self.import_button.clicked.connect(self.confirm_import_clicked)
        layout.addWidget(self.import_button)
        layout.addStretch(1)
        return page

    def _progress_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        self.progress_label = QLabel(
            f"Import tool running: {IMPORT_TOOL_SLOW_STAGES}. No per-stage "
            "progress is available; the tool reports one honest result."
        )
        self.progress_label.setWordWrap(True)
        self.progress_bar = QProgressBar()
        self.progress_bar.setRange(0, 0)
        self.cancel_button = QPushButton("Cancel")
        self.cancel_button.setObjectName("zaraDangerAction")
        self.cancel_button.clicked.connect(self.flow.cancel)
        layout.addWidget(self.progress_label)
        layout.addWidget(self.progress_bar)
        layout.addWidget(self.cancel_button)
        layout.addStretch(1)
        return page

    def _report_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        self.report_label = QLabel()
        self.report_label.setWordWrap(True)
        self.partial_panel = QFrame()
        partial_layout = QVBoxLayout(self.partial_panel)
        self.partial_label = QLabel()
        self.partial_label.setWordWrap(True)
        self.forget_partial_button = QPushButton("Forget the partial import…")
        self.forget_partial_button.setObjectName("zaraDangerAction")
        self.forget_partial_button.clicked.connect(self.forget_partial_clicked)
        partial_layout.addWidget(self.partial_label)
        partial_layout.addWidget(self.forget_partial_button)
        self.partial_panel.setVisible(False)
        layout.addWidget(self.report_label)
        layout.addWidget(self.partial_panel)
        self.store_status_label = QLabel()
        self.store_status_label.setObjectName("zaraSettingsHint")
        self.store_status_label.setWordWrap(True)
        layout.addWidget(self.store_status_label)
        self.report_forget_button = QPushButton("Forget this import…")
        self.report_forget_button.setObjectName("zaraSecondaryAction")
        self.report_forget_button.clicked.connect(self.open_forget)
        layout.addWidget(self.report_forget_button)
        layout.addStretch(1)
        return page

    def _forget_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        self.forget_label = QLabel()
        self.forget_label.setWordWrap(True)
        self.purge_consent_checkbox = QCheckBox(
            "I consent to purging every imported and social record of this source"
        )
        self.purge_button = QPushButton("Purge this source")
        self.purge_button.setObjectName("zaraDangerAction")
        self.purge_button.setEnabled(False)
        self.purge_consent_checkbox.toggled.connect(self.purge_button.setEnabled)
        self.purge_button.clicked.connect(self.confirm_forget_clicked)
        layout.addWidget(self.forget_label)
        layout.addWidget(self.purge_consent_checkbox)
        layout.addWidget(self.purge_button)
        layout.addStretch(1)
        return page

    # ------------------------------------------------------------------
    # Test-facing surface

    def stage_strip_states(self) -> list[tuple[str, bool]]:
        return [
            (stage, stage == self.flow.stage) for stage in IMPORT_STAGES
        ]

    def exclusion_rows(self) -> list[ExclusionRow]:
        return list(self._exclusion_rows)

    def prepare_for_close(self) -> None:
        self._closing = True

    # ------------------------------------------------------------------
    # Actions

    def _launch(self, fn: Callable[[], None]) -> None:
        if self._closing:
            return

        def guarded() -> None:
            try:
                fn()
            except Exception:
                LOG.exception("chat import flow call failed")

        self._executor(guarded)

    def choose_file(self) -> None:
        chosen = self._file_chooser(self)
        if not chosen:
            self.status_label.setText("No file chosen.")
            return
        self.path_label.setText(chosen)
        self._launch(lambda: self.flow.start_preview(chosen))

    def open_exclusions(self) -> None:
        self._build_exclusion_rows()
        self.stack.setCurrentIndex(_STAGE_PAGE["exclusions"])

    def _build_exclusion_rows(self) -> None:
        for row in self._exclusion_rows:
            row.checkbox.deleteLater()
        self._exclusion_rows = []
        preview = self.flow.preview or {}
        defaults = set(self.flow.excluded_ids)
        for entry in preview.get("conversations", []) or []:
            conversation_id = str(entry.get("conversation_id", ""))
            title = str(entry.get("title", "")) or conversation_id
            flags = []
            if entry.get("is_do_not_remember"):
                flags.append("do-not-remember")
            if entry.get("memory_scope") == "social":
                flags.append("social")
            label = f"{title} [{conversation_id}]"
            if flags:
                label += f" · {', '.join(flags)}"
            checkbox = QCheckBox(label)
            checkbox.setChecked(conversation_id in defaults)
            row = ExclusionRow(conversation_id, title, checkbox)
            self._exclusion_rows.append(row)
            self._exclusions_layout.addWidget(checkbox)
        self.flow.set_exclusions(sorted(defaults))

    def apply_exclusions(self) -> None:
        checked = [
            row.conversation_id
            for row in self._exclusion_rows
            if row.checkbox.isChecked()
        ]
        self.flow.set_exclusions(checked)
        self.open_consent()

    def set_exclusions(self, conversation_ids) -> None:
        self.flow.set_exclusions(conversation_ids)

    def open_consent(self) -> None:
        self.consent_hint_label.setText(
            str((self.flow.preview or {}).get("consent_hint", ""))
        )
        self.flow.enter_consent_gate()
        self.stack.setCurrentIndex(_STAGE_PAGE["consent"])

    def confirm_import_clicked(self) -> None:
        self.flow.set_dry_run_confirmed(self.dry_run_checkbox.isChecked())
        self.flow.set_consent_confirmed(self.consent_checkbox.isChecked())
        self._launch(self.flow.confirm_import)

    def forget_partial_clicked(self) -> None:
        source = self.flow.forget_source or ""
        self._launch(lambda: self.flow.preview_forget(source))

    def open_forget(self) -> None:
        source = self.flow.forget_source or ""
        self._launch(lambda: self.flow.preview_forget(source))

    def confirm_forget_clicked(self) -> None:
        source = self.flow.forget_source or ""
        self._launch(lambda: self.flow.confirm_forget(source))

    def refresh_status(self) -> None:
        self._launch(self.flow.refresh_status)

    # ------------------------------------------------------------------
    # Rendering

    def _on_stage_changed(self, stage: str) -> None:
        for name, label in self._stage_labels.items():
            marker = "●" if name == stage else "○"
            label.setText(f"{marker} {name}")
        self.stack.setCurrentIndex(_STAGE_PAGE.get(stage, 0))

    def _on_outcome(self, outcome: ImportOutcome) -> None:
        if outcome.kind == "refused":
            self.status_label.setText(outcome.detail)
            return
        if outcome.kind == "preview" and outcome.stage == "preview":
            self._render_preview(outcome.payload)
        elif outcome.kind == "preview" and outcome.stage == "forget":
            self._render_forget_preview(outcome.payload)
        elif outcome.kind == "imported":
            self._render_report(outcome)
        elif outcome.kind == "partial_failure":
            self._render_partial_failure(outcome)
        elif outcome.kind == "purged":
            self._render_purged(outcome)
        elif outcome.kind == "status":
            self._render_store_status(outcome.payload)
        elif outcome.kind == "error":
            self._render_error(outcome)
        if outcome.kind == "imported":
            self.refresh_status()

    def _render_preview(self, payload: dict) -> None:
        self.detect_error_label.setText("")
        window = payload.get("date_window") or {}
        earliest = str(window.get("earliest") or "?")[:10]
        latest = str(window.get("latest") or "?")[:10]
        undated = window.get("undated", 0)
        eras = payload.get("model_eras") or {}
        era_text = ", ".join(
            f"{era} ×{count}" for era, count in sorted(eras.items())
        ) or "none"
        scopes = payload.get("scopes") or {}
        count = payload.get("conversation_count", 0)
        email = payload.get("account_email_masked")
        account = f"Account: {email}" if email else "Account: (none in export)"
        self.preview_summary.setText(
            f"Detected provider: {payload.get('provider', '?')}\n"
            f"{count} conversations · scopes: personal "
            f"{scopes.get('personal', 0)}, social {scopes.get('social', 0)}\n"
            f"Dates: {earliest} → {latest} ({undated} undated)\n"
            f"Model eras: {era_text}\n"
            f"{account}\n"
            f"export_sha: {payload.get('export_sha', '')}"
        )
        self.status_label.setText(str(payload.get("consent_hint", "")))
        self.stack.setCurrentIndex(_STAGE_PAGE["preview"])

    def _render_report(self, outcome: ImportOutcome) -> None:
        self.partial_panel.setVisible(False)
        self.report_label.setText("\n".join(report_lines(self.flow)))
        self.status_label.setText(
            "Import finished." if not outcome.after_cancel else outcome.detail
        )
        self.stack.setCurrentIndex(_STAGE_PAGE["report"])

    def _render_partial_failure(self, outcome: ImportOutcome) -> None:
        payload = outcome.payload
        state = payload.get("partial_state") or {}
        social = state.get("social")
        personal = state.get("personal")
        social_text = (
            f"{_stored_count(social)} social records stored"
            if isinstance(social, dict)
            else "social: nothing stored"
        )
        personal_text = (
            f"{_stored_count(personal)} personal records stored"
            if isinstance(personal, dict)
            else "personal: nothing stored"
        )
        self.partial_label.setText(
            "The import partially stored records before failing:\n"
            f"{social_text}\n{personal_text}\n\n"
            f"{payload.get('recovery_hint', '')}"
        )
        self.forget_partial_button.setEnabled(bool(self.flow.forget_source))
        self.partial_panel.setVisible(True)
        self.report_label.setText("")
        self.status_label.setText(str(payload.get("error", "")))
        self.stack.setCurrentIndex(_STAGE_PAGE["report"])

    def _render_purged(self, outcome: ImportOutcome) -> None:
        payload = outcome.payload
        self.forget_label.setText(
            f"Purged source {payload.get('source', '')}: "
            f"{payload.get('deleted', 0)} records removed."
        )
        self.purge_button.setEnabled(False)
        self.purge_consent_checkbox.setChecked(False)
        self.stack.setCurrentIndex(_STAGE_PAGE["forget"])
        self.refresh_status()

    def _render_forget_preview(self, payload: dict) -> None:
        would = payload.get("would_purge") or {}
        self.forget_label.setText(
            f"Forgetting source {would.get('source', '')} would purge "
            f"{would.get('records', 0)} stored records (live memories are "
            "untouched).\n\n"
            f"{payload.get('consent_hint', '')}"
        )
        self.stack.setCurrentIndex(_STAGE_PAGE["forget"])

    def _render_store_status(self, payload: dict) -> None:
        sources = payload.get("sources") or []
        if not sources:
            self.store_status_label.setText(
                "Store state: no imported sources present."
            )
            return
        lines = ["Store state:"]
        for source in sources:
            lines.append(
                f"· {source.get('source', '?')}: {source.get('records', 0)} "
                f"records across {source.get('conversations', 0)} conversations"
            )
        self.store_status_label.setText("\n".join(lines))

    def _render_error(self, outcome: ImportOutcome) -> None:
        payload = outcome.payload
        message = str(payload.get("error", "unknown error"))
        if outcome.detail:
            message = f"{message}\n\nNext step: {outcome.detail}"
        if outcome.stage == "detect":
            self.detect_error_label.setText(message)
            self.stack.setCurrentIndex(_STAGE_PAGE["detect"])
        elif outcome.stage == "forget":
            self.forget_label.setText(message)
            self.stack.setCurrentIndex(_STAGE_PAGE["forget"])
        else:
            self.report_label.setText(message)
            self.stack.setCurrentIndex(_STAGE_PAGE["report"])


__all__ = [
    "IMPORT_STAGES",
    "ChatImportDialog",
    "ChatImportDriverUnavailable",
    "ChatImportFlow",
    "ImportOutcome",
    "InstalledChatImportDriver",
    "PLUGIN_NAME",
    "classify_payload",
    "memory_preflight",
    "report_lines",
]
