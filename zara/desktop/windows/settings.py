"""Native Zara settings and Prolog source workspace.

THESIS: Configuration is one inspectable route; the surface refuses nested preference cards.
OWN-WORLD: Signal Cabin rails, open forms, semantic theme swatches, and a real code field.
STORY: Choose a look, tune Zara, edit source, add validated facts, save with clear restart truth.
FIRST VIEWPORT: Category rail left, one generous task surface center, save state anchored below.
FORM: The established Signal Cabin operating surface; seed 35e80c4d.
FINISH: unreviewed and undocumented is unfinished; this build ends with the finish review, the verdict, DESIGN.md, and every shipping raster carrying its provenance
"""

from __future__ import annotations

import logging
import os
import re
import shlex
import tempfile
import threading
from collections.abc import Callable
from pathlib import Path
from typing import Any, Optional

from PySide6.QtCore import QRectF, Qt, Signal
from PySide6.QtGui import QColor, QCloseEvent, QPainter, QPaintEvent, QPen, QTextCursor
from PySide6.QtWidgets import (
    QButtonGroup,
    QCheckBox,
    QComboBox,
    QDialog,
    QDialogButtonBox,
    QDoubleSpinBox,
    QFileDialog,
    QFormLayout,
    QFrame,
    QHBoxLayout,
    QInputDialog,
    QLabel,
    QLineEdit,
    QListWidget,
    QListWidgetItem,
    QPlainTextEdit,
    QPushButton,
    QScrollArea,
    QSpinBox,
    QSplitter,
    QStackedWidget,
    QVBoxLayout,
    QWidget,
)

from zara.client_enrollment import ClientEnrollmentError, ClientEnrollmentStore
from zara.config import ConfigError, ZaraConfig
from zara.llm import SUPPORTED_LLM_PROVIDERS
from zara.desktop.inspector import QueryConsoleController
from zara.desktop.preferences import SettingsDocument, SettingsValidationError
from zara.desktop.prolog_studio import (
    PACKAGED_REMOTE_BUDGETS_MS,
    PrologStudioError,
    read_remote_budgets,
    write_remote_budgets,
)
from zara.desktop.windows.pairing_host import (
    list_paired_devices as default_device_lister,
    set_device_nickname as default_device_renamer,
)
from zara.desktop.prolog_studio import (
    ManagedFact,
    ManagedFactStore,
    PrologHighlighter,
    PrologSourceRepository,
    PrologStudioError,
    fact_kind_specs,
)
from zara.desktop.theme import THEME_REGISTRY
from zara.pairing import PairingError, PairingClientProgress, pair_client
from zara.remote.boxes import (
    BoxError,
    BoxStore,
    active_tunnel,
    connect_box,
    disconnect_box,
    ssh_destination,
)
from zara.runtime.commands import PrologQueryReceipt

LOG = logging.getLogger(__name__)
from zara.security_state import SecurityStateError


_CATEGORIES = (
    "Appearance",
    "Providers",
    "Behavior",
    "Skills",
    "Connections",
    "Plugins",
    "Voice & Speech",
    "Tools & Privacy",
    "Prolog IDE",
    "Advanced",
)

# Curated starting points per provider; the picker stays editable so any
# model id works. Grounded on the repo defaults (kb/config.pl, agent
# fallbacks) and the z.ai coding-plan preset.
_MODEL_PRESETS = {
    "ollama": ("llama3.2:latest", "llama3", "mistral"),
    "openai": ("gpt-4", "gpt-4o", "gpt-4o-mini", "glm-4.6"),
    "anthropic": (
        "claude-sonnet-4-20250514",
        "claude-3-5-sonnet-20241022",
        "claude-opus-4-5-20251101",
    ),
    "openrouter": (
        "anthropic/claude-sonnet-4.5",
        "openai/gpt-4o-mini",
        "z-ai/glm-4.6",
        "deepseek/deepseek-chat",
    ),
}

_FACT_LABELS = {
    "app_mapping": "App mapping",
    "direct_app": "Direct app",
    "search_engine": "Search engine",
    "dictation_command": "Dictation command",
    "timer_sound": "Timer sound",
    "alarm_sound": "Alarm sound",
    "llm_provider": "LLM provider",
    "llm_model": "LLM model",
    "llm_endpoint": "LLM endpoint",
    "todo_destination": "TODO destination",
    "todo_context_mode": "TODO context mode",
    "remote_request_timeout": "Remote ack wait",
    "remote_turn_wait": "Remote turn stream wait",
    "verb_intent": "Intent mapping",
}


class RootsList(QWidget):
    """Owner data-access roots editor: add directories, remove selections."""

    def __init__(
        self,
        items: list[str],
        title: str,
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.list_widget = QListWidget()
        self.list_widget.setObjectName("zaraRootsList")
        self.list_widget.setAccessibleName(title)
        self.list_widget.setToolTip(title)
        for item in items:
            self.list_widget.addItem(str(item))

        self.add_button = QPushButton("Add directory…")
        self.add_button.setObjectName("zaraSecondaryAction")
        self.add_button.setAccessibleName(f"{title}: add directory")
        self.add_button.clicked.connect(self._add_from_dialog)
        self.remove_button = QPushButton("Remove selected")
        self.remove_button.setObjectName("zaraSecondaryAction")
        self.remove_button.setAccessibleName(f"{title}: remove selected root")
        self.remove_button.clicked.connect(self.remove_selected)

        buttons = QHBoxLayout()
        buttons.setContentsMargins(0, 0, 0, 0)
        buttons.addWidget(self.add_button)
        buttons.addWidget(self.remove_button)
        buttons.addStretch(1)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(6)
        layout.addWidget(self.list_widget)
        layout.addLayout(buttons)

    def roots(self) -> list[str]:
        return [
            self.list_widget.item(index).text()
            for index in range(self.list_widget.count())
        ]

    def add_root(self, path: str) -> None:
        path = str(path).strip()
        if not path or path in self.roots():
            return
        self.list_widget.addItem(path)

    def remove_selected(self) -> None:
        for item in self.list_widget.selectedItems():
            self.list_widget.takeItem(self.list_widget.row(item))

    def _add_from_dialog(self) -> None:
        chosen = QFileDialog.getExistingDirectory(self, "Add directory")
        if chosen:
            self.add_root(chosen)


class ProfilesEditor(QWidget):
    """Provider definition editor: one row per ``[[llm.profiles]]`` entry.

    The implicit default profile stays in the flat ``[llm]`` fields; this
    editor manages only the named profiles. API keys are masked and are
    written to config.toml only, never into conversation pins.
    """

    def __init__(
        self,
        profiles: list[dict[str, str]],
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.setObjectName("zaraProfilesEditor")
        self._profiles: list[dict[str, str]] = [
            {
                "name": str(profile.get("name") or ""),
                "provider": str(profile.get("provider") or "ollama"),
                "model": str(profile.get("model") or ""),
                "endpoint": str(profile.get("endpoint") or ""),
                "api_key": str(profile.get("api_key") or ""),
            }
            for profile in profiles
        ]

        self.profile_list = QListWidget()
        self.profile_list.setObjectName("zaraProfileList")
        self.profile_list.setAccessibleName("Provider profiles")
        self.profile_list.setMinimumHeight(90)
        self.profile_list.currentRowChanged.connect(self._on_row_changed)

        self.name_input = QLineEdit()
        self.name_input.setAccessibleName("Profile name")
        self.provider_combo = QComboBox()
        self.provider_combo.setAccessibleName("Profile provider")
        for provider in SUPPORTED_LLM_PROVIDERS:
            self.provider_combo.addItem(provider.title(), provider)
        self.model_input = QLineEdit()
        self.model_input.setAccessibleName("Profile model")
        self.model_input.setPlaceholderText("Provider default")
        self.endpoint_input = QLineEdit()
        self.endpoint_input.setAccessibleName("Profile endpoint")
        self.endpoint_input.setPlaceholderText("Provider default")
        self.key_input = QLineEdit()
        self.key_input.setAccessibleName("Profile API key")
        self.key_input.setEchoMode(QLineEdit.EchoMode.Password)
        self.key_input.setPlaceholderText("Leave empty to use the environment")

        self.form = QFormLayout()
        self.form.addRow("Name", self.name_input)
        self.form.addRow("Provider", self.provider_combo)
        self.form.addRow("Model", self.model_input)
        self.form.addRow("Endpoint", self.endpoint_input)
        self.form.addRow("API key", self.key_input)

        self.add_button = QPushButton("Add profile")
        self.add_button.setObjectName("zaraSecondaryAction")
        self.add_button.clicked.connect(self.add_profile)
        self.remove_button = QPushButton("Remove profile")
        self.remove_button.setObjectName("zaraSecondaryAction")
        self.remove_button.clicked.connect(self.remove_selected)
        buttons = QHBoxLayout()
        buttons.setContentsMargins(0, 0, 0, 0)
        buttons.addWidget(self.add_button)
        buttons.addWidget(self.remove_button)
        buttons.addStretch(1)

        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(self.profile_list)
        layout.addLayout(self.form)
        layout.addLayout(buttons)

        for index, profile in enumerate(self._profiles):
            self.profile_list.addItem(profile["name"])
        if self._profiles:
            self.profile_list.setCurrentRow(0)
        else:
            self._clear_fields()

    def profiles(self) -> list[dict[str, str]]:
        self.commit_editor()
        return [dict(profile) for profile in self._profiles]

    def profile_names(self) -> list[str]:
        return [profile["name"] for profile in self._profiles]

    def profile(self, name: str) -> dict[str, str]:
        for profile in self._profiles:
            if profile["name"] == name:
                return dict(profile)
        raise KeyError(name)

    def upsert_profile(self, profile: dict[str, str]) -> None:
        self.commit_editor()
        cleaned = {
            "name": str(profile.get("name") or "").strip(),
            "provider": str(profile.get("provider") or "ollama"),
            "model": str(profile.get("model") or "").strip(),
            "endpoint": str(profile.get("endpoint") or "").strip(),
            "api_key": str(profile.get("api_key") or ""),
        }
        for index, existing in enumerate(self._profiles):
            if existing["name"] == cleaned["name"]:
                self._profiles[index] = cleaned
                self._reload_list(index)
                return
        self._profiles.append(cleaned)
        self._reload_list(len(self._profiles) - 1)

    def select_profile(self, name: str) -> None:
        for index, profile in enumerate(self._profiles):
            if profile["name"] == name:
                self.profile_list.setCurrentRow(index)
                return
        raise KeyError(name)

    def key_field(self) -> QLineEdit:
        return self.key_input

    def commit_editor(self) -> None:
        index = self.profile_list.currentRow()
        if index < 0 or index >= len(self._profiles):
            return
        self._profiles[index] = self._fields()

    def add_profile(self) -> None:
        self.commit_editor()
        base = "new-profile"
        name = base
        counter = 2
        while name in self.profile_names():
            name = f"{base}-{counter}"
            counter += 1
        provider = str(self.provider_combo.currentData() or "ollama")
        self._profiles.append(
            {"name": name, "provider": provider, "model": "", "endpoint": "", "api_key": ""}
        )
        self._reload_list(len(self._profiles) - 1)

    def remove_selected(self) -> None:
        row = self.profile_list.currentRow()
        if row < 0:
            return
        del self._profiles[row]
        self._reload_list(min(row, len(self._profiles) - 1))

    def _reload_list(self, select_row: int) -> None:
        self.profile_list.blockSignals(True)
        self.profile_list.clear()
        for profile in self._profiles:
            self.profile_list.addItem(profile["name"])
        self.profile_list.blockSignals(False)
        if self._profiles:
            self.profile_list.setCurrentRow(max(0, min(select_row, len(self._profiles) - 1)))
            self._load_fields(self._profiles[self.profile_list.currentRow()])
        else:
            self._clear_fields()

    def _fields(self) -> dict[str, str]:
        return {
            "name": self.name_input.text().strip(),
            "provider": str(self.provider_combo.currentData() or "ollama"),
            "model": self.model_input.text().strip(),
            "endpoint": self.endpoint_input.text().strip(),
            "api_key": self.key_input.text(),
        }

    def _load_fields(self, profile: dict[str, str]) -> None:
        self.name_input.setText(profile["name"])
        index = self.provider_combo.findData(profile["provider"])
        self.provider_combo.setCurrentIndex(max(0, index))
        self.model_input.setText(profile["model"])
        self.endpoint_input.setText(profile["endpoint"])
        self.key_input.setText(profile["api_key"])

    def _clear_fields(self) -> None:
        self._load_fields(
            {"name": "", "provider": "ollama", "model": "", "endpoint": "", "api_key": ""}
        )

    def _on_row_changed(self, row: int) -> None:
        if 0 <= row < len(self._profiles):
            self._load_fields(self._profiles[row])


class ThemePreviewButton(QPushButton):
    """A compact, faithful preview of one complete semantic palette."""

    def __init__(self, theme_key: str, parent: Optional[QWidget] = None) -> None:
        definition = THEME_REGISTRY[theme_key]
        super().__init__(definition.label, parent)
        self.setObjectName("zaraThemePreview")
        self.theme_key = theme_key
        self.colors = definition.colors
        self.setCheckable(True)
        self.setAccessibleName(f"Use {definition.label} theme")
        self.setToolTip(definition.description)
        self.setMinimumSize(112, 72)

    def paintEvent(self, event: QPaintEvent) -> None:  # noqa: N802 - Qt API
        event.accept()
        painter = QPainter(self)
        painter.setRenderHint(QPainter.RenderHint.Antialiasing)
        rect = QRectF(self.rect()).adjusted(2.0, 2.0, -2.0, -2.0)
        emphasized = self.isChecked() or self.hasFocus()
        border = self.colors["primary"] if emphasized else self.colors["line_strong"]
        painter.setPen(QPen(QColor(border), 2.0 if emphasized else 1.0))
        painter.setBrush(QColor(self.colors["ground"]))
        painter.drawRoundedRect(rect, 10.0, 10.0)

        panel = QRectF(rect.left() + 8.0, rect.top() + 9.0, rect.width() - 16.0, 24.0)
        painter.setPen(Qt.PenStyle.NoPen)
        painter.setBrush(QColor(self.colors["panel_lift"]))
        painter.drawRoundedRect(panel, 6.0, 6.0)
        painter.setPen(QColor(self.colors["text"]))
        painter.drawText(panel.adjusted(8.0, 0.0, -4.0, 0.0), Qt.AlignmentFlag.AlignVCenter, self.text())

        for index, key in enumerate(("primary", "active", "danger")):
            painter.setBrush(QColor(self.colors[key]))
            painter.setPen(Qt.PenStyle.NoPen)
            painter.drawEllipse(QRectF(rect.left() + 11.0 + index * 20.0, rect.bottom() - 21.0, 10.0, 10.0))


class FactEditorDialog(QDialog):
    """Guided fact input whose output is ordinary Python data."""

    def __init__(self, parent: Optional[QWidget] = None, fact: ManagedFact | None = None) -> None:
        super().__init__(parent)
        self.setWindowTitle("Edit fact" if fact else "Add fact")
        self.setMinimumWidth(440)
        self.kind_combo = QComboBox()
        for spec in fact_kind_specs():
            self.kind_combo.addItem(_FACT_LABELS[spec.kind], spec.kind)
        self.fields_form = QFormLayout()
        self.inputs: dict[str, QWidget] = {}

        layout = QVBoxLayout(self)
        layout.addWidget(QLabel("Fact type"))
        layout.addWidget(self.kind_combo)
        layout.addLayout(self.fields_form)
        buttons = QDialogButtonBox(
            QDialogButtonBox.StandardButton.Save | QDialogButtonBox.StandardButton.Cancel
        )
        buttons.accepted.connect(self.accept)
        buttons.rejected.connect(self.reject)
        layout.addWidget(buttons)

        self.kind_combo.currentIndexChanged.connect(self._rebuild_fields)
        if fact is not None:
            self.kind_combo.setCurrentIndex(self.kind_combo.findData(fact.kind))
        self._rebuild_fields()
        if fact is not None:
            self._load_fields(fact.fields)

    @property
    def fact_kind(self) -> str:
        return str(self.kind_combo.currentData())

    def values(self) -> dict[str, Any]:
        values: dict[str, Any] = {}
        for name, widget in self.inputs.items():
            if isinstance(widget, QLineEdit):
                value: Any = widget.text().strip()
            elif isinstance(widget, QComboBox):
                value = widget.currentData()
            else:
                continue
            if name in {"argv", "command"}:
                try:
                    value = shlex.split(value)
                except ValueError as error:
                    raise PrologStudioError(f"command could not be parsed: {error}") from error
                name = "argv"
            elif name == "value" and self.fact_kind in {"remote_request_timeout", "remote_turn_wait"}:
                try:
                    value = int(value)
                except ValueError as error:
                    raise PrologStudioError("budget must be an integer millisecond value") from error
            values[name] = value
        return values

    def _clear_fields(self) -> None:
        while self.fields_form.rowCount():
            self.fields_form.removeRow(0)
        self.inputs.clear()

    def _line(self, name: str, label: str, placeholder: str = "") -> None:
        widget = QLineEdit()
        widget.setPlaceholderText(placeholder)
        self.inputs[name] = widget
        self.fields_form.addRow(label, widget)

    def _choice(self, name: str, label: str, choices: list[tuple[str, Any]]) -> None:
        widget = QComboBox()
        for text, value in choices:
            widget.addItem(text, value)
        self.inputs[name] = widget
        self.fields_form.addRow(label, widget)

    def _rebuild_fields(self) -> None:
        self._clear_fields()
        kind = self.fact_kind
        if kind == "app_mapping":
            self._line("name", "App name", "studio")
            self._line("argv", "Command", "code --new-window")
        elif kind == "direct_app":
            self._line("name", "App name", "wireshark")
        elif kind == "search_engine":
            self._line("template", "URL template", "https://example.test/?q=%s")
        elif kind == "dictation_command":
            self._line("argv", "Command", "zara-dictate small cpu")
        elif kind in {"timer_sound", "alarm_sound"}:
            self._line("value", "Sound", "disabled or /path/to/sound.wav")
        elif kind == "llm_provider":
            self._choice(
                "value",
                "Provider",
                [("Ollama", "ollama"), ("OpenAI", "openai"), ("Anthropic", "anthropic")],
            )
        elif kind in {"llm_model", "llm_endpoint", "todo_destination"}:
            self._line("value", _FACT_LABELS[kind])
        elif kind in {"remote_request_timeout", "remote_turn_wait"}:
            self._line("value", _FACT_LABELS[kind], "milliseconds")
        elif kind == "todo_context_mode":
            self._choice(
                "value",
                "Mode",
                [
                    ("Infer", "infer"),
                    ("Infer with LLM", "infer_with_llm"),
                    ("LLM only", "llm_only"),
                ],
            )
        else:
            self._line("phrase", "Phrase", "summon studio")
            self._line("intent", "Action", "open")
            self._choice("arity", "Arguments", [("None", 0), ("One", 1), ("Two", 2), ("Rest", "rest")])

    def _load_fields(self, fields: dict[str, Any]) -> None:
        for name, value in fields.items():
            widget = self.inputs.get(name)
            if isinstance(widget, QLineEdit):
                if name == "argv" and isinstance(value, list):
                    widget.setText(shlex.join(value))
                else:
                    widget.setText(str(value))
            elif isinstance(widget, QComboBox):
                index = widget.findData(value)
                if index >= 0:
                    widget.setCurrentIndex(index)


def default_skill_lister(config: ZaraConfig) -> tuple[Any, ...]:
    """Discover skills over the configured roots; disabled means none."""
    from zara.agent import AgentManager
    from zara.agent.skills import SkillRegistry

    skills_config = config.get_section("skills")
    if not skills_config.get("enabled", True):
        return ()
    roots = AgentManager._skill_roots(None, skills_config)
    return SkillRegistry(roots).discover()


class SettingsWindow(QWidget):
    """One process-owned settings workspace for desktop and Prolog configuration."""

    theme_preview_requested = Signal(str)
    restart_requested = Signal()
    pairing_progress_observed = Signal(str, str)
    pairing_finished = Signal(str, str)
    box_connect_finished = Signal(str, str)
    box_disconnect_finished = Signal(str)
    import_dialog_factory: Optional[Callable[[], object]] = None

    def __init__(
        self,
        config: ZaraConfig,
        *,
        repo_root: Path | None = None,
        prolog_reload: Callable[[], bool] | None = None,
        prolog_query: Callable[[str, int], object] | None = None,
        device_lister: Callable[[ZaraConfig], tuple[dict[str, object], ...]] = default_device_lister,
        device_renamer: Callable[[ZaraConfig, str, str], object] = default_device_renamer,
        catalog_provider: Callable[[], object] | None = None,
        skill_lister: Callable[[ZaraConfig], Any] | None = None,
        parent: Optional[QWidget] = None,
    ) -> None:
        super().__init__(parent)
        self.setObjectName("zaraSettings")
        self.setWindowTitle("Zara Settings")
        self.setMinimumSize(900, 640)
        self.resize(1120, 760)
        self.config = config
        self.document = SettingsDocument(config)
        self.repo_root = (repo_root or Path(__file__).resolve().parents[3]).resolve()
        self.user_prolog_config = config.config_dir / "config.pl"
        if not self.user_prolog_config.exists():
            self.user_prolog_config.write_text("% Zarathushtra User Configuration\n", encoding="utf-8")
        self.fact_store = ManagedFactStore(self.user_prolog_config)
        self.source_repository = PrologSourceRepository(self.repo_root, self.user_prolog_config)
        self.prolog_reload = prolog_reload
        self.prolog_query = prolog_query
        self._device_lister = device_lister
        self._device_renamer = device_renamer
        self._catalog_provider = catalog_provider
        self._skill_lister = skill_lister or default_skill_lister
        self._plugin_entry_labels: list[QLabel] = []
        self._prolog_query_generation = 0
        self._console = QueryConsoleController(prolog_query, self)
        self._console.query_finished.connect(self._finish_prolog_query)
        self._prolog_saved_text = ""
        self._allow_close = False
        self.setting_widgets: dict[str, QWidget] = {}
        self.theme_buttons: list[ThemePreviewButton] = []

        self.category_list = QListWidget()
        self.category_list.setObjectName("zaraSettingsCategories")
        for category in _CATEGORIES:
            self.category_list.addItem(category)
        self.category_list.setFixedWidth(190)

        rail = QWidget()
        rail.setObjectName("zaraSettingsRail")
        rail_layout = QVBoxLayout(rail)
        rail_layout.setContentsMargins(14, 18, 14, 18)
        brand = QLabel("ZARA")
        brand.setObjectName("zaraBrandName")
        rail_layout.addWidget(brand)
        rail_layout.addSpacing(18)
        rail_layout.addWidget(self.category_list, 1)

        self.stack = QStackedWidget()
        self.stack.addWidget(self._appearance_page())
        self.stack.addWidget(self._providers_page())
        self.stack.addWidget(self._behavior_page())
        self.stack.addWidget(self._skills_page())
        self.stack.addWidget(self._connections_page())
        self.stack.addWidget(self._plugins_page())
        self.stack.addWidget(self._voice_page())
        self.stack.addWidget(self._tools_page())
        self.stack.addWidget(self._prolog_page())
        self.stack.addWidget(self._advanced_page())

        self.feedback_label = QLabel("Changes to runtime settings apply after restart.")
        self.feedback_label.setObjectName("zaraSettingsHint")
        self.feedback_label.setWordWrap(True)
        self.save_button = QPushButton("Save settings")
        self.save_button.setObjectName("zaraPrimaryAction")
        self.restart_button = QPushButton("Restart Zara")
        self.restart_button.setObjectName("zaraSecondaryAction")
        footer = QFrame()
        footer.setObjectName("zaraSettingsFooter")
        footer_layout = QHBoxLayout(footer)
        footer_layout.setContentsMargins(22, 12, 22, 14)
        footer_layout.addWidget(self.feedback_label, 1)
        footer_layout.addWidget(self.restart_button)
        footer_layout.addWidget(self.save_button)

        content = QWidget()
        content_layout = QVBoxLayout(content)
        content_layout.setContentsMargins(0, 0, 0, 0)
        content_layout.addWidget(self.stack, 1)
        content_layout.addWidget(footer)

        layout = QHBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(0)
        layout.addWidget(rail)
        layout.addWidget(content, 1)

        self.category_list.currentRowChanged.connect(self.stack.setCurrentIndex)
        self.category_list.setCurrentRow(0)
        self.save_button.clicked.connect(self.save_settings)
        self.restart_button.clicked.connect(self.restart_requested.emit)
        self.pairing_progress_observed.connect(self._on_pairing_progress)
        self.pairing_finished.connect(self._on_pairing_finished)
        self.box_connect_finished.connect(self._on_box_connect_finished)
        self.box_disconnect_finished.connect(self._on_box_disconnect_finished)

    def _page(self, title: str, description: str) -> tuple[QWidget, QFormLayout]:
        body = QWidget()
        body_layout = QVBoxLayout(body)
        body_layout.setContentsMargins(28, 24, 34, 30)
        body_layout.setSpacing(10)
        title_label = QLabel(title)
        title_label.setObjectName("zaraSectionTitle")
        description_label = QLabel(description)
        description_label.setObjectName("zaraSectionDescription")
        description_label.setWordWrap(True)
        body_layout.addWidget(title_label)
        body_layout.addWidget(description_label)
        body_layout.addSpacing(12)
        form = QFormLayout()
        form.setHorizontalSpacing(24)
        form.setVerticalSpacing(13)
        form.setFieldGrowthPolicy(QFormLayout.FieldGrowthPolicy.AllNonFixedFieldsGrow)
        body_layout.addLayout(form)
        body_layout.addStretch(1)
        scroll = QScrollArea()
        scroll.setFrameShape(QFrame.Shape.NoFrame)
        scroll.setWidgetResizable(True)
        scroll.setWidget(body)
        return scroll, form

    def _value(self, dotted_key: str, default: Any) -> Any:
        parts = dotted_key.split(".")
        current: Any = self.config.get_section(parts[0])
        for part in parts[1:]:
            if not isinstance(current, dict) or part not in current:
                return default
            current = current[part]
        return current

    def _register(self, form: QFormLayout, key: str, label: str, widget: QWidget) -> QWidget:
        self.setting_widgets[key] = widget
        form.addRow(label, widget)
        return widget

    def _roots_setting(self, form: QFormLayout, key: str, label: str) -> RootsList:
        widget = RootsList([str(item) for item in self._value(key, []) or []], label)
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _line_setting(self, form: QFormLayout, key: str, label: str, default: str = "") -> QLineEdit:
        widget = QLineEdit(str(self._value(key, default)))
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _check_setting(self, form: QFormLayout, key: str, label: str, default: bool) -> QCheckBox:
        widget = QCheckBox()
        widget.setChecked(bool(self._value(key, default)))
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _spin_setting(
        self,
        form: QFormLayout,
        key: str,
        label: str,
        default: int,
        minimum: int,
        maximum: int,
    ) -> QSpinBox:
        widget = QSpinBox()
        widget.setRange(minimum, maximum)
        widget.setValue(int(self._value(key, default)))
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _double_setting(
        self,
        form: QFormLayout,
        key: str,
        label: str,
        default: float,
        minimum: float,
        maximum: float,
        step: float,
    ) -> QDoubleSpinBox:
        widget = QDoubleSpinBox()
        widget.setRange(minimum, maximum)
        widget.setSingleStep(step)
        widget.setDecimals(2)
        widget.setValue(float(self._value(key, default)))
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _combo_setting(
        self,
        form: QFormLayout,
        key: str,
        label: str,
        choices: list[tuple[str, str]],
        default: str,
    ) -> QComboBox:
        widget = QComboBox()
        for text, value in choices:
            widget.addItem(text, value)
        selected = widget.findData(self._value(key, default))
        widget.setCurrentIndex(max(0, selected))
        return self._register(form, key, label, widget)  # type: ignore[return-value]

    def _profile_models(self, provider: str) -> tuple[str, ...]:
        try:
            profiles = self.config.list_llm_profiles()
        except Exception:
            return ()
        models = []
        for profile in profiles:
            if profile.get("provider") != provider:
                continue
            model = str(profile.get("model") or "").strip()
            if model and model not in models:
                models.append(model)
        return tuple(models)

    def _fill_model_choices(self, widget: QComboBox, provider: str) -> None:
        widget.clear()
        widget.addItem("Provider default", "")
        for model in self._profile_models(provider):
            widget.addItem(model, model)
        for model in _MODEL_PRESETS.get(provider, ()):
            if widget.findData(model) < 0:
                widget.addItem(model, model)

    def _model_setting(
        self,
        form: QFormLayout,
        key: str,
        provider_key: str,
        label: str,
    ) -> QComboBox:
        widget = QComboBox()
        widget.setEditable(True)
        widget.setInsertPolicy(QComboBox.InsertPolicy.NoInsert)
        widget.setAccessibleName("Model")
        self._fill_model_choices(widget, str(self._value(provider_key, "ollama")))
        current = str(self._value(key, "") or "").strip()
        if current:
            index = widget.findData(current)
            if index < 0:
                widget.insertItem(1, current, current)
                index = 1
            widget.setCurrentIndex(index)
        self._register(form, key, label, widget)
        provider_widget = self.setting_widgets.get(provider_key)
        if isinstance(provider_widget, QComboBox):
            provider_widget.currentIndexChanged.connect(
                lambda _index: self._on_provider_model_changed(widget, provider_widget)
            )
        return widget

    def _on_provider_model_changed(self, model_widget: QComboBox, provider_widget: QComboBox) -> None:
        provider = str(provider_widget.currentData() or "ollama")
        keep = model_widget.currentText().strip()
        self._fill_model_choices(model_widget, provider)
        if keep and keep != "Provider default":
            index = model_widget.findData(keep)
            if index < 0:
                model_widget.insertItem(1, keep, keep)
                index = 1
            model_widget.setCurrentIndex(index)

    def _appearance_page(self) -> QWidget:
        page, form = self._page("Appearance", "Choose one complete theme. The preview applies to every open Zara surface immediately.")
        theme = self._combo_setting(
            form,
            "desktop.theme",
            "Theme",
            [(definition.label, key) for key, definition in THEME_REGISTRY.items()],
            "outrun",
        )
        swatches = QWidget()
        swatches.setMinimumHeight(84)
        swatches.setMinimumWidth(max(120, len(THEME_REGISTRY) * 120))
        swatches_layout = QHBoxLayout(swatches)
        swatches_layout.setContentsMargins(0, 4, 0, 4)
        swatches_layout.setSpacing(8)
        group = QButtonGroup(swatches)
        group.setExclusive(True)
        current_key = str(theme.currentData())
        for key in THEME_REGISTRY:
            button = ThemePreviewButton(key)
            button.setChecked(key == current_key)
            button.clicked.connect(lambda _checked=False, value=key: theme.setCurrentIndex(theme.findData(value)))
            group.addButton(button)
            swatches_layout.addWidget(button)
            self.theme_buttons.append(button)
        theme_strip = QScrollArea()
        theme_strip.setObjectName("zaraThemeStrip")
        theme_strip.setFrameShape(QFrame.Shape.NoFrame)
        theme_strip.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAsNeeded)
        theme_strip.setVerticalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        theme_strip.setWidget(swatches)
        theme_strip.setFixedHeight(96)
        form.addRow("Preview", theme_strip)
        theme.currentIndexChanged.connect(lambda _index: self._sync_theme_buttons(str(theme.currentData())))
        theme.currentIndexChanged.connect(lambda _index: self._preview_theme(str(theme.currentData())))
        return page

    def _providers_page(self) -> QWidget:
        page, form = self._page(
            "Providers",
            "Provider definitions and the default selection new chats inherit.",
        )
        self._combo_setting(form, "llm.provider", "Default provider", [("Ollama", "ollama"), ("OpenAI", "openai"), ("Anthropic", "anthropic"), ("OpenRouter", "openrouter")], "ollama")
        self._model_setting(form, "llm.model", "llm.provider", "Default model")
        self._line_setting(form, "llm.endpoint", "Default endpoint")
        editor = ProfilesEditor(self.config.list_llm_profiles()[1:])
        self._register(form, "llm.profiles", "Provider profiles", editor)
        hint = QLabel(
            "Profiles are named provider definitions under [[llm.profiles]]. "
            "API keys are stored in config.toml only; conversations record "
            "where a key came from, never the key itself."
        )
        hint.setObjectName("zaraSettingsHint")
        hint.setWordWrap(True)
        form.addRow("", hint)
        self._spin_setting(form, "llm.history_limit", "History messages", 20, 1, 500)
        self._spin_setting(form, "agent.max_steps", "Maximum tool steps", 10, 1, 100)
        return page

    def _behavior_page(self) -> QWidget:
        page, form = self._page(
            "Behavior",
            "The system prompt every conversation starts from.",
        )
        prompt = QPlainTextEdit(str(self._value("agent.system_prompt", "")))
        prompt.setMaximumHeight(220)
        self._register(form, "agent.system_prompt", "System prompt", prompt)
        return page

    def _skills_page(self) -> QWidget:
        page, form = self._page(
            "Skills",
            "Skill discovery and per-chat skill selection.",
        )
        self._check_setting(form, "skills.enabled", "Skills enabled", True)
        self._check_setting(form, "skills.prolog_enabled", "Prolog skills enabled", True)
        self._roots_setting(form, "skills.search_paths", "Skill search paths")
        self._roots_setting(form, "skills.prolog_search_paths", "Prolog skill search paths")

        self.skills_status = QLabel()
        self.skills_status.setObjectName("zaraSettingsHint")
        self.skills_status.setWordWrap(True)
        form.addRow("Discovery", self.skills_status)
        discovered = QListWidget()
        discovered.setObjectName("zaraDiscoveredSkills")
        discovered.setAccessibleName("Discovered skills")
        discovered.setMinimumHeight(160)
        self.discovered_skills_list = discovered
        form.addRow("Discovered skills", discovered)
        hint = QLabel(
            "A chat loads skills automatically unless you pin a selection on it "
            "with the Skills button in the chat composer."
        )
        hint.setObjectName("zaraSettingsHint")
        hint.setWordWrap(True)
        form.addRow("", hint)
        self.refresh_skills_page()
        return page

    def refresh_skills_page(self) -> None:
        self.discovered_skills_list.clear()
        enabled_widget = self.setting_widgets.get("skills.enabled")
        enabled = enabled_widget.isChecked() if isinstance(enabled_widget, QCheckBox) else True
        if not enabled:
            self.skills_status.setText(
                "Skills are disabled; chats render no skill context until re-enabled."
            )
            return
        try:
            entries = self._skill_lister(self.config)
        except Exception as error:
            LOG.warning("skills settings page discovery failed: %s: %s",
                        type(error).__name__, error)
            self.skills_status.setText(
                f"Skill discovery failed: {type(error).__name__}: {error}"
            )
            return
        self.skills_status.setText(f"{len(entries)} skill(s) discovered.")
        for entry in entries:
            name = str(getattr(entry, "name", "") or "").strip()
            if not name:
                continue
            description = str(getattr(entry, "description", "") or "").strip()
            label = f"{name} — {description}" if description else name
            self.discovered_skills_list.addItem(label)

    def _connections_page(self) -> QWidget:
        page, form = self._page(
            "Connections",
            "Pair this desktop with a Zara server without copying raw CURVE keys.",
        )
        self.pairing_status = QLabel()
        self.pairing_status.setObjectName("zaraSettingsHint")
        self.pairing_status.setWordWrap(True)
        self.pairing_uri_input = QLineEdit()
        self.pairing_uri_input.setPlaceholderText("zara://pair/v1?...")
        self.pairing_uri_input.setClearButtonEnabled(True)
        self.pairing_button = QPushButton("Pair this desktop")
        self.pairing_button.setObjectName("zaraPrimaryAction")
        self.pairing_button.clicked.connect(self.start_desktop_pairing)

        actions = QWidget()
        actions_layout = QHBoxLayout(actions)
        actions_layout.setContentsMargins(0, 0, 0, 0)
        actions_layout.addStretch(1)
        actions_layout.addWidget(self.pairing_button)

        form.addRow("Status", self.pairing_status)
        form.addRow("Pairing URI", self.pairing_uri_input)
        form.addRow("", actions)

        self.pair_remote_button = QPushButton("Pair Remote device")
        self.pair_remote_button.setObjectName("zaraPrimaryAction")
        self.pair_remote_button.clicked.connect(self.open_remote_pairing)
        self.device_list = QListWidget()
        self.device_list.setObjectName("zaraRemoteDeviceList")
        self.device_list.setMinimumHeight(120)
        self.rename_device_button = QPushButton("Rename device")
        self.rename_device_button.setObjectName("zaraSecondaryAction")
        self.rename_device_button.clicked.connect(self.rename_selected_device)
        device_actions = QWidget()
        device_actions_layout = QHBoxLayout(device_actions)
        device_actions_layout.setContentsMargins(0, 0, 0, 0)
        device_actions_layout.addStretch(1)
        device_actions_layout.addWidget(self.rename_device_button)
        self.device_status = QLabel()
        self.device_status.setObjectName("zaraSettingsHint")
        self.device_status.setWordWrap(True)

        form.addRow("", self.pair_remote_button)
        form.addRow("Devices", self.device_list)
        form.addRow("", device_actions)
        form.addRow("", self.device_status)

        budget_specs = {spec.kind: spec for spec in fact_kind_specs()}
        request_low, request_high = budget_specs["remote_request_timeout"].budget_bounds
        turn_low, turn_high = budget_specs["remote_turn_wait"].budget_bounds
        self.remote_request_budget_spin = QSpinBox()
        self.remote_request_budget_spin.setRange(request_low, request_high)
        self.remote_request_budget_spin.setSingleStep(500)
        self.remote_request_budget_spin.setSuffix(" ms")
        self.remote_turn_budget_spin = QSpinBox()
        self.remote_turn_budget_spin.setRange(turn_low, turn_high)
        self.remote_turn_budget_spin.setSingleStep(1_000)
        self.remote_turn_budget_spin.setSuffix(" ms")
        packaged_request_ms, packaged_turn_ms = PACKAGED_REMOTE_BUDGETS_MS
        request_ms, turn_ms = read_remote_budgets(self.user_prolog_config)
        self.remote_request_budget_spin.setValue(
            max(request_low, min(request_ms, self.remote_request_budget_spin.maximum()))
        )
        self.remote_turn_budget_spin.setValue(
            max(turn_low, min(turn_ms, self.remote_turn_budget_spin.maximum()))
        )
        budgets_hint = QLabel(
            "ZARA/1 wait budgets stored as Prolog facts. Clients apply them on their next connect."
        )
        budgets_hint.setObjectName("zaraSettingsHint")
        budgets_hint.setWordWrap(True)
        form.addRow("Ack wait budget", self.remote_request_budget_spin)
        form.addRow("Turn stream wait", self.remote_turn_budget_spin)
        form.addRow("", budgets_hint)

        self.box_list = QListWidget()
        self.box_list.setObjectName("zaraBoxList")
        self.box_list.setMinimumHeight(96)
        self.box_connect_button = QPushButton("Connect")
        self.box_connect_button.setObjectName("zaraPrimaryAction")
        self.box_connect_button.clicked.connect(self.connect_selected_box)
        self.box_disconnect_button = QPushButton("Disconnect")
        self.box_disconnect_button.setObjectName("zaraSecondaryAction")
        self.box_disconnect_button.clicked.connect(self.disconnect_selected_box)
        box_actions = QWidget()
        box_actions_layout = QHBoxLayout(box_actions)
        box_actions_layout.setContentsMargins(0, 0, 0, 0)
        box_actions_layout.addStretch(1)
        box_actions_layout.addWidget(self.box_disconnect_button)
        box_actions_layout.addWidget(self.box_connect_button)
        self.box_status = QLabel()
        self.box_status.setObjectName("zaraSettingsHint")
        self.box_status.setWordWrap(True)
        form.addRow("Boxes", self.box_list)
        form.addRow("", box_actions)
        form.addRow("", self.box_status)

        self._refresh_pairing_status()
        self._refresh_paired_devices()
        self._refresh_boxes()
        return page

    def open_remote_pairing(self) -> None:
        from zara.desktop.windows.pairing_host import PairRemoteDeviceDialog

        dialog = PairRemoteDeviceDialog(self.config, parent=self)
        dialog.session_finished.connect(lambda _device, _error: self._refresh_paired_devices())
        dialog.exec()

    def _refresh_paired_devices(self) -> None:
        self.device_list.clear()
        try:
            devices = self._device_lister(self.config)
        except (OSError, SecurityStateError, TypeError, ValueError) as error:
            self.device_status.setText(f"Paired devices unavailable: {error}")
            return
        self.device_status.setText("")
        for device in devices:
            nickname = str(device.get("nickname") or "").strip()
            label = nickname or "Unnamed device"
            state_label = "active" if device.get("active") else "revoked"
            item = QListWidgetItem(
                f"{label} — {device['device_id']} · {device['principal_kind']} · {state_label}"
            )
            item.setData(Qt.ItemDataRole.UserRole, str(device["device_id"]))
            self.device_list.addItem(item)

    def rename_selected_device(self) -> None:
        item = self.device_list.currentItem()
        if item is None:
            self.device_status.setText("Select a device to rename.")
            return
        device_id = str(item.data(Qt.ItemDataRole.UserRole))
        nickname, confirmed = QInputDialog.getText(
            self,
            "Rename device",
            "Nickname",
            text=item.text().split(" — ", 1)[0] if " — " in item.text() else "",
        )
        if not confirmed:
            return
        try:
            self._device_renamer(self.config, device_id, str(nickname))
        except (OSError, SecurityStateError, TypeError, ValueError) as error:
            self.device_status.setText(f"Nickname was not saved: {error}")
            return
        self._refresh_paired_devices()

    def _refresh_pairing_status(self) -> None:
        try:
            profile = ClientEnrollmentStore.for_config(self.config).ready_profile()
        except ClientEnrollmentError as error:
            self.pairing_status.setText(f"Pairing state error: {error}")
            return
        if profile is None:
            self.pairing_status.setText(
                "Not paired. Run 'zara pair' on the server, then paste its short-lived URI here."
            )
            return
        fingerprint = profile.server_public_key[:8] + "…" + profile.server_public_key[-8:]
        self.pairing_status.setText(
            f"Paired to {profile.endpoint} · server {fingerprint}. Restart Zara to reconnect with it."
        )

    def start_desktop_pairing(self) -> None:
        raw_uri = self.pairing_uri_input.text().strip()
        if not raw_uri:
            self.pairing_status.setText("Paste the zara://pair/v1 URI from the server.")
            return
        self.pairing_button.setEnabled(False)
        self.pairing_uri_input.setEnabled(False)
        self.pairing_status.setText("Contacting the Zara pairing broker…")

        def worker() -> None:
            try:
                outcome = pair_client(
                    raw_uri,
                    config=self.config,
                    on_progress=lambda progress: self.pairing_progress_observed.emit(
                        progress.verification_code,
                        progress.device_id,
                    ),
                )
            except (ClientEnrollmentError, PairingError, OSError, TypeError, ValueError) as error:
                self.pairing_finished.emit("", str(error))
                return
            self.pairing_finished.emit(outcome.endpoint, "")

        threading.Thread(
            target=worker,
            name="zara-desktop-pairing",
            daemon=True,
        ).start()

    def _on_pairing_progress(self, verification_code: str, device_id: str) -> None:
        self.pairing_status.setText(
            f"Verify code {verification_code} on the server, then approve {device_id}."
        )

    def _on_pairing_finished(self, endpoint: str, error: str) -> None:
        self.pairing_button.setEnabled(True)
        self.pairing_uri_input.setEnabled(True)
        self.pairing_uri_input.clear()
        if error:
            self.pairing_status.setText(f"Pairing failed: {error}")
            return
        self._refresh_pairing_status()
        self.feedback_label.setText(
            f"Desktop paired with {endpoint}. Restart Zara to use the authenticated server."
        )

    def _box_store(self) -> BoxStore:
        return BoxStore.for_config(self.config)

    def _refresh_boxes(self) -> None:
        selected = self.box_list.currentItem()
        selected_name = (
            str(selected.data(Qt.ItemDataRole.UserRole))
            if selected is not None
            else None
        )
        self.box_list.clear()
        try:
            boxes = self._box_store().list()
        except (BoxError, OSError) as error:
            self.box_status.setText(f"Boxes unavailable: {error}")
            return
        for box in boxes:
            state = "connected" if active_tunnel(box.name) is not None else "idle"
            item = QListWidgetItem(
                f"{box.name} — {ssh_destination(box)} · remote port {box.remote_port} · {state}"
            )
            item.setData(Qt.ItemDataRole.UserRole, box.name)
            self.box_list.addItem(item)
            if box.name == selected_name:
                self.box_list.setCurrentItem(item)
        if not boxes:
            self.box_status.setText(
                "No boxes yet. Add one with 'zara box add NAME --host HOST'."
            )

    def connect_selected_box(self) -> None:
        item = self.box_list.currentItem()
        if item is None:
            self.box_status.setText("Select a box to connect.")
            return
        name = str(item.data(Qt.ItemDataRole.UserRole))
        if active_tunnel(name) is not None:
            self.box_status.setText(f"Box '{name}' is already connected.")
            return
        self.box_connect_button.setEnabled(False)
        self.box_status.setText(f"Opening tunnel to '{name}'…")

        def worker() -> None:
            try:
                _box, endpoint = connect_box(self._box_store(), name)
            except (BoxError, OSError) as error:
                self.box_connect_finished.emit("", str(error))
                return
            try:
                self.config.set_value("daemon", "endpoint", endpoint)
            except (ConfigError, OSError, ValueError) as error:
                disconnect_box(name)
                self.box_connect_finished.emit(
                    "", f"tunnel opened but the endpoint was not saved: {error}"
                )
                return
            self.box_connect_finished.emit(endpoint, "")

        threading.Thread(
            target=worker,
            name="zara-box-connect",
            daemon=True,
        ).start()

    def _on_box_connect_finished(self, endpoint: str, error: str) -> None:
        self.box_connect_button.setEnabled(True)
        if error:
            self.box_status.setText(f"Connect failed: {error}")
            return
        self.box_status.setText(
            f"Tunnel up at {endpoint}; selected as the daemon endpoint."
        )
        self._refresh_boxes()

    def disconnect_selected_box(self) -> None:
        item = self.box_list.currentItem()
        if item is None:
            self.box_status.setText("Select a box to disconnect.")
            return
        name = str(item.data(Qt.ItemDataRole.UserRole))
        self.box_disconnect_button.setEnabled(False)

        def worker() -> None:
            try:
                stopped = disconnect_box(name)
            except (BoxError, OSError) as error:
                self.box_disconnect_finished.emit(f"Disconnect failed: {error}")
                return
            self.box_disconnect_finished.emit(
                "" if stopped else f"No running tunnel for '{name}'."
            )

        threading.Thread(
            target=worker,
            name="zara-box-disconnect",
            daemon=True,
        ).start()

    def _on_box_disconnect_finished(self, message: str) -> None:
        self.box_disconnect_button.setEnabled(True)
        if message:
            self.box_status.setText(message)
        else:
            self.box_status.setText("Tunnel stopped.")
        self._refresh_boxes()

    def _plugins_page(self) -> QWidget:
        page, form = self._page(
            "Plugins",
            "Installed and discovered plugins with health, capabilities, and configuration entry points.",
        )
        self._plugins_status_label = QLabel("Plugin runtime state is unavailable.")
        self._plugins_status_label.setObjectName("zaraSettingsHint")
        self._plugins_status_label.setWordWrap(True)
        form.addRow("Runtime state", self._plugins_status_label)

        refresh_button = QPushButton("Refresh plugin state")
        refresh_button.setObjectName("zaraSecondaryAction")
        refresh_button.clicked.connect(self.refresh_plugins_page)
        form.addRow("", refresh_button)

        self._plugins_entries_host = QWidget()
        self._plugins_entries_layout = QVBoxLayout(self._plugins_entries_host)
        self._plugins_entries_layout.setContentsMargins(0, 0, 0, 0)
        self._plugins_entries_layout.setSpacing(8)
        form.addRow("Installed plugins", self._plugins_entries_host)

        self.import_chat_history_button = QPushButton("Import chat history…")
        self.import_chat_history_button.setObjectName("zaraSecondaryAction")
        self.import_chat_history_button.clicked.connect(self.open_chat_import)
        import_hint = QLabel(
            "Import chat exports (ChatGPT, Claude, Discord, opencode) into "
            "local memory with explicit consent, previews, and "
            "per-conversation exclusions."
        )
        import_hint.setObjectName("zaraSettingsHint")
        import_hint.setWordWrap(True)
        form.addRow("", import_hint)
        form.addRow("", self.import_chat_history_button)
        self.refresh_plugins_page()
        return page

    def open_chat_import(self) -> None:
        """Open the consent-gated chat-history import wizard."""
        if self.import_dialog_factory is not None:
            self.import_dialog_factory()
            return
        from zara.desktop.windows.chat_import import ChatImportDialog

        dialog = ChatImportDialog(self.config, parent=self)
        dialog.exec()

    def refresh_plugins_page(self) -> None:
        for label in self._plugin_entry_labels:
            self._plugins_entries_layout.removeWidget(label)
            label.deleteLater()
        self._plugin_entry_labels = []

        if self._catalog_provider is None:
            self._plugins_status_label.setText(
                "Plugin runtime state is unavailable: this window has no runtime catalog provider."
            )
            return
        try:
            catalog = self._catalog_provider()
        except Exception as error:
            LOG.exception("plugins settings page catalog provider failed")
            self._plugins_status_label.setText(
                f"Plugin runtime state is unavailable: {type(error).__name__}: {error}"
            )
            return

        entries = list(getattr(catalog, "entries", ()))
        truncated = bool(getattr(catalog, "truncated", False))
        summary = f"{len(entries)} plugin(s) discovered"
        if truncated:
            summary += " (catalog truncated)"
        self._plugins_status_label.setText(summary)

        for index, entry in enumerate(entries):
            try:
                lines = self._plugin_entry_lines(entry)
            except Exception as error:
                LOG.warning(
                    "skipping malformed plugin catalog entry at index %d: %s: %s",
                    index,
                    type(error).__name__,
                    error,
                )
                lines = [
                    f"plugin entry {index} is malformed: {type(error).__name__}: {error}"
                ]
            label = QLabel("<br/>".join(lines))
            label.setWordWrap(True)
            label.setTextFormat(Qt.TextFormat.RichText)
            self._plugins_entries_layout.addWidget(label)
            self._plugin_entry_labels.append(label)

    def _plugin_entry_lines(self, entry) -> list[str]:
        """Render one catalog entry defensively; optional fields may be absent."""
        name = getattr(entry, "name", None)
        if not isinstance(name, str) or not name:
            raise ValueError("catalog entry has no name")
        health = getattr(entry, "health", None)
        health_text = getattr(health, "value", health) or "unknown"
        capabilities = getattr(entry, "capabilities", ()) or ()
        composable = getattr(entry, "composable_capabilities", ()) or ()
        diagnostic = getattr(entry, "diagnostic", "") or ""
        lines = [
            f"<b>{name}</b> {getattr(entry, 'version', '')} ({getattr(entry, 'source', '')})",
            f"health: {health_text} · enabled: {'yes' if getattr(entry, 'enabled', False) else 'no'}",
            f"capabilities: {', '.join(capabilities) or 'none'}",
            f"composable capabilities: {', '.join(composable) or 'none'}",
            f"configure: {getattr(entry, 'config_key', '')} in config.toml",
        ]
        if diagnostic:
            lines.append(f"diagnostic: {diagnostic}")
        return lines

    def _voice_page(self) -> QWidget:
        page, form = self._page("Voice & Speech", "Wake sensitivity, speech recognition, and voice output.")
        self._double_setting(form, "wake.threshold", "Wake threshold", 0.5, 0.0, 1.0, 0.05)
        self._double_setting(form, "wake.silence_duration", "Silence duration", 1.5, 0.1, 30.0, 0.1)
        self._combo_setting(form, "stt.provider", "Speech recognition", [("Faster Whisper", "faster-whisper"), ("whisper.cpp", "whisper-cpp"), ("Whisper", "whisper")], "faster-whisper")
        self._line_setting(form, "stt.model", "Speech model", "small")
        self._combo_setting(form, "stt.device", "Speech device", [("CPU", "cpu"), ("CUDA", "cuda"), ("Vulkan", "vulkan")], "cpu")
        self._combo_setting(form, "tts.provider", "Voice provider", [("LlamaCpp (Pocket)", "llamacpp"), ("Local", "local"), ("ElevenLabs", "11labs"), ("Edge", "edge"), ("Qwen3", "qwen3")], "llamacpp")
        self._check_setting(form, "wake.acknowledgement.enabled", "Immediate acknowledgement", True)
        self._line_setting(form, "wake.acknowledgement.voice", "Acknowledgement voice", "en-US-AriaNeural")
        return page

    def _tools_page(self) -> QWidget:
        page, form = self._page("Tools & Privacy", "Control local tools, memory, file access, and anonymous latency metrics.")
        self._check_setting(form, "tool_approval.approvals_enabled", "Approval prompts (master)", True)
        for key, label, default in (
            ("tools.calculator", "Calculator", True),
            ("tools.get_current_time", "Current time", True),
            ("tools.query_prolog", "Query Prolog", True),
            ("tools.remember", "Remember", True),
            ("tools.recall", "Recall", True),
            ("tools.file_tools", "File tools", False),
            ("memory.enabled", "Long-term memory", True),
            ("latency.enabled", "Latency metrics", True),
        ):
            self._check_setting(form, key, label, default)

        hint = QLabel(
            "File tools read and write only inside these roots. "
            "Relative roots resolve against the repository root; "
            "~ and environment variables expand. Restart Zara to apply."
        )
        hint.setObjectName("zaraSettingsHint")
        hint.setWordWrap(True)
        form.addRow("Data access", hint)
        self._roots_setting(form, "file_tools.readable_roots", "Readable roots")
        self._roots_setting(form, "file_tools.writable_roots", "Writable roots")
        self._spin_setting(form, "file_tools.max_bytes", "Max file size (bytes)", 20000, 1, 100000000)
        return page

    def _prolog_page(self) -> QWidget:
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.setContentsMargins(20, 18, 22, 20)
        header = QHBoxLayout()
        title = QLabel("Prolog IDE")
        title.setObjectName("zaraSectionTitle")
        runtime_badge = QLabel("CANONICAL RUNTIME")
        runtime_badge.setObjectName("zaraSettingsHint")
        header.addWidget(title)
        header.addStretch(1)
        header.addWidget(runtime_badge)
        description = QLabel(
            "Navigate approved sources, validate edits, manage facts, and query Zara's running Prolog engine."
        )
        description.setObjectName("zaraSectionDescription")
        description.setWordWrap(True)
        layout.addLayout(header)
        layout.addWidget(description)
        layout.addSpacing(6)

        source_bar = QHBoxLayout()
        self.source_combo = QComboBox()
        self.source_combo.setObjectName("zaraPrologSourceNavigator")
        for entry in self.source_repository.list():
            self.source_combo.addItem(entry.label, entry.id)
        self.source_status = QLabel()
        self.source_status.setObjectName("zaraSettingsHint")
        self.save_prolog_button = QPushButton("Validate + save")
        self.save_prolog_button.setObjectName("zaraPrimaryAction")
        source_bar.addWidget(QLabel("Source"))
        source_bar.addWidget(self.source_combo, 1)
        source_bar.addWidget(self.save_prolog_button)
        layout.addLayout(source_bar)
        layout.addWidget(self.source_status)

        find_bar = QHBoxLayout()
        self.prolog_find_input = QLineEdit()
        self.prolog_find_input.setObjectName("zaraPrologFind")
        self.prolog_find_input.setPlaceholderText("Find")
        self.prolog_replace_input = QLineEdit()
        self.prolog_replace_input.setObjectName("zaraPrologReplace")
        self.prolog_replace_input.setPlaceholderText("Replace")
        self.prolog_find_button = QPushButton("Next")
        self.prolog_replace_button = QPushButton("Replace")
        self.prolog_replace_all_button = QPushButton("All")
        self.prolog_find_status = QLabel()
        self.prolog_find_status.setObjectName("zaraSettingsHint")
        for widget in (
            self.prolog_find_input,
            self.prolog_replace_input,
            self.prolog_find_button,
            self.prolog_replace_button,
            self.prolog_replace_all_button,
            self.prolog_find_status,
        ):
            find_bar.addWidget(widget)
        layout.addLayout(find_bar)

        workspace = QSplitter(Qt.Orientation.Vertical)
        splitter = QSplitter(Qt.Orientation.Horizontal)
        source = QWidget()
        source_layout = QVBoxLayout(source)
        source_layout.setContentsMargins(0, 0, 10, 0)
        self.prolog_editor = QPlainTextEdit()
        self.prolog_editor.setObjectName("zaraPrologEditor")
        self.prolog_editor.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        self.prolog_highlighter = PrologHighlighter(
            self.prolog_editor.document(),
            str(self._value("desktop.theme", "outrun")),
        )
        source_layout.addWidget(self.prolog_editor, 1)
        editor_status = QHBoxLayout()
        self.prolog_dirty_status = QLabel("Saved")
        self.prolog_dirty_status.setObjectName("zaraSettingsHint")
        self.prolog_cursor_status = QLabel("Ln 1, Col 1")
        self.prolog_cursor_status.setObjectName("zaraSettingsHint")
        editor_status.addWidget(self.prolog_dirty_status)
        editor_status.addStretch(1)
        editor_status.addWidget(self.prolog_cursor_status)
        source_layout.addLayout(editor_status)

        facts = QWidget()
        facts.setObjectName("zaraKnowledgeStudioRail")
        facts_layout = QVBoxLayout(facts)
        facts_layout.setContentsMargins(10, 0, 0, 0)
        facts_header = QHBoxLayout()
        facts_header.addWidget(QLabel("Managed facts"))
        facts_header.addStretch(1)
        self.add_fact_button = QPushButton("Add")
        self.add_fact_button.setObjectName("zaraPrimaryAction")
        facts_header.addWidget(self.add_fact_button)
        self.fact_list = QListWidget()
        self.fact_list.setObjectName("zaraFactList")
        self.edit_fact_button = QPushButton("Edit")
        self.delete_fact_button = QPushButton("Delete")
        self.delete_fact_button.setObjectName("zaraDangerAction")
        fact_actions = QHBoxLayout()
        fact_actions.addWidget(self.edit_fact_button)
        fact_actions.addWidget(self.delete_fact_button)
        facts_layout.addLayout(facts_header)
        facts_layout.addWidget(self.fact_list, 1)
        facts_layout.addLayout(fact_actions)
        diagnostics_header = QLabel("Diagnostics")
        self.prolog_diagnostics = QListWidget()
        self.prolog_diagnostics.setObjectName("zaraPrologDiagnostics")
        self.prolog_diagnostics.setMaximumHeight(110)
        facts_layout.addWidget(diagnostics_header)
        facts_layout.addWidget(self.prolog_diagnostics)

        splitter.addWidget(source)
        splitter.addWidget(facts)
        splitter.setSizes([650, 240])
        workspace.addWidget(splitter)

        console = QWidget()
        console.setObjectName("zaraPrologConsole")
        console_layout = QVBoxLayout(console)
        console_layout.setContentsMargins(0, 8, 0, 0)
        query_bar = QHBoxLayout()
        self.prolog_query_history = QComboBox()
        self.prolog_query_history.setObjectName("zaraPrologQueryHistory")
        self.prolog_query_history.setMinimumWidth(150)
        self.prolog_query_history.addItem("History")
        self.prolog_query_input = QLineEdit()
        self.prolog_query_input.setObjectName("zaraPrologQueryInput")
        self.prolog_query_input.setPlaceholderText("?- goal")
        self.prolog_query_button = QPushButton("Run")
        self.prolog_query_button.setObjectName("zaraPrimaryAction")
        self.prolog_cancel_button = QPushButton("Cancel")
        self.prolog_cancel_button.setEnabled(False)
        query_bar.addWidget(QLabel("Console"))
        query_bar.addWidget(self.prolog_query_history)
        query_bar.addWidget(self.prolog_query_input, 1)
        query_bar.addWidget(self.prolog_query_button)
        query_bar.addWidget(self.prolog_cancel_button)
        self.prolog_results = QPlainTextEdit()
        self.prolog_results.setObjectName("zaraPrologResults")
        self.prolog_results.setReadOnly(True)
        self.prolog_results.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        self.prolog_query_status = QLabel(
            "Ready" if self.prolog_query is not None else "Runtime query unavailable"
        )
        self.prolog_query_status.setObjectName("zaraSettingsHint")
        self._console.status_changed.connect(self.prolog_query_status.setText)
        console_layout.addLayout(query_bar)
        console_layout.addWidget(self.prolog_results, 1)
        console_layout.addWidget(self.prolog_query_status)
        workspace.addWidget(console)
        workspace.setSizes([390, 210])
        layout.addWidget(workspace, 1)

        self.source_combo.currentIndexChanged.connect(self._load_selected_source)
        self.save_prolog_button.clicked.connect(self.save_prolog_source)
        self.prolog_find_button.clicked.connect(self.find_next_prolog_match)
        self.prolog_replace_button.clicked.connect(self.replace_prolog_match)
        self.prolog_replace_all_button.clicked.connect(self.replace_all_prolog_matches)
        self.prolog_find_input.returnPressed.connect(self.find_next_prolog_match)
        self.prolog_editor.cursorPositionChanged.connect(self._sync_prolog_cursor_status)
        self.prolog_editor.textChanged.connect(self._sync_prolog_dirty_status)
        self.prolog_query_button.clicked.connect(self.run_prolog_query)
        self.prolog_cancel_button.clicked.connect(self.cancel_prolog_query)
        self.prolog_query_input.returnPressed.connect(self.run_prolog_query)
        self.prolog_query_history.activated.connect(self._select_prolog_query_history)
        self.prolog_diagnostics.itemActivated.connect(self._open_prolog_diagnostic)
        self.add_fact_button.clicked.connect(self._open_add_fact)
        self.edit_fact_button.clicked.connect(self._open_edit_fact)
        self.delete_fact_button.clicked.connect(self.delete_selected_fact)
        self.fact_list.currentItemChanged.connect(self._sync_fact_actions)
        self._load_selected_source()
        self._refresh_facts()
        return page

    def _advanced_page(self) -> QWidget:
        page, form = self._page("Advanced", "Storage, runtime bounds, and the canonical config.toml source.")
        self._line_setting(form, "database.path", "Database path", "~/.local/share/zarathushtra/zara.db")
        self._line_setting(form, "prolog.main_file", "Prolog main file", "main.pl")
        self._check_setting(form, "prolog.load_on_startup", "Load Prolog on startup", True)
        self._double_setting(form, "plugins.lifecycle_timeout", "Plugin lifecycle timeout", 5.0, 0.1, 120.0, 0.5)
        self._spin_setting(form, "plugins.event_queue_size", "Plugin event queue", 256, 1, 4096)
        self.config_editor = QPlainTextEdit(self.config.config_file.read_text(encoding="utf-8"))
        self.config_editor.setObjectName("zaraConfigEditor")
        self.config_editor.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        self.config_editor.setMinimumHeight(260)
        form.addRow("config.toml", self.config_editor)
        self.save_config_button = QPushButton("Validate and save file")
        self.save_config_button.clicked.connect(self.save_config_source)
        form.addRow("", self.save_config_button)
        return page

    def _setting_value(self, widget: QWidget) -> Any:
        if isinstance(widget, RootsList):
            return widget.roots()
        if isinstance(widget, ProfilesEditor):
            return widget.profiles()
        if isinstance(widget, QLineEdit):
            return widget.text()
        if isinstance(widget, QPlainTextEdit):
            return widget.toPlainText()
        if isinstance(widget, QComboBox):
            if widget.isEditable():
                index = widget.findText(widget.currentText())
                if index < 0:
                    return widget.currentText().strip()
                return widget.itemData(index)
            return widget.currentData()
        if isinstance(widget, QCheckBox):
            return widget.isChecked()
        if isinstance(widget, (QSpinBox, QDoubleSpinBox)):
            return widget.value()
        raise SettingsValidationError("unsupported settings control")

    def _preview_theme(self, theme_key: str) -> None:
        if hasattr(self, "prolog_highlighter"):
            self.prolog_highlighter.set_theme(theme_key)
        self.theme_preview_requested.emit(theme_key)

    def _sync_theme_buttons(self, theme_key: str) -> None:
        for button in self.theme_buttons:
            button.setChecked(button.theme_key == theme_key)

    def save_settings(self) -> None:
        values = {key: self._setting_value(widget) for key, widget in self.setting_widgets.items()}
        profiles = values.pop("llm.profiles", None)
        try:
            self.document.update(values)
            if profiles is not None:
                self.document.set_llm_profiles(profiles)
        except (OSError, SettingsValidationError) as error:
            self.feedback_label.setText(f"Settings were not saved: {error}")
            return
        try:
            write_remote_budgets(
                self.user_prolog_config,
                request_timeout_ms=self.remote_request_budget_spin.value(),
                turn_wait_ms=self.remote_turn_budget_spin.value(),
            )
        except (OSError, PrologStudioError) as error:
            self.feedback_label.setText(f"Remote budgets were not saved: {error}")
            return
        self.config_editor.setPlainText(self.config.config_file.read_text(encoding="utf-8"))
        self.feedback_label.setText("Settings saved. Restart Zara to apply runtime changes.")

    def save_config_source(self) -> None:
        try:
            self.document.replace_source(self.config_editor.toPlainText())
        except (OSError, SettingsValidationError) as error:
            self.feedback_label.setText(f"config.toml was not saved: {error}")
            return
        theme = str(self.config.get("desktop", "theme", "outrun"))
        self.setting_widgets["desktop.theme"].setCurrentIndex(
            self.setting_widgets["desktop.theme"].findData(theme)  # type: ignore[union-attr]
        )
        self.feedback_label.setText("config.toml saved. Restart Zara to apply runtime changes.")

    def _sync_prolog_cursor_status(self) -> None:
        cursor = self.prolog_editor.textCursor()
        self.prolog_cursor_status.setText(
            f"Ln {cursor.blockNumber() + 1}, Col {cursor.positionInBlock() + 1}"
        )

    def _sync_prolog_dirty_status(self) -> None:
        modified = self.prolog_editor.toPlainText() != self._prolog_saved_text
        self.prolog_dirty_status.setText("Modified" if modified else "Saved")

    def find_next_prolog_match(self) -> None:
        needle = self.prolog_find_input.text()
        if not needle:
            self.prolog_find_status.setText("Enter text to find")
            return
        if not self.prolog_editor.find(needle):
            cursor = self.prolog_editor.textCursor()
            cursor.movePosition(QTextCursor.MoveOperation.Start)
            self.prolog_editor.setTextCursor(cursor)
            if not self.prolog_editor.find(needle):
                self.prolog_find_status.setText("No matches")
                return
        self.prolog_find_status.setText("Match selected")

    def replace_prolog_match(self) -> None:
        needle = self.prolog_find_input.text()
        if not needle:
            self.prolog_find_status.setText("Enter text to find")
            return
        cursor = self.prolog_editor.textCursor()
        if cursor.selectedText() != needle:
            self.find_next_prolog_match()
            cursor = self.prolog_editor.textCursor()
        if cursor.selectedText() != needle:
            return
        cursor.insertText(self.prolog_replace_input.text())
        self.prolog_find_status.setText("1 replacement")

    def replace_all_prolog_matches(self) -> None:
        needle = self.prolog_find_input.text()
        if not needle:
            self.prolog_find_status.setText("Enter text to find")
            return
        text = self.prolog_editor.toPlainText()
        count = min(text.count(needle), 500)
        if not count:
            self.prolog_find_status.setText("No matches")
            return
        self.prolog_editor.setPlainText(
            text.replace(needle, self.prolog_replace_input.text(), 500)
        )
        suffix = " · limit reached" if text.count(needle) > 500 else ""
        self.prolog_find_status.setText(f"{count} replacements{suffix}")

    def run_prolog_query(self) -> None:
        self._console.run(self.prolog_query_input.text())
        # controller.status reflects the settled state even when a resolved
        # future completes synchronously inside run().
        self.prolog_query_status.setText(self._console.status)
        self._sync_query_history()
        self.prolog_query_button.setEnabled(not self._console.busy)
        self.prolog_cancel_button.setEnabled(self._console.busy)

    def cancel_prolog_query(self) -> None:
        self._console.cancel()
        self.prolog_query_button.setEnabled(not self._console.busy)
        self.prolog_cancel_button.setEnabled(self._console.busy)

    def _finish_prolog_query(self, generation: int, outcome: object) -> None:
        render = self._console.finish(generation, outcome)
        if render.status:
            self.prolog_results.setPlainText(render.text)
        self.prolog_query_button.setEnabled(not self._console.busy)
        self.prolog_cancel_button.setEnabled(self._console.busy)

    def _sync_query_history(self) -> None:
        self.prolog_query_history.blockSignals(True)
        self.prolog_query_history.clear()
        self.prolog_query_history.addItem("History")
        for goal in self._console.history:
            self.prolog_query_history.addItem(goal)
        self.prolog_query_history.setCurrentIndex(0)
        self.prolog_query_history.blockSignals(False)

    def _select_prolog_query_history(self, index: int) -> None:
        if index > 0:
            self.prolog_query_input.setText(self.prolog_query_history.itemText(index))

    def _show_prolog_diagnostic(self, message: str) -> None:
        self.prolog_diagnostics.clear()
        item = QListWidgetItem(message)
        location = re.search(r":(\d+)(?::(\d+))?(?::|\s)", message)
        if location is not None:
            item.setData(
                Qt.ItemDataRole.UserRole,
                (int(location.group(1)), int(location.group(2) or 1)),
            )
        self.prolog_diagnostics.addItem(item)

    def _open_prolog_diagnostic(self, item: QListWidgetItem) -> None:
        location = item.data(Qt.ItemDataRole.UserRole)
        if not isinstance(location, tuple) or len(location) != 2:
            return
        line, column = location
        block = self.prolog_editor.document().findBlockByNumber(max(0, line - 1))
        if not block.isValid():
            return
        cursor = QTextCursor(block)
        cursor.movePosition(
            QTextCursor.MoveOperation.Right,
            QTextCursor.MoveMode.MoveAnchor,
            max(0, column - 1),
        )
        self.prolog_editor.setTextCursor(cursor)
        self.prolog_editor.setFocus()

    def _load_selected_source(self) -> None:
        source_id = str(self.source_combo.currentData() or "")
        try:
            source = next(entry for entry in self.source_repository.list() if entry.id == source_id)
            text = self.source_repository.read(source_id)
        except (OSError, StopIteration, PrologStudioError) as error:
            self.prolog_editor.clear()
            self.prolog_editor.setReadOnly(True)
            self.save_prolog_button.setEnabled(False)
            self.source_status.setText(str(error))
            return
        self.prolog_editor.setPlainText(text)
        self._prolog_saved_text = text
        self.prolog_editor.document().setModified(False)
        self._sync_prolog_dirty_status()
        self.prolog_editor.setReadOnly(not source.writable)
        self.save_prolog_button.setEnabled(source.writable)
        self.source_status.setText(str(source.path) + ("" if source.writable else " · read-only"))

    def save_prolog_source(self) -> None:
        source_id = str(self.source_combo.currentData() or "")
        source = next(
            (entry for entry in self.source_repository.list() if entry.id == source_id),
            None,
        )
        if source is None:
            self.feedback_label.setText("Prolog source was not saved: source is not approved")
            return
        before = source.path.read_bytes()
        try:
            self.source_repository.write(source_id, self.prolog_editor.toPlainText())
            if source_id == "user-config" and not self._reload_prolog():
                self._restore_bytes(source.path, before)
                self.feedback_label.setText("Prolog source was restored because config.pl could not be reloaded.")
                self._load_selected_source()
                return
        except (OSError, PrologStudioError) as error:
            self._show_prolog_diagnostic(str(error))
            self.feedback_label.setText(f"Prolog source was not saved: {error}")
            return
        self.prolog_editor.document().setModified(False)
        self._prolog_saved_text = self.prolog_editor.toPlainText()
        self._sync_prolog_dirty_status()
        self.prolog_diagnostics.clear()
        self.prolog_diagnostics.addItem("No syntax errors")
        if source_id == "user-config" and self.prolog_reload is None:
            self.feedback_label.setText("config.pl saved. Restart Zara to load the new Prolog source.")
        else:
            self.feedback_label.setText("Prolog source saved.")
        self._refresh_facts()

    def add_fact(self, kind: str, fields: dict[str, Any]) -> ManagedFact | None:
        before = self.user_prolog_config.read_bytes()
        try:
            fact = self.fact_store.add(kind, fields)
            if not self._reload_prolog():
                self._restore_bytes(self.user_prolog_config, before)
                self.feedback_label.setText("Fact was restored because config.pl could not be reloaded.")
                self._refresh_facts()
                self._load_selected_source_if_user_config()
                return None
        except (OSError, PrologStudioError) as error:
            self.feedback_label.setText(f"Fact was not added: {error}")
            return None
        if self.prolog_reload is None:
            self.feedback_label.setText("Fact added to config.pl. Restart Zara to load it.")
        else:
            self.feedback_label.setText("Fact added to config.pl and reloaded.")
        self._refresh_facts()
        self._load_selected_source_if_user_config()
        return fact

    def _open_add_fact(self) -> None:
        dialog = FactEditorDialog(self)
        if dialog.exec() != QDialog.DialogCode.Accepted:
            return
        try:
            fields = dialog.values()
        except PrologStudioError as error:
            self.feedback_label.setText(f"Fact was not added: {error}")
            return
        self.add_fact(dialog.fact_kind, fields)

    def _selected_fact(self) -> ManagedFact | None:
        item = self.fact_list.currentItem()
        if item is None:
            return None
        fact_id = str(item.data(Qt.ItemDataRole.UserRole))
        return next((fact for fact in self.fact_store.list() if fact.id == fact_id), None)

    def _open_edit_fact(self) -> None:
        fact = self._selected_fact()
        if fact is None:
            self.feedback_label.setText("Select a fact to edit.")
            return
        dialog = FactEditorDialog(self, fact)
        if dialog.exec() != QDialog.DialogCode.Accepted:
            return
        before = self.user_prolog_config.read_bytes()
        try:
            fields = dialog.values()
            self.fact_store.update(fact.id, dialog.fact_kind, fields)
            if not self._reload_prolog():
                self._restore_bytes(self.user_prolog_config, before)
                self.feedback_label.setText("Fact edit was restored because config.pl could not be reloaded.")
            else:
                message = "Fact updated in config.pl and reloaded."
                if self.prolog_reload is None:
                    message = "Fact updated in config.pl. Restart Zara to load it."
                self.feedback_label.setText(message)
        except (OSError, PrologStudioError) as error:
            self.feedback_label.setText(f"Fact was not updated: {error}")
        self._refresh_facts()
        self._load_selected_source_if_user_config()

    def delete_selected_fact(self) -> None:
        fact = self._selected_fact()
        if fact is None:
            self.feedback_label.setText("Select a fact to delete.")
            return
        before = self.user_prolog_config.read_bytes()
        try:
            self.fact_store.delete(fact.id)
            if not self._reload_prolog():
                self._restore_bytes(self.user_prolog_config, before)
                self.feedback_label.setText("Fact deletion was restored because config.pl could not be reloaded.")
            else:
                message = "Fact deleted from config.pl and reloaded."
                if self.prolog_reload is None:
                    message = "Fact deleted from config.pl. Restart Zara to load it."
                self.feedback_label.setText(message)
        except (OSError, PrologStudioError) as error:
            self.feedback_label.setText(f"Fact was not deleted: {error}")
        self._refresh_facts()
        self._load_selected_source_if_user_config()

    def _reload_prolog(self) -> bool:
        if self.prolog_reload is None:
            return True
        try:
            return bool(self.prolog_reload())
        except Exception as error:
            self.feedback_label.setText(f"config.pl could not be reloaded: {error}")
            return False

    @staticmethod
    def _restore_bytes(path: Path, content: bytes) -> None:
        temporary_path: Path | None = None
        try:
            with tempfile.NamedTemporaryFile(
                "wb",
                dir=path.parent,
                prefix=f".{path.name}.",
                suffix=".restore",
                delete=False,
            ) as temporary:
                temporary.write(content)
                temporary.flush()
                os.fsync(temporary.fileno())
                temporary_path = Path(temporary.name)
            if path.exists():
                os.chmod(temporary_path, path.stat().st_mode)
            os.replace(temporary_path, path)
            temporary_path = None
        finally:
            if temporary_path is not None:
                temporary_path.unlink(missing_ok=True)

    def _refresh_facts(self) -> None:
        selected = self._selected_fact()
        selected_id = selected.id if selected is not None else None
        self.fact_list.clear()
        try:
            facts = self.fact_store.list()
        except PrologStudioError as error:
            self.feedback_label.setText(f"Facts could not be read: {error}")
            self._sync_fact_actions()
            return
        for fact in facts:
            item = QListWidgetItem(self._fact_summary(fact))
            item.setData(Qt.ItemDataRole.UserRole, fact.id)
            self.fact_list.addItem(item)
            if fact.id == selected_id:
                self.fact_list.setCurrentItem(item)
        self._sync_fact_actions()

    def _sync_fact_actions(self, *_items: object) -> None:
        has_selection = self.fact_list.currentItem() is not None
        self.edit_fact_button.setEnabled(has_selection)
        self.delete_fact_button.setEnabled(has_selection)

    @staticmethod
    def _fact_summary(fact: ManagedFact) -> str:
        if fact.kind == "app_mapping":
            return f"App · {fact.fields['name']} → {shlex.join(fact.fields['argv'])}"
        if fact.kind == "verb_intent":
            return f"Intent · {fact.fields['phrase']} → {fact.fields['intent']}"
        value = fact.fields.get("name", fact.fields.get("value", fact.fields.get("template", fact.kind)))
        return f"{_FACT_LABELS[fact.kind]} · {value}"

    def _load_selected_source_if_user_config(self) -> None:
        if self.source_combo.currentData() == "user-config":
            self._load_selected_source()

    def show_raised(self) -> None:
        self.show()
        if self.isMinimized():
            self.showNormal()
        self.raise_()
        self.activateWindow()

    def prepare_for_quit(self) -> None:
        self._allow_close = True

    def closeEvent(self, event: QCloseEvent) -> None:  # noqa: N802 - Qt API
        if self._allow_close:
            event.accept()
            return
        self.hide()
        event.ignore()


__all__ = ["FactEditorDialog", "SettingsWindow", "ThemePreviewButton"]
