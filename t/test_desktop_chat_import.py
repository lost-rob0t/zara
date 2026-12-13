"""Desktop chat-history import flow contract (issue #540, epic #532).

The settings entry "Import chat history" is a consent-gated wizard over the
zara-chat-import plugin's tool surface: detect → preview → consent →
exclusions → progress → report, with forget as the recovery affordance. The
UI holds no parsing logic: every stage drives the plugin tools
(chat_import.import preview-first, chat_import.status, chat_import.forget)
and renders their structured payloads.
"""

from __future__ import annotations

import json
import os
import zipfile
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest

from PySide6.QtCore import QObject
from PySide6.QtWidgets import QApplication

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.windows import chat_import as chat_import_module
from zara.desktop.windows.chat_import import (
    IMPORT_STAGES,
    ChatImportDialog,
    ChatImportDriverUnavailable,
    ChatImportFlow,
    InstalledChatImportDriver,
    ImportOutcome,
    memory_preflight,
)


def app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_config(tmp_path, *, memory_enabled=True) -> ZaraConfig:
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir(exist_ok=True)
    body = DEFAULT_CONFIG_TOML
    if not memory_enabled:
        body = body.replace(
            'provider = "builtin"\nenabled = true',
            'provider = "builtin"\nenabled = false',
        )
    config_path.write_text(body, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    return ZaraConfig(str(config_path))


def preview_payload(**overrides) -> dict:
    payload = {
        "status": "preview",
        "provider": "chatgpt",
        "path": "/tmp/export.zip",
        "export_sha": "sha-abc123",
        "conversation_count": 2,
        "date_window": {
            "earliest": "2025-01-01T00:00:00+00:00",
            "latest": "2026-01-01T00:00:00+00:00",
            "undated": 0,
        },
        "model_eras": {"synthetic-model": 2},
        "scopes": {"personal": 2, "social": 0},
        "account_email_masked": "p***@e***",
        "excluded_conversation_ids": [],
        "do_not_remember": ["conv-2"],
        "conversations_truncated": False,
        "conversations": [
            {
                "conversation_id": "conv-1",
                "title": "Wake word tuning",
                "memory_scope": "personal",
                "dated": True,
                "is_do_not_remember": False,
                "excluded": False,
                "msg_counts": {"user": 1},
            },
            {
                "conversation_id": "conv-2",
                "title": "Private planning notes",
                "memory_scope": "personal",
                "dated": True,
                "is_do_not_remember": True,
                "excluded": False,
                "msg_counts": {"user": 2},
            },
        ],
        "consent_hint": (
            "dry-run preview: nothing was stored. Pass dry_run=false AND "
            "consent=true to import for real."
        ),
    }
    payload.update(overrides)
    return payload


def imported_payload(**overrides) -> dict:
    payload = {
        "status": "imported",
        "source": "chatgpt",
        "path": "/tmp/export.zip",
        "export_sha": "sha-abc123",
        "personal": {
            "stored": 1,
            "record_ids": ["f-1"],
            "skipped_excluded": 1,
            "skipped_do_not_remember": 0,
        },
        "social": None,
        "manifest_updated": True,
        "forget_hint": "forget_chat_import(source='chatgpt')",
    }
    payload.update(overrides)
    return payload


def partial_failure_payload(**overrides) -> dict:
    payload = {
        "status": "error",
        "error": (
            "import failed before completion: refusing to store social "
            "conversation 'chan-1': author '333' is not opted in "
            "(1 social records stored)"
        ),
        "source": "chatgpt",
        "path": "/tmp/export.zip",
        "partial_state": {
            "social": {
                "stored": 1,
                "record_ids": ["s-1"],
                "skipped_excluded": 0,
                "skipped_do_not_remember": 0,
            },
            "personal": None,
        },
        "recovery_hint": (
            "If any records were stored, forget_chat_import(source='chatgpt') "
            "removes them; fix the refusal or failure and re-run the import."
        ),
    }
    payload.update(overrides)
    return payload


def status_payload(**overrides) -> dict:
    payload = {
        "status": "ok",
        "sources": [
            {
                "source": "chatgpt",
                "records": 2,
                "kinds": {"imported-chat-gist": 2},
                "conversations": 2,
                "earliest": "2025-01-01T00:00:00+00:00",
                "latest": "2026-01-01T00:00:00+00:00",
                "export_shas": ["sha-abc123"],
            }
        ],
        "imports": [],
        "archives": {},
        "partial_purges": [],
    }
    payload.update(overrides)
    return payload


class ScriptedDriver:
    """Fake chat_import tool surface recording every call."""

    def __init__(
        self,
        *,
        preview: dict | None = None,
        imported: dict | None = None,
        error: dict | None = None,
        partial: dict | None = None,
        status: dict | None = None,
        forget_preview: dict | None = None,
        purged: dict | None = None,
    ) -> None:
        self.calls: list[dict] = []
        self._import_results = [
            result
            for result in (preview, imported, error, partial)
            if result is not None
        ]
        self._status = status
        self._forget_preview = forget_preview or {
            "status": "preview",
            "would_purge": {"source": "chatgpt", "records": 2},
            "consent_hint": "pass consent=true to purge.",
        }
        self._purged = purged or {
            "status": "purged",
            "source": "chatgpt",
            "deleted": 3,
            "by_kind": {"imported-chat-gist": 2},
            "by_collection": {},
            "manifest_updated": True,
        }
        self._import_index = 0

    def _next_import(self) -> dict:
        if not self._import_results:
            return preview_payload()
        index = min(self._import_index, len(self._import_results) - 1)
        self._import_index += 1
        return self._import_results[index]

    def import_export(
        self,
        path_or_uri: str,
        provider: str = "auto",
        dry_run: bool = True,
        consent: bool = False,
        exclude_conversation_ids=None,
    ) -> dict:
        self.calls.append(
            {
                "tool": "chat_import.import",
                "path_or_uri": path_or_uri,
                "provider": provider,
                "dry_run": dry_run,
                "consent": consent,
                "exclude_conversation_ids": exclude_conversation_ids,
            }
        )
        return self._next_import()

    def status(self) -> dict:
        self.calls.append({"tool": "chat_import.status"})
        return self._status if self._status is not None else status_payload()

    def forget(self, source: str, channel_id: str = "", consent: bool = False) -> dict:
        self.calls.append(
            {
                "tool": "chat_import.forget",
                "source": source,
                "channel_id": channel_id,
                "consent": consent,
            }
        )
        if consent:
            return self._purged
        return self._forget_preview


class OutcomeRecorder(QObject):
    def __init__(self, flow: ChatImportFlow) -> None:
        super().__init__(flow)
        self.outcomes: list[ImportOutcome] = []
        self.stages: list[str] = []
        flow.outcome_ready.connect(self.outcomes.append)
        flow.stage_changed.connect(self.stages.append)


def make_flow(driver: ScriptedDriver) -> tuple[ChatImportFlow, OutcomeRecorder]:
    app()
    flow = ChatImportFlow(lambda: driver)
    recorder = OutcomeRecorder(flow)
    return flow, recorder


def last_outcome(recorder: OutcomeRecorder) -> ImportOutcome:
    assert recorder.outcomes, "the flow must emit an outcome"
    return recorder.outcomes[-1]


def make_dialog(
    tmp_path,
    driver: ScriptedDriver,
    *,
    memory_enabled=True,
    executor=None,
) -> ChatImportDialog:
    app()
    config = make_config(tmp_path, memory_enabled=memory_enabled)
    dialog = ChatImportDialog(
        config,
        driver_factory=lambda: driver,
        executor=executor or (lambda fn: fn()),
        file_chooser=lambda parent: driver.chosen_path,
    )
    return dialog


def dialog_text(dialog: ChatImportDialog) -> str:
    from PySide6.QtWidgets import QCheckBox, QLabel, QPlainTextEdit, QTextBrowser

    parts: list[str] = []
    for label in dialog.findChildren(QLabel):
        parts.append(label.text())
    for browser in dialog.findChildren(QTextBrowser):
        parts.append(browser.toPlainText())
    for editor in dialog.findChildren(QPlainTextEdit):
        parts.append(editor.toPlainText())
    for checkbox in dialog.findChildren(QCheckBox):
        parts.append(checkbox.text())
    return "\n".join(parts)


def dispose_dialog(dialog: ChatImportDialog) -> None:
    dialog.prepare_for_close()
    dialog.reject()
    dialog.deleteLater()
    app().processEvents()


# ---------------------------------------------------------------------------
# Stage parity contract


def test_stage_set_is_the_exact_parity_contract():
    assert IMPORT_STAGES == (
        "detect",
        "preview",
        "consent",
        "exclusions",
        "progress",
        "report",
        "forget",
    )


def test_dialog_stage_strip_names_every_stage(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        strip = dialog_stage_labels(dialog)
        assert strip == list(IMPORT_STAGES)
    finally:
        dispose_dialog(dialog)


def dialog_stage_labels(dialog: ChatImportDialog) -> list[str]:
    return [name for name, _marker in dialog.stage_strip_states()]


# ---------------------------------------------------------------------------
# Detect + preview stages


def test_preview_stage_drives_the_plugin_import_tool_preview_first(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    call = driver.calls[0]
    assert call["tool"] == "chat_import.import"
    assert call["dry_run"] is True
    assert call["consent"] is False
    outcome = last_outcome(recorder)
    assert outcome.kind == "preview"
    assert outcome.stage == "preview"
    assert outcome.payload["provider"] == "chatgpt"
    assert flow.stage == "preview"
    assert flow.preview == outcome.payload


def test_detect_stage_is_active_before_the_payload_arrives(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, _recorder = make_flow(driver)
    assert flow.stage == "detect"
    flow.start_preview("/tmp/export.zip")
    assert "detect" in _recorder.stages


def test_detect_error_wrong_file_type_is_actionable(tmp_path):
    driver = ScriptedDriver(
        error={
            "status": "error",
            "error": "no chat-import provider recognizes '/tmp/notes.txt'; "
            "pass provider explicitly to force one",
        }
    )
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/notes.txt")
    outcome = last_outcome(recorder)
    assert outcome.kind == "error"
    assert outcome.stage == "detect"
    assert "does not recognize" not in outcome.detail
    assert "ChatGPT" in outcome.detail
    assert outcome.payload["status"] == "error"


def test_detect_error_corrupt_archive_is_actionable(tmp_path):
    driver = ScriptedDriver(
        error={
            "status": "error",
            "error": "export could not be parsed: File is not a zip file",
        }
    )
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/broken.zip")
    outcome = last_outcome(recorder)
    assert outcome.kind == "error"
    assert "re-export" in outcome.detail.lower()


def test_dialog_renders_masked_email_and_never_the_full_address(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(account_email_masked="p***@e***"))
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        app().processEvents()
        rendered = dialog_text(dialog)
        assert "p***@e***" in rendered
        assert "person@example.com" not in rendered
        assert "2025-01-01" in rendered
        assert "synthetic-model" in rendered
        assert "2 conversations" in rendered
    finally:
        dispose_dialog(dialog)


def test_dialog_renders_preview_rows_for_the_exclusion_picker(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.open_exclusions()
        rows = dialog.exclusion_rows()
        assert [row.conversation_id for row in rows] == ["conv-1", "conv-2"]
        assert "Wake word tuning" in dialog_text(dialog)
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Consent gate


def test_consent_gate_refuses_real_import_without_dual_flags(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.kind == "refused"
    assert outcome.stage == "consent"
    assert "consent" in outcome.detail.lower()
    real_calls = [call for call in driver.calls if call["dry_run"] is False]
    assert real_calls == [], "no real import may launch without dual flags"
    assert flow.stage == "consent"


def test_dual_flags_are_required_and_order_independent(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.confirm_import()
    assert last_outcome(recorder).kind == "refused"
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    assert last_outcome(recorder).kind == "imported"


def test_consent_statement_states_what_where_and_local_only(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions(["conv-2"])
        dialog.open_consent()
        rendered = dialog_text(dialog)
        assert "local" in rendered.lower()
        assert "zero network" in rendered.lower() or "no network" in rendered.lower()
        assert "memory" in rendered.lower()
        assert (
            "nothing was stored" in rendered
            or "dry-run preview" in rendered
        )
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Exclusions


def test_exclusions_pass_through_as_a_proper_list(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, _recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_exclusions(["conv-1", "conv-2"])
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    call = driver.calls[-1]
    assert call["exclude_conversation_ids"] == ["conv-1", "conv-2"]
    assert isinstance(call["exclude_conversation_ids"], list)


def test_flow_refuses_a_bare_string_exclusion(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, _recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    with pytest.raises(ValueError):
        flow.set_exclusions("conv-1")


def test_do_not_remember_rows_are_excluded_by_default(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, _recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    assert flow.excluded_ids == ["conv-2"]


def test_exclusion_picker_defaults_and_persists_user_changes(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.open_exclusions()
        rows = {row.conversation_id: row.checkbox.isChecked() for row in dialog.exclusion_rows()}
        assert rows["conv-2"] is True, "do-not-remember rows start excluded"
        assert rows["conv-1"] is False
        dialog.exclusion_rows()[0].checkbox.setChecked(True)
        dialog.apply_exclusions()
        assert dialog.flow.excluded_ids == ["conv-1", "conv-2"]
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Progress + report


def test_imported_report_renders_counts_exclusions_and_instructions(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.kind == "imported"
    assert outcome.stage == "report"
    lines = report_text(flow)
    assert "1" in lines
    assert "1 conversation excluded by you" in lines
    assert "sha-abc123" in lines
    assert "forget_chat_import(source='chatgpt')" in lines
    assert "fetch_chat_conversation(source='chatgpt'" in lines
    assert flow.stage == "report"


def report_text(flow: ChatImportFlow) -> str:
    return "\n".join(chat_import_module.report_lines(flow))


def test_report_drives_chat_import_status_for_store_truth(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    flow.refresh_status()
    outcome = last_outcome(recorder)
    assert outcome.kind == "status"
    assert outcome.payload["sources"][0]["source"] == "chatgpt"
    assert any(call["tool"] == "chat_import.status" for call in driver.calls)


def test_progress_stage_is_surfaces_before_the_payload(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    original = driver.import_export

    def slow_import(*args, **kwargs):
        assert flow.stage == "progress"
        return original(*args, **kwargs)

    driver.import_export = slow_import
    flow.confirm_import()
    assert "progress" in recorder.stages
    assert last_outcome(recorder).kind == "imported"


def test_dialog_progress_labels_the_plugin_slow_stages(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        rendered = dialog_text(dialog)
        for stage_name in ("parse", "distill", "embed", "index"):
            assert stage_name in rendered.lower()
        assert dialog.cancel_button.isVisible() or dialog.cancel_button.isEnabled()
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Partial failure + forget


def test_partial_failure_renders_distinctly_with_forget_affordance(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), partial=partial_failure_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.kind == "partial_failure"
    assert outcome.stage == "report"
    assert outcome.payload["partial_state"]["social"]["stored"] == 1
    assert outcome.payload["recovery_hint"].startswith("If any records were stored")
    assert flow.forget_source == "chatgpt"


def test_dialog_partial_failure_panel_is_distinct_and_prefills_forget(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), partial=partial_failure_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        app().processEvents()
        rendered = dialog_text(dialog)
        assert "partially stored" in rendered.lower()
        assert "1 social" in rendered.lower() or "social records stored" in rendered.lower()
        assert (
            "forget_chat_import(source='chatgpt') removes them"
            in rendered
        )
        assert dialog.forget_partial_button.isEnabled()
        dialog.forget_partial_clicked()
        assert dialog.flow.stage == "forget"
        assert "pass consent=true to purge" in dialog_text(dialog)
    finally:
        dispose_dialog(dialog)


def test_forget_stage_previews_then_purges_with_consent(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.preview_forget("chatgpt")
    call = driver.calls[-1]
    assert call["tool"] == "chat_import.forget"
    assert call["consent"] is False
    assert last_outcome(recorder).stage == "forget"
    flow.confirm_forget("chatgpt")
    call = driver.calls[-1]
    assert call["consent"] is True
    assert last_outcome(recorder).kind == "purged"


def test_dialog_report_offers_the_forget_stage_after_success(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        dialog.open_forget()
        assert dialog.flow.stage == "forget"
        assert "forget_chat_import(source='chatgpt')" in dialog_text(dialog)
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Cancel


def test_cancel_during_import_stops_further_stages_and_reports_honestly(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    original = driver.import_export

    def cancel_mid_call(*args, **kwargs):
        flow.cancel()
        return original(*args, **kwargs)

    driver.import_export = cancel_mid_call
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.after_cancel is True
    assert outcome.kind == "imported", "the tool's true payload is the source of truth"
    assert "cancel" in outcome.detail.lower()
    flow.confirm_import()
    assert last_outcome(recorder).kind == "refused", "no further stage launches after cancel"


def test_cancel_without_an_inflight_call_is_a_no_op(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow.cancel()
    assert flow.cancel_requested is False
    assert recorder.outcomes == []


# ---------------------------------------------------------------------------
# Plugin unavailability + driver discovery


def test_plugin_unavailable_error_is_actionable(tmp_path):
    def unavailable_factory():
        raise ChatImportDriverUnavailable(
            "the zara-chat-import plugin is not installed or is disabled"
        )

    app()
    flow = ChatImportFlow(unavailable_factory)
    recorder = OutcomeRecorder(flow)
    flow.start_preview("/tmp/export.zip")
    outcome = last_outcome(recorder)
    assert outcome.kind == "error"
    assert outcome.payload.get("error_kind") == "plugin_unavailable"
    assert "install" in outcome.detail.lower()
    assert "zara-chat-import" in outcome.detail


def test_driver_discovery_raises_when_the_plugin_is_absent(tmp_path):
    config = make_config(tmp_path)
    with pytest.raises(ChatImportDriverUnavailable) as raised:
        InstalledChatImportDriver.discover(config, search_paths=[tmp_path / "empty-plugins"])
    assert "zara-chat-import" in str(raised.value)


def test_dialog_surfaces_plugin_unavailability_from_the_default_factory(tmp_path):
    app()
    config = make_config(tmp_path)
    dialog = ChatImportDialog(
        config,
        driver_factory=lambda: (_ for _ in ()).throw(
            ChatImportDriverUnavailable("zara-chat-import is not installed")
        ),
        executor=lambda fn: fn(),
    )
    try:
        dialog.refresh_status()
        app().processEvents()
        rendered = dialog_text(dialog)
        assert "install" in rendered.lower()
        assert "zara-chat-import" in rendered
    finally:
        dispose_dialog(dialog)


def test_real_plugin_round_trip_through_the_desktop_driver(tmp_path):
    plugin_root = os.environ.get("ZARA_PLUGINS_REPO")
    if plugin_root:
        candidates = [Path(plugin_root) / "plugins" / "zara-chat-import"]
    else:
        candidates = []
    plugin_dir = next((path for path in candidates if (path / "lib").is_dir()), None)
    if plugin_dir is None:
        pytest.skip("zara-chat-import plugin source not available locally")

    import shutil
    import sys

    import zara.memory as memory_module

    for path in (str(plugin_dir), str(plugin_dir / "lib")):
        if path not in sys.path:
            sys.path.insert(0, path)
    monkey = pytest.MonkeyPatch()
    monkey.setattr(memory_module, "_CHROMADB_AVAILABLE", False)
    try:
        from zara_chat_import_service.plugin import ZaraChatImportPlugin

        search_dir = tmp_path / "plugin-search"
        search_dir.mkdir()
        entrypoint = next(
            plugin_dir.rglob("*entrypoint*.py")
        )
        shutil.copy(entrypoint, search_dir / entrypoint.name)

        config = make_config(tmp_path)
        driver = InstalledChatImportDriver.discover(config, search_paths=[search_dir])
        assert isinstance(driver.plugin, ZaraChatImportPlugin)

        archive = tmp_path / "export.zip"
        conversation = {
            "title": "Wake word tuning",
            "create_time": 1735689600.0,
            "update_time": 1735689660.0,
            "conversation_id": "00000000-0000-4000-8000-000000000001",
            "is_read_only": False,
            "mapping": {},
        }
        with zipfile.ZipFile(archive, "w") as zipped:
            zipped.writestr("conversations.json", json.dumps([conversation]))
            zipped.writestr("user.json", json.dumps({"email": "person@example.com"}))

        preview = driver.import_export(str(archive))
        assert preview["status"] == "preview"
        assert preview["account_email_masked"] == "p***@e***"
        assert driver.status()["sources"] == []
    finally:
        monkey.undo()


# ---------------------------------------------------------------------------
# Memory preflight


def test_memory_preflight_flags_disabled_memory(tmp_path):
    config = make_config(tmp_path, memory_enabled=False)
    warnings = memory_preflight(config)
    assert any("memory.enabled" in warning for warning in warnings)
    assert any("not persist" in warning.lower() for warning in warnings)


def test_memory_preflight_flags_the_chroma_fallback(tmp_path, monkeypatch):
    config = make_config(tmp_path)
    import zara.desktop.windows.chat_import as module

    monkeypatch.setattr(module, "_CHROMADB_AVAILABLE", False)
    warnings = memory_preflight(config)
    assert any("chromadb" in warning.lower() for warning in warnings)
    assert any("fallback" in warning.lower() for warning in warnings)


def test_memory_preflight_is_quiet_when_memory_is_persistent(tmp_path, monkeypatch):
    import zara.desktop.windows.chat_import as module

    monkeypatch.setattr(module, "_CHROMADB_AVAILABLE", True)
    config = make_config(tmp_path)
    assert memory_preflight(config) == ()


def test_dialog_shows_preflight_warnings(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver, memory_enabled=False)
    try:
        rendered = dialog_text(dialog)
        assert "memory.enabled" in rendered
        assert "not persist" in rendered.lower()
    finally:
        dispose_dialog(dialog)


# ---------------------------------------------------------------------------
# Settings entry wiring


def test_plugins_page_has_the_import_chat_history_entry(tmp_path):
    from zara.desktop.windows import SettingsWindow

    app()
    config = make_config(tmp_path)
    window = SettingsWindow(config, catalog_provider=None)
    try:
        index = next(
            i
            for i in range(window.category_list.count())
            if window.category_list.item(i).text() == "Plugins"
        )
        window.category_list.setCurrentRow(index)
        app().processEvents()
        assert window.import_chat_history_button.text() == "Import chat history…"
        assert window.import_chat_history_button.isEnabled()
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        app().processEvents()


def test_settings_entry_opens_the_import_dialog(tmp_path):
    from zara.desktop.windows import SettingsWindow

    app()
    config = make_config(tmp_path)
    window = SettingsWindow(config, catalog_provider=None)
    opened = []
    window.import_dialog_factory = lambda: opened.append(True) or None
    try:
        window.open_chat_import()
        assert opened == [True]
    finally:
        window.prepare_for_quit()
        window.close()
        window.deleteLater()
        app().processEvents()


# ---------------------------------------------------------------------------
# Dialog async plumbing (thread executor)


def test_dialog_runs_the_real_import_through_the_thread_executor(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    driver.chosen_path = "/tmp/export.zip"
    app()
    dialog = ChatImportDialog(
        make_config(tmp_path),
        driver_factory=lambda: driver,
        file_chooser=lambda parent: driver.chosen_path,
    )
    try:
        dialog.choose_file()
        assert wait_for(lambda: dialog.flow.stage == "preview")
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        deadline = wait_for(lambda: dialog.flow.stage == "report")
        assert deadline, "the threaded import must settle into the report stage"
        assert any(call["dry_run"] is False for call in driver.calls)
    finally:
        dispose_dialog(dialog)


def wait_for(predicate, timeout: float = 5.0) -> bool:
    import time

    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        app().processEvents()
        if predicate():
            return True
        time.sleep(0.01)
    return False


# ---------------------------------------------------------------------------
# Reachable branch coverage: guards, refusals, and driver edges


class StubPlugin:
    """Minimal plugin stand-in exposing controllable tool returns."""

    def __init__(self, returns: dict[str, object]) -> None:
        self._returns = returns
        self.invocations: list[tuple[str, dict]] = []

    class _Tool:
        def __init__(self, name: str, plugin: "StubPlugin") -> None:
            self.name = name
            self._plugin = plugin

        def invoke(self, arguments: dict):
            self._plugin.invocations.append((self.name, arguments))
            return json.dumps(self._plugin._returns[self.name])

    def tools(self):
        return [
            self._Tool("chat_import.import", self),
            self._Tool("chat_import.status", self),
            self._Tool("chat_import.forget", self),
        ]


def make_config_with_body(tmp_path, replacement: tuple[str, str]) -> ZaraConfig:
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir(exist_ok=True)
    body = DEFAULT_CONFIG_TOML.replace(*replacement)
    config_path.write_text(body, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    return ZaraConfig(str(config_path))


def test_memory_preflight_flags_a_non_bool_enabled(tmp_path):
    config = make_config_with_body(
        tmp_path,
        ('provider = "builtin"\nenabled = true', 'provider = "builtin"\nenabled = "yes"'),
    )
    warnings = memory_preflight(config)
    assert any("memory.enabled must be true or false" in warning for warning in warnings)


def test_flow_busy_guards_refuse_concurrent_calls(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow._busy = True
    flow.start_preview("/tmp/export.zip")
    flow.refresh_status()
    flow.preview_forget("chatgpt")
    kinds = [outcome.kind for outcome in recorder.outcomes]
    assert kinds == ["refused", "refused", "refused"]
    assert driver.calls == [], "no tool may launch while the flow is busy"


def test_empty_path_preview_is_refused_without_a_tool_call(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow.start_preview("   ")
    outcome = last_outcome(recorder)
    assert outcome.kind == "refused"
    assert outcome.stage == "detect"
    assert driver.calls == []


def test_confirm_without_a_preview_is_refused(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    flow.confirm_import()
    assert last_outcome(recorder).kind == "refused"
    assert driver.calls == []


def test_forget_without_a_source_is_refused(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    flow.preview_forget("  ")
    assert last_outcome(recorder).kind == "refused"
    assert driver.calls == []


def test_cancel_before_an_erroring_import_joins_both_details(tmp_path):
    driver = ScriptedDriver(
        preview=preview_payload(),
        error={
            "status": "error",
            "error": "no chat-import provider recognizes '/tmp/x'",
        },
    )
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    flow.enter_consent_gate()
    flow.set_consent_confirmed(True)
    flow.set_dry_run_confirmed(True)
    original = driver.import_export

    def cancel_mid_call(*args, **kwargs):
        flow.cancel()
        return original(*args, **kwargs)

    driver.import_export = cancel_mid_call
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.after_cancel is True
    assert "Cancel was requested" in outcome.detail
    assert "supported archive" in outcome.detail


def test_driver_wraps_non_object_tool_payloads_as_errors(tmp_path):
    plugin = StubPlugin({"chat_import.status": [1, 2, 3]})
    driver = InstalledChatImportDriver(plugin)
    payload = driver.status()
    assert payload["status"] == "error"
    assert "non-object payload" in payload["error"]


def test_driver_forget_passes_consent_and_channel_through(tmp_path):
    plugin = StubPlugin(
        {
            "chat_import.import": preview_payload(),
            "chat_import.status": status_payload(),
            "chat_import.forget": {"status": "purged", "deleted": 1},
        }
    )
    driver = InstalledChatImportDriver(plugin)
    payload = driver.forget("chatgpt", channel_id="chan-1", consent=True)
    assert payload["status"] == "purged"
    name, arguments = plugin.invocations[-1]
    assert name == "chat_import.forget"
    assert arguments == {"source": "chatgpt", "channel_id": "chan-1", "consent": True}


def test_dialog_choose_file_without_a_selection_keeps_the_prompt(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    app()
    config = make_config(tmp_path)
    dialog = ChatImportDialog(
        config,
        driver_factory=lambda: driver,
        executor=lambda fn: fn(),
        file_chooser=lambda parent: "",
    )
    try:
        dialog.choose_file()
        assert dialog.path_label.text() == "No file chosen"
        assert driver.calls == []
    finally:
        dispose_dialog(dialog)


def test_purge_flow_previews_then_purges_and_refreshes_status(tmp_path):
    driver = ScriptedDriver(
        preview=preview_payload(),
        imported=imported_payload(),
        purged={
            "status": "purged",
            "source": "chatgpt",
            "deleted": 4,
            "by_kind": {"imported-chat-gist": 2},
            "by_collection": {},
            "manifest_updated": True,
        },
    )
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        dialog.open_forget()
        assert dialog.flow.stage == "forget"
        dialog.purge_consent_checkbox.setChecked(True)
        assert dialog.purge_button.isEnabled()
        dialog.confirm_forget_clicked()
        assert dialog.flow.forget_source == "chatgpt"
        forget_calls = [call for call in driver.calls if call["tool"] == "chat_import.forget"]
        assert forget_calls[-1]["consent"] is True
    finally:
        dispose_dialog(dialog)


def test_store_status_render_covers_empty_and_populated_sources(tmp_path):
    driver = ScriptedDriver(
        preview=preview_payload(),
        imported=imported_payload(),
        status=status_payload(sources=[]),
    )
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        dialog.refresh_status()
        assert "no imported sources" in dialog.store_status_label.text()

        driver._status = status_payload()
        dialog.refresh_status()
        assert "chatgpt: 2 records" in dialog.store_status_label.text()
    finally:
        dispose_dialog(dialog)


def test_dialog_prepare_for_close_stops_launching_work(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    launched = []
    app()
    config = make_config(tmp_path)
    dialog = ChatImportDialog(
        config,
        driver_factory=lambda: driver,
        executor=lambda fn: launched.append(fn),
        file_chooser=lambda parent: "/tmp/export.zip",
    )
    try:
        dialog.prepare_for_close()
        dialog.choose_file()
        assert launched == []
    finally:
        dispose_dialog(dialog)


def test_error_outcomes_render_on_their_stage_pages(tmp_path):
    driver = ScriptedDriver(preview=preview_payload(), imported=imported_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        forget_error = {
            "status": "error",
            "error": "source must be a non-empty provider id",
        }
        driver._forget_preview = forget_error
        dialog.open_forget()
        assert "non-empty provider id" in dialog.forget_label.text()
    finally:
        dispose_dialog(dialog)


def test_dialog_renders_a_refusal_on_the_status_label(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.open_consent()
        dialog.confirm_import_clicked()
        assert "BOTH confirmations" in dialog.status_label.text()
        assert dialog.flow.stage == "consent"
    finally:
        dispose_dialog(dialog)


def test_dialog_renders_a_plain_error_payload_on_the_report_page(tmp_path):
    driver = ScriptedDriver(
        preview=preview_payload(),
        error={
            "status": "error",
            "error": "exclude_conversation_ids must be an iterable of "
            "conversation ids, not a single string",
        },
    )
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.set_exclusions([])
        dialog.open_consent()
        dialog.dry_run_checkbox.setChecked(True)
        dialog.consent_checkbox.setChecked(True)
        dialog.confirm_import_clicked()
        assert "not a single string" in dialog.report_label.text()
    finally:
        dispose_dialog(dialog)


def test_exclusion_rows_rebuild_and_flag_social_and_untitled_rows(tmp_path):
    rows_payload = preview_payload(
        do_not_remember=["conv-2", "chan-1"],
        conversations=[
            preview_payload()["conversations"][0],
            {
                "conversation_id": "conv-2",
                "title": "Private planning notes",
                "memory_scope": "personal",
                "dated": True,
                "is_do_not_remember": True,
                "excluded": False,
                "msg_counts": {},
            },
            {
                "conversation_id": "chan-1",
                "title": "",
                "memory_scope": "social",
                "dated": False,
                "is_do_not_remember": False,
                "excluded": False,
                "msg_counts": {"You": 3},
            },
        ],
    )
    driver = ScriptedDriver(preview=rows_payload)
    driver.chosen_path = "/tmp/export.zip"
    dialog = make_dialog(tmp_path, driver)
    try:
        dialog.choose_file()
        dialog.open_exclusions()
        dialog.open_exclusions()
        rows = dialog.exclusion_rows()
        assert len(rows) == 3
        assert rows[2].checkbox.text() == "chan-1 [chan-1] · social"
        assert rows[2].checkbox.isChecked(), "do-not-remember-listed rows start excluded"
        assert rows[0].checkbox.isChecked() is False
    finally:
        dispose_dialog(dialog)


def test_default_file_chooser_passes_the_selection_through(monkeypatch, tmp_path):
    import zara.desktop.windows.chat_import as module

    monkeypatch.setattr(
        module.QFileDialog,
        "getOpenFileName",
        lambda *args, **kwargs: ("/tmp/chosen.zip", "Chat exports"),
    )
    assert chat_import_module._default_file_chooser(None) == "/tmp/chosen.zip"


def test_discovery_skips_non_hint_and_unloadable_entries(tmp_path, caplog):
    import logging

    search_dir = tmp_path / "plugin-search"
    search_dir.mkdir()
    sentinel = tmp_path / "unrelated-imported.marker"
    (search_dir / "unrelated_plugin.py").write_text(
        "import pathlib\n"
        f"pathlib.Path({str(sentinel)!r}).write_text('imported')\n"
        "from types import SimpleNamespace\n"
        "def create_plugin():\n"
        "    return SimpleNamespace(metadata=SimpleNamespace(name='unrelated-plugin'))\n",
        encoding="utf-8",
    )
    (search_dir / "chat-import-no-factory.py").write_text("x = 1\n", encoding="utf-8")
    (search_dir / "chat-import-broken.py").write_text(
        "raise RuntimeError('broken entry')\n", encoding="utf-8"
    )
    config = make_config(tmp_path)
    with caplog.at_level(logging.WARNING):
        with pytest.raises(ChatImportDriverUnavailable):
            InstalledChatImportDriver.discover(config, search_paths=[search_dir])
    assert not sentinel.exists(), (
        "the hint gate must skip hint-less entries before importing them"
    )
    warnings = [
        record.getMessage()
        for record in caplog.records
        if record.levelno >= logging.WARNING
    ]
    assert any("chat-import-broken.py" in message for message in warnings)


def test_driver_wraps_tool_exceptions_as_structured_errors(tmp_path):
    class ExplodingPlugin(StubPlugin):
        class _Tool(StubPlugin._Tool):
            def invoke(self, arguments: dict):
                self._plugin.invocations.append((self.name, arguments))
                raise ValueError("tool exploded")

    driver = InstalledChatImportDriver(ExplodingPlugin({}))
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    outcome = last_outcome(recorder)
    assert outcome.kind == "error"
    assert "chat import tool failed" in outcome.payload["error"]
    assert "tool exploded" in outcome.payload["error"]


def test_flow_properties_and_busy_confirm_refusal(tmp_path):
    driver = ScriptedDriver(preview=preview_payload())
    flow, recorder = make_flow(driver)
    assert flow.dry_run_confirmed is False
    assert flow.consent_confirmed is False
    assert flow.busy is False
    assert flow.report_payload is None
    flow.set_dry_run_confirmed(True)
    assert flow.dry_run_confirmed is True
    flow._busy = True
    flow.confirm_import()
    outcome = last_outcome(recorder)
    assert outcome.kind == "refused"
    assert "already running" in outcome.detail


def test_dialog_launch_guard_logs_and_swallows_flow_failures(tmp_path, caplog):
    import logging

    driver = ScriptedDriver(preview=preview_payload())
    driver.chosen_path = "/tmp/export.zip"
    app()
    dialog = make_dialog(tmp_path, driver)
    try:
        flow = dialog.flow

        def exploding_preview(path):
            raise RuntimeError("flow exploded")

        flow.start_preview = exploding_preview
        with caplog.at_level(logging.ERROR):
            dialog.choose_file()
        errors = [
            record.getMessage()
            for record in caplog.records
            if record.levelno >= logging.ERROR
        ]
        assert any("chat import flow call failed" in message for message in errors)
    finally:
        dispose_dialog(dialog)


def test_classify_falls_back_to_error_for_statusless_payloads(tmp_path):
    driver = ScriptedDriver()
    driver._import_results = [{"unexpected": "shape"}]
    flow, recorder = make_flow(driver)
    flow.start_preview("/tmp/export.zip")
    outcome = last_outcome(recorder)
    assert outcome.kind == "error"
    assert outcome.stage == "detect"
