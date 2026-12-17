"""Skills settings page and per-chat skill selection (spp5).

The Skills page hosts the skills config toggles, search-path editors, and a
read-only discovered-skills list; chats pin their own skill selection so a
turn only loads the skills picked for that conversation (empty/absent
selection inherits the default discovery).
"""

from __future__ import annotations

import asyncio
import json
import os
from pathlib import Path
from typing import Optional

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

import pytest
from PySide6.QtCore import QObject, Signal
from PySide6.QtWidgets import QApplication, QCheckBox, QListWidget

from zara.agent.skills import SkillRegistry
from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.database import DatabaseManager
from zara.desktop.windows import SettingsWindow
from zara.desktop.windows.chat import FullChatWindow
from zara.runtime.backend import LangGraphRuntimeBackend, RuntimeBackend
from zara.runtime.commands import (
    ConversationSkillsReceipt,
    RequestSkillCatalog,
    SetConversationSkills,
    SkillCatalogReceipt,
)

SKILLS_TOML = """

[skills]
enabled = true
search_paths = []
prolog_enabled = true
prolog_search_paths = []
"""


def qt_app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    return instance or QApplication([])


def make_settings_window(tmp_path: Path, *, skill_lister=None):
    qt_app()
    config_path = tmp_path / "xdg" / "config.toml"
    config_path.parent.mkdir(parents=True, exist_ok=True)
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    config_path.with_name("config.pl").write_text("% user config\n", encoding="utf-8")
    root = tmp_path / "repo"
    root.mkdir(parents=True, exist_ok=True)
    window = SettingsWindow(
        ZaraConfig(str(config_path)),
        repo_root=root,
        skill_lister=skill_lister,
    )
    return window, config_path


def close_window(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def skills_row(window: SettingsWindow) -> int:
    for index in range(window.category_list.count()):
        if window.category_list.item(index).text() == "Skills":
            return index
    raise AssertionError("Skills category is missing")


# ---------------------------------------------------------------------------
# Settings page


def test_skills_category_hosts_config_and_discovery(tmp_path):
    window, _ = make_settings_window(
        tmp_path,
        skill_lister=lambda config: (
            type("E", (), {"name": "nix-rebuild", "description": "Rebuild the host"})(),
        ),
    )
    try:
        window.category_list.setCurrentRow(skills_row(window))
        assert window.stack.currentWidget() is window.stack.widget(skills_row(window))
        assert isinstance(window.setting_widgets["skills.enabled"], QCheckBox)
        assert isinstance(window.setting_widgets["skills.prolog_enabled"], QCheckBox)
        assert "skills.search_paths" in window.setting_widgets
        assert "skills.prolog_search_paths" in window.setting_widgets
        discovered = window.findChild(QListWidget, "zaraDiscoveredSkills")
        assert isinstance(discovered, QListWidget)
        assert "nix-rebuild" in discovered.item(0).text()
        assert "Rebuild the host" in discovered.item(0).text()
    finally:
        close_window(window)


def test_skills_page_save_persists_toggles_and_paths(tmp_path):
    window, config_path = make_settings_window(tmp_path)
    try:
        enabled = window.setting_widgets["skills.enabled"]
        enabled.setChecked(False)
        prolog = window.setting_widgets["skills.prolog_enabled"]
        prolog.setChecked(False)
        paths = window.setting_widgets["skills.search_paths"]
        paths.add_root("/home/operator/skills")
        prolog_paths = window.setting_widgets["skills.prolog_search_paths"]
        prolog_paths.add_root("/home/operator/prolog-skills")
        window.save_settings()
        text = config_path.read_text(encoding="utf-8")
        assert "search_paths = [\"/home/operator/skills\"]" in text
        assert 'prolog_search_paths = ["/home/operator/prolog-skills"]' in text
        reloaded = ZaraConfig(str(config_path))
        assert reloaded.get_section("skills")["enabled"] is False
        assert reloaded.get_section("skills")["prolog_enabled"] is False
    finally:
        close_window(window)


def test_discovery_failure_is_reported_not_fatal(tmp_path):
    def broken_lister(_config):
        raise RuntimeError("skill roots unreadable")

    window, _ = make_settings_window(tmp_path, skill_lister=broken_lister)
    try:
        window.category_list.setCurrentRow(skills_row(window))
        assert "skill roots unreadable" in window.skills_status.text()
        discovered = window.findChild(QListWidget, "zaraDiscoveredSkills")
        assert discovered.count() == 0
    finally:
        close_window(window)


def test_disabled_skills_toggle_reports_inheritance(tmp_path):
    window, _ = make_settings_window(
        tmp_path,
        skill_lister=lambda config: (
            type("E", (), {"name": "x", "description": "y"})(),
        ),
    )
    try:
        window.setting_widgets["skills.enabled"].setChecked(False)
        window.refresh_skills_page()
        assert "disabled" in window.skills_status.text().lower()
        discovered = window.findChild(QListWidget, "zaraDiscoveredSkills")
        assert discovered.count() == 0
    finally:
        close_window(window)


# ---------------------------------------------------------------------------
# Per-chat skill selection seam


def write_skill_root(root: Path) -> None:
    (root / "alpha").mkdir(parents=True)
    (root / "alpha" / "SKILL.md").write_text(
        "---\nname: alpha\ndescription: Alpha skill about compilers\nmetadata:\n  zara-schema: '1'\n---\n"
        "Alpha body mentioning compilers.\n",
        encoding="utf-8",
    )
    (root / "beta").mkdir(parents=True)
    (root / "beta" / "SKILL.md").write_text(
        "---\nname: beta\ndescription: Beta skill about shells\nmetadata:\n  zara-schema: '1'\n---\n"
        "Beta body mentioning shells.\n",
        encoding="utf-8",
    )


def test_registry_select_respects_allowed_names(tmp_path):
    root = tmp_path / "skills"
    write_skill_root(root)
    registry = SkillRegistry([root])
    registry.discover()

    text = "compilers and shells"
    default = registry.select(text)
    assert {skill.name for skill in default.skills} == {"alpha", "beta"}

    only_alpha = registry.select(text, allowed=frozenset({"alpha"}))
    assert {skill.name for skill in only_alpha.skills} == {"alpha"}

    nothing = registry.select(text, allowed=frozenset())
    assert nothing.skills == ()
    assert registry.render(nothing) is None


def test_registry_select_always_on_still_respects_allowed(tmp_path):
    root = tmp_path / "skills"
    (root / "core").mkdir(parents=True)
    (root / "core" / "SKILL.md").write_text(
        "---\nname: core\ndescription: Always on\nmetadata:\n  zara-schema: '1'\n  zara-always-on: 'true'\n---\nCore body.\n",
        encoding="utf-8",
    )
    registry = SkillRegistry([root])
    registry.discover()
    assert {s.name for s in registry.select("anything").skills} == {"core"}
    assert registry.select("anything", allowed=frozenset({"other"})).skills == ()


class StubRegistry:
    def __init__(self):
        self.calls: list[dict] = []

    def browser_entries(self):
        return (
            type("E", (), {"name": "alpha"})(),
            type("E", (), {"name": "beta"})(),
        )

    def select(self, text, *, max_tokens=6000, render_counter=None, allowed=None):
        self.calls.append({"text": text, "allowed": allowed})
        return None

    def render(self, _selection):
        return None


def make_manager(tmp_path):
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)
    manager._conversation_skills = {}
    manager.skill_registry = StubRegistry()
    return manager


def test_set_conversation_skills_validates_and_scopes(tmp_path):
    manager = make_manager(tmp_path)

    class Entry:
        def __init__(self, name):
            self.name = name

    manager.skill_registry.browser_entries = lambda: (Entry("alpha"), Entry("beta"))

    manager.set_conversation_skills("chat-a", ["alpha", "beta"])
    assert manager.conversation_skills("chat-a") == frozenset({"alpha", "beta"})
    assert manager.conversation_skills("chat-b") is None

    manager.set_conversation_skills("chat-a", None)
    assert manager.conversation_skills("chat-a") is None

    with pytest.raises(ValueError):
        manager.set_conversation_skills("chat-a", ["alpha", "unknown-skill"])
    with pytest.raises(ValueError):
        manager.set_conversation_skills("chat-a", [""])
    with pytest.raises(ValueError):
        manager.set_conversation_skills("chat-a", ["alpha", "alpha"])
    assert manager.conversation_skills("chat-a") is None


def test_turn_skill_context_uses_conversation_selection(tmp_path):
    manager = make_manager(tmp_path)
    manager.set_conversation_skills("chat-a", frozenset({"alpha"}))
    manager._skill_selection_for_turn("chat-a", "fix the compiler bug")
    manager._skill_selection_for_turn("chat-b", "fix the compiler bug")
    allowed_values = [call["allowed"] for call in manager.skill_registry.calls]
    assert allowed_values == [frozenset({"alpha"}), None]


def test_set_conversation_skills_requires_registry(tmp_path):
    manager = make_manager(tmp_path)
    manager.skill_registry = None
    with pytest.raises(ValueError):
        manager.set_conversation_skills("chat-a", ["alpha"])


# ---------------------------------------------------------------------------
# Runtime command path


class StubSkillsBackend(RuntimeBackend):
    def __init__(self, error: Optional[Exception] = None):
        self.error = error
        self.selections: list[tuple[str, Optional[tuple[str, ...]]]] = []

    def set_conversation_skills(self, conversation_id, skills):
        if self.error is not None:
            raise self.error
        self.selections.append((conversation_id, skills))
        return skills

    def conversation_skills(self, conversation_id):
        return ("alpha",)

    def skill_catalog(self):
        from zara.runtime.commands import SkillCatalogEntry

        return (SkillCatalogEntry(name="alpha", description="Alpha skill"),)


def test_set_conversation_skills_command_validates():
    command = SetConversationSkills(conversation_id="c1", skills=("alpha", "beta"))
    assert command.skills == ("alpha", "beta")
    assert SetConversationSkills(conversation_id="c1", skills=None).skills is None
    assert SetConversationSkills(conversation_id="c1", skills=()).skills == ()
    with pytest.raises(ValueError):
        SetConversationSkills(conversation_id="", skills=None)
    with pytest.raises(ValueError):
        SetConversationSkills(conversation_id="c1", skills=("alpha", ""))
    with pytest.raises(ValueError):
        SetConversationSkills(conversation_id="c1", skills=("alpha", "alpha"))


def build_host(backend):
    from zara.runtime.host import RuntimeHost, RuntimeHostState

    host = RuntimeHost(lambda: backend, publisher=lambda _event: None)
    host.start().result(timeout=5)
    return host


def stop_host(host):
    from zara.runtime.host import RuntimeHostState

    if host.state not in {RuntimeHostState.NEW, RuntimeHostState.STOPPED, RuntimeHostState.FAILED}:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def test_host_applies_and_reports_conversation_skills():
    backend = StubSkillsBackend()
    host = build_host(backend)
    try:
        receipt = host.submit(
            SetConversationSkills(conversation_id="chat-a", skills=("alpha",))
        ).result(timeout=5)
        assert isinstance(receipt, ConversationSkillsReceipt)
        assert receipt.applied is True
        assert receipt.skills == ("alpha",)
        assert backend.selections == [("chat-a", ("alpha",))]
        catalog = host.submit(RequestSkillCatalog()).result(timeout=5)
        assert isinstance(catalog, SkillCatalogReceipt)
        assert catalog.skills[0].name == "alpha"
    finally:
        stop_host(host)


def test_host_skill_failure_receipt_is_actionable():
    host = build_host(StubSkillsBackend(error=ValueError("unknown skill: nope")))
    try:
        receipt = host.submit(
            SetConversationSkills(conversation_id="chat-a", skills=("nope",))
        ).result(timeout=5)
        assert receipt.applied is False
        assert "unknown skill" in receipt.error
    finally:
        stop_host(host)


def test_host_skills_unsupported_backend_receipt():
    host = build_host(RuntimeBackend())
    try:
        receipt = host.submit(
            SetConversationSkills(conversation_id="chat-a", skills=None)
        ).result(timeout=5)
        assert receipt.applied is False
        assert "not available" in receipt.error
        catalog = host.submit(RequestSkillCatalog()).result(timeout=5)
        assert catalog.skills == ()
    finally:
        stop_host(host)


def test_langgraph_backend_skills_delegate_to_manager(tmp_path):
    class StubManager:
        def __init__(self):
            self.calls: list[tuple] = []
            self._skills: dict[str, Optional[frozenset]] = {}

        def set_conversation_skills(self, conversation_id, skills):
            self.calls.append((conversation_id, skills))
            self._skills[conversation_id] = None if skills is None else frozenset(skills)

        def conversation_skills(self, conversation_id):
            return self._skills.get(conversation_id)

        def skill_browser_entries(self):
            class E:
                name = "beta"
                description = "Beta skill"
            return (E(),)

    manager = StubManager()
    backend = LangGraphRuntimeBackend(lambda: manager)
    asyncio.run(backend.start())
    backend.set_conversation_skills("chat-a", ("beta",))
    assert manager.calls == [("chat-a", ("beta",))]
    assert backend.conversation_skills("chat-a") == ("beta",)
    entries = backend.skill_catalog()
    assert entries[0].name == "beta"
    assert entries[0].description == "Beta skill"


# ---------------------------------------------------------------------------
# Conversation persistence


def test_conversation_record_persists_skill_selection(tmp_path):
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "skills.db")))
    state = service.create_conversation()
    conversation_id = state.conversation.id

    service.set_conversation_skills(conversation_id, ["alpha", "beta"])
    loaded = service.get_state(conversation_id)
    assert loaded.conversation.skills == ["alpha", "beta"]

    service.set_conversation_skills(conversation_id, None)
    loaded = service.get_state(conversation_id)
    assert loaded.conversation.skills is None


def test_store_repairs_missing_skills_column(tmp_path):
    import sqlite3

    db_path = tmp_path / "legacy.db"
    conn = sqlite3.connect(db_path)
    conn.execute(
        "CREATE TABLE desktop_conversations ("
        "id TEXT PRIMARY KEY, title TEXT NOT NULL, created_at TEXT NOT NULL,"
        "updated_at TEXT NOT NULL, provider TEXT NOT NULL DEFAULT '',"
        "model TEXT NOT NULL DEFAULT '', provider_endpoint TEXT NOT NULL DEFAULT '',"
        "provider_key_source TEXT NOT NULL DEFAULT '', principal_id TEXT NOT NULL DEFAULT 'local')"
    )
    conn.execute(
        "INSERT INTO desktop_conversations (id, title, created_at, updated_at)"
        " VALUES ('legacy', 'Legacy', '2026-01-01', '2026-01-01')"
    )
    conn.commit()
    conn.close()

    from zara.desktop.conversation.store import PORTABLE_LOCAL_PRINCIPAL_ID

    conn = sqlite3.connect(db_path)
    conn.execute(
        "UPDATE desktop_conversations SET principal_id = ?", (PORTABLE_LOCAL_PRINCIPAL_ID,)
    )
    conn.commit()
    conn.close()

    store = ConversationStore(DatabaseManager(db_path))
    record = store.get_conversation("legacy")
    assert record is not None
    assert record.skills is None
    record.skills = ["alpha"]
    store.save_conversation(record)
    assert store.get_conversation("legacy").skills == ["alpha"]


# ---------------------------------------------------------------------------
# Chat window per-chat skill selection


class RecordingBridge(QObject):
    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self):
        super().__init__()
        self.commands: list[object] = []

    def submit(self, command):
        self.commands.append(command)


def make_chat_window(tmp_path):
    qt_app()
    bridge = RecordingBridge()
    service = ConversationService(ConversationStore(DatabaseManager(tmp_path / "chat.db")))
    window = FullChatWindow(bridge, service)
    window.show()
    qt_app().processEvents()
    return bridge, window


def close_chat(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def skills_catalog_receipt(command, entries=(("alpha", "Alpha skill"), ("beta", "Beta skill"))):
    from zara.runtime.commands import SkillCatalogEntry

    return SkillCatalogReceipt(
        request_id=command.request_id,
        detail="skill catalog",
        skills=tuple(SkillCatalogEntry(name=name, description=description)
                     for name, description in entries),
    )


def test_skills_button_requests_catalog_and_builds_menu(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        catalog_requests = [
            c for c in bridge.commands if isinstance(c, RequestSkillCatalog)
        ]
        assert len(catalog_requests) == 1
        window.handle_command_completed(skills_catalog_receipt(catalog_requests[0]))
        menu = window.build_skills_menu()
        texts = [action.text() for action in menu.actions() if action.text()]
        assert any("alpha" in text for text in texts)
        assert any("beta" in text for text in texts)
        inherit = next(action for action in menu.actions() if action.text().startswith("Inherit"))
        assert inherit.isChecked()
    finally:
        close_chat(window)


def test_skill_pick_pins_current_conversation_only(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        request = next(c for c in bridge.commands if isinstance(c, RequestSkillCatalog))
        window.handle_command_completed(skills_catalog_receipt(request))

        menu = window.build_skills_menu()
        alpha = next(a for a in menu.actions() if a.text().startswith("alpha"))
        alpha.trigger()
        commands = [
            c for c in bridge.commands if isinstance(c, SetConversationSkills)
        ]
        assert len(commands) == 1
        assert commands[0].conversation_id == window.current_conversation_id
        assert commands[0].skills == ("alpha",)

        window.handle_command_completed(
            ConversationSkillsReceipt(
                request_id=commands[0].request_id,
                detail="skills applied",
                conversation_id=commands[0].conversation_id,
                skills=("alpha",),
                applied=True,
            )
        )
        assert window.current_conversation_skills == frozenset({"alpha"})
        menu = window.build_skills_menu()
        alpha = next(a for a in menu.actions() if a.text().startswith("alpha"))
        assert alpha.isChecked()
    finally:
        close_chat(window)


def test_inherit_action_clears_the_selection(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        request = next(c for c in bridge.commands if isinstance(c, RequestSkillCatalog))
        window.handle_command_completed(skills_catalog_receipt(request))
        window.apply_local_skill_selection(("alpha",))

        menu = window.build_skills_menu()
        inherit = next(a for a in menu.actions() if a.text().startswith("Inherit"))
        inherit.trigger()
        command = [
            c for c in bridge.commands if isinstance(c, SetConversationSkills)
        ][-1]
        assert command.skills is None
    finally:
        close_chat(window)


def test_skill_failure_receipt_shows_error(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        request = next(c for c in bridge.commands if isinstance(c, RequestSkillCatalog))
        window.handle_command_completed(skills_catalog_receipt(request))
        window.apply_local_skill_selection(("alpha",))
        command = next(
            c for c in bridge.commands if isinstance(c, SetConversationSkills)
        )
        window.handle_command_completed(
            ConversationSkillsReceipt(
                request_id=command.request_id,
                detail="rejected",
                conversation_id=command.conversation_id,
                skills=("alpha",),
                applied=False,
                error="unknown skill: alpha",
            )
        )
        assert "unknown skill" in window.command_error_label.text()
        assert window.current_conversation_skills is None
    finally:
        close_chat(window)


def test_load_conversation_restores_pinned_skills(tmp_path):
    bridge, window = make_chat_window(tmp_path)
    try:
        conversation_id = window.current_conversation_id
        window.conversations.set_conversation_skills(conversation_id, ["beta"])
        window.load_conversation(conversation_id)
        assert window.current_conversation_skills == frozenset({"beta"})
    finally:
        close_chat(window)
