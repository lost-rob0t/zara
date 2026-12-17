"""Prolog-defined slash commands (#648): registry, expansion, gating, errors,
plus the composer menu above the prompt (#652).

Commands are declared in the user's Prolog config and resolved through the
canonical ``slash_commands:`` module. Built-ins such as ``/goal`` register
through the same registry predicate, so there is exactly one command
pipeline for the desktop menu, composer submissions, and future surfaces.
"""

from __future__ import annotations

import concurrent.futures
import os
from pathlib import Path

import pytest
from PySide6.QtCore import QObject, Qt, Signal
from PySide6.QtTest import QTest
from PySide6.QtWidgets import QApplication

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationService, ConversationStore, MessageRole
from zara.desktop.windows.chat import FullChatWindow
from zara.prolog_engine import PrologEngine
from zara.runtime.commands import RunPrologQuery, SubmitTurn
from zara.slash_commands import (
    SlashCommand,
    SlashCommandService,
    prolog_string_literal,
)

REPO_ROOT = Path(__file__).resolve().parent.parent
MAIN_PL = REPO_ROOT / "main.pl"

USER_CONFIG = """
slash_command(review, "Review recent work",
              insert("Please review the changes in %s and report findings.", manual)).
slash_command(standup, "Compose standup notes",
              insert("- done:\\n- next:\\n- blockers:\\n", auto)).
slash_command(reload, "Reload the runtime config",
              invoke("config_loader:reload_user_config")).
slash_command(todo, "Queue a todo item",
              invoke("todo_sink:queue(%s)")).
"""


@pytest.fixture(scope="module")
def isolated_user_config(tmp_path_factory):
    config_home = tmp_path_factory.mktemp("slash-config")
    config_dir = config_home / "zarathushtra"
    config_dir.mkdir(parents=True, exist_ok=True)
    (config_dir / "config.pl").write_text(USER_CONFIG, encoding="utf-8")
    import os

    old = os.environ.get("XDG_CONFIG_HOME")
    os.environ["XDG_CONFIG_HOME"] = str(config_home)
    yield config_home
    if old is None:
        os.environ.pop("XDG_CONFIG_HOME", None)
    else:
        os.environ["XDG_CONFIG_HOME"] = old


@pytest.fixture(scope="module")
def engine(isolated_user_config) -> PrologEngine:
    engine = PrologEngine(MAIN_PL)
    engine.query_once("config_loader:reload_user_config")
    return engine


@pytest.fixture
def service(engine) -> SlashCommandService:
    return SlashCommandService(engine)


def names(service: SlashCommandService) -> dict[str, str]:
    return {command.name: command.description for command in service.commands()}


def test_user_config_command_listed_without_python_changes(service):
    """A command declared only in Prolog config appears in the registry."""

    registered = names(service)
    assert "review" in registered
    assert "Review recent work" == registered["review"]
    assert "standup" in registered
    assert "reload" in registered
    assert "todo" in registered


def test_builtin_goal_registers_through_the_same_registry(service):
    registered = names(service)
    assert "goal" in registered
    assert registered["goal"].strip()


def test_insert_expansion_with_argument_substitution(service):
    decision = service.resolve("/review diff~3")

    assert decision.kind == "insert"
    assert decision.detail == "manual"
    assert "diff~3" in decision.text
    assert "%s" not in decision.text
    assert decision.text.startswith("Please review the changes in diff~3")


def test_insert_auto_send_flag_survives_resolution(service):
    decision = service.resolve("/standup")

    assert decision.kind == "insert"
    assert decision.detail == "auto"
    assert "done:" in decision.text


def test_insert_extra_arguments_are_appended(service):
    decision = service.resolve("/review diff~3 focus on tests")

    assert decision.kind == "insert"
    assert "diff~3" in decision.text
    assert "focus on tests" in decision.text


def test_insert_missing_arguments_is_a_typed_error(service):
    decision = service.resolve("/review")

    assert decision.kind == "error"
    assert "argument" in decision.text.lower()


def test_invoke_resolution_returns_exact_goal(service):
    decision = service.resolve("/reload")

    assert decision.kind == "invoke"
    assert decision.text == "config_loader:reload_user_config"


def test_invoke_argument_becomes_a_quoted_prolog_string(service):
    decision = service.resolve("/todo write the regression test")

    assert decision.kind == "invoke"
    assert decision.text == 'todo_sink:queue("write the regression test")'


def test_unknown_command_is_actionable(service):
    decision = service.resolve("/frobnicate")

    assert decision.kind == "unknown"
    assert "frobnicate" in decision.text
    suggestions = decision.detail
    assert "review" in suggestions
    assert "goal" in suggestions


def test_non_slash_input_is_not_a_command(service):
    decision = service.resolve("hello world")

    assert decision.kind == "error"


def test_gate_classifier_flags_effectful_invoke_goals(service):
    assert service.invoke_requires_approval(
        "commands:launch_process('rm_rf_helper', [])"
    )


def test_gate_classifier_flags_call_wrapped_goals(service):
    """Any call/N sub-term is a dynamic dispatch the KB cannot classify as
    pure, so it must gate."""
    assert service.invoke_requires_approval("catch(call(retractall, foo), _, true)")
    assert service.invoke_requires_approval("call(config_loader:reload_user_config)")


def test_gate_classifier_flags_effecting_tool_names(service):
    """Goals naming an effecting tool (kb/tool_effects tool_effect/3, class
    \\= read) are state-changing regardless of arity."""
    assert service.invoke_requires_approval("add_todo(1)")
    assert service.invoke_requires_approval("user:open(music)")


def test_gate_classifier_passes_pure_invoke_goals(service):
    assert not service.invoke_requires_approval(
        "config_loader:reload_user_config"
    )


def test_gate_classifier_fails_closed_on_engine_errors(service, engine):
    class ExplodingEngine:
        def query_once(self, goal):
            raise RuntimeError("engine unavailable")

    assert SlashCommandService(ExplodingEngine()).invoke_requires_approval(
        "config_loader:reload_user_config"
    )


def test_config_loader_rejects_invalid_slash_actions(engine, isolated_user_config):
    config_dir = isolated_user_config / "zarathushtra"
    bad = config_dir / "config.pl"
    original = bad.read_text(encoding="utf-8")
    bad.write_text(
        original + "\nslash_command(bad, \"Bad\", insert(42)).\n",
        encoding="utf-8",
    )
    try:
        thrown = False
        try:
            engine.query_once("config_loader:reload_user_config")
        except Exception:
            thrown = True
        assert thrown, "invalid slash_command fact must fail the reload"
    finally:
        bad.write_text(original, encoding="utf-8")
        engine.query_once("config_loader:reload_user_config")


def test_prolog_string_literal_escapes_quotes_and_backslashes():
    assert prolog_string_literal('say "hi"') == '"say \\"hi\\""'
    assert prolog_string_literal("back\\slash") == '"back\\\\slash"'
    assert prolog_string_literal("plain") == '"plain"'


# -----------------------------------------------------------------------
# #652: slash-command menu above the composer (Qt fixtures)


def qt_app() -> QApplication:
    instance = QApplication.instance()
    assert instance is None or isinstance(instance, QApplication)
    result = instance or QApplication([])
    result.setQuitOnLastWindowClosed(False)
    return result


def completed(value=None):
    future: concurrent.futures.Future = concurrent.futures.Future()
    future.set_result(value)
    return future


MENU_COMMANDS = [
    SlashCommand("goal", "Set or clear the active goal", "builtin", True),
    SlashCommand("review", "Review recent work", "insert", True),
    SlashCommand("standup", "Compose standup notes", "insert", False),
    SlashCommand("reload", "Reload the runtime config", "invoke", False),
]


class SlashBridge(QObject):
    """Bridge double that answers every RunPrologQuery with a stub resolver."""

    runtime_event = Signal(object)
    command_completed = Signal(object)
    command_failed = Signal(str, str)

    def __init__(self, resolver=None) -> None:
        super().__init__()
        self.commands = []
        self._resolver = resolver or resolve_stub
        self._counter = 0

    def submit(self, command):
        self.commands.append(command)
        self._counter += 1
        if isinstance(command, RunPrologQuery):
            receipt = self._resolver(command)
            receipt = receipt.__class__(
                request_id=command.request_id,
                detail=getattr(receipt, "detail", "stub"),
                solutions=getattr(receipt, "solutions", ()),
            )
            self.command_completed.emit(receipt)
            return completed(receipt)
        from zara.runtime.commands import CommandReceipt

        receipt = CommandReceipt(request_id=command.request_id, detail="stub")
        self.command_completed.emit(receipt)
        return completed(receipt)

    def close(self) -> None:
        pass


def resolve_stub(command: RunPrologQuery):
    """Stub Prolog resolver covering the canonical command surface."""
    from zara.runtime.commands import PrologQueryReceipt

    goal = command.goal

    def receipt(solutions):
        return PrologQueryReceipt(
            request_id=command.request_id,
            detail="stub",
            solutions=tuple(solutions),
        )

    if "slash_command_summary" in goal:
        return receipt([
            {"N": item.name, "D": item.description, "K": item.kind,
             "A": "true" if item.takes_args else "false"}
            for item in MENU_COMMANDS
        ])
    if "resolve_slash_decision" in goal:
        cases = {
            "/review diff~3": ("insert", "Please review the changes in diff~3 and report findings.", "manual"),
            "/standup": ("insert", "- done:\n- next:\n- blockers:\n", "auto"),
            "/reload": ("invoke", "config_loader:reload_user_config", ""),
            "/goal ship the batch": ("builtin", "goal", "ship the batch"),
            "/goal clear": ("builtin", "goal", "clear"),
            "/frobnicate": ("unknown", "frobnicate", "goal, review, standup, reload"),
            "/review": ("error", "missing_arguments", ""),
        }
        start = goal.index('"') + 1
        end = goal.index('"', start)
        text = goal[start:end].replace('\\"', '"')
        for needle, (kind, first, second) in cases.items():
            if text == needle:
                return receipt([{"Kind": kind, "A": first, "B": second}])
        return receipt([])
    if "query_touches_effects" in goal:
        return receipt([]) if "reload_user_config" in goal else receipt([{"X": "1"}])
    if "set_conversation_goal" in goal:
        start = goal.index('"') + 1
        end = goal.index('"', start)
        second = goal.index('"', end + 3) + 1
        text_end = goal.index('"', second)
        GOAL_STATE.clear()
        GOAL_STATE["text"] = goal[second:text_end].replace('\\"', '"')
        return receipt([])
    if "clear_conversation_goal" in goal:
        GOAL_STATE.clear()
        return receipt([])
    if "active_goal" in goal:
        if GOAL_STATE.get("text"):
            return receipt([{"T": GOAL_STATE["text"]}])
        return receipt([])
    return receipt([])


GOAL_STATE: dict = {}


class GateFailingBridge(SlashBridge):
    """A mixed-version daemon whose effect classifier is missing: the gate
    query itself fails instead of answering."""

    def __init__(self, resolver=resolve_stub) -> None:
        super().__init__(resolver)

    def submit(self, command):
        if isinstance(command, RunPrologQuery) and "query_touches_effects" in getattr(command, "goal", ""):
            raise RuntimeError("Prolog query failed")
        return super().submit(command)


def empty_registry_resolver(command: RunPrologQuery):
    """A daemon with zero registered slash commands."""
    from zara.runtime.commands import PrologQueryReceipt

    if "slash_command_summary" in command.goal:
        return PrologQueryReceipt(
            request_id=command.request_id, detail="stub", solutions=()
        )
    return resolve_stub(command)


def make_chat(tmp_path, resolver=resolve_stub, bridge=None):
    qt = qt_app()
    bridge = bridge if bridge is not None else SlashBridge(resolver)
    service = ConversationService(
        ConversationStore(DatabaseManager(tmp_path / "slash-menu.db"))
    )
    window = FullChatWindow(bridge, service)  # type: ignore[arg-type]
    window.show()
    qt.processEvents()
    return qt, bridge, service, window


def dispose_chat(window) -> None:
    window.prepare_for_quit()
    window.close()
    window.deleteLater()
    qt_app().processEvents()


def test_composer_menu_is_registry_driven(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/")
        qt.processEvents()
        menu = window.slash_menu
        assert menu.isVisible()
        listed = {menu.command_name(row) for row in range(menu.row_count())}
        assert {"goal", "review", "standup", "reload"} <= listed
        descriptions = menu.command_description(0)
        assert descriptions
    finally:
        dispose_chat(window)


def test_menu_filters_live_as_the_user_types(tmp_path):
    qt, _bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/")
        qt.processEvents()
        menu = window.slash_menu
        assert menu.row_count() >= 4
        window.composer.setPlainText("/go")
        qt.processEvents()
        assert menu.row_count() == 1
        assert menu.command_name(0) == "goal"
    finally:
        dispose_chat(window)


def test_menu_keyboard_selection_completes_the_command(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/go")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        assert window.composer.toPlainText() == "/goal "
        assert not any(isinstance(command, SubmitTurn) for command in bridge.commands)
    finally:
        dispose_chat(window)


def test_exact_command_name_enter_submits(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/goal")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        submitted = [c for c in bridge.commands if isinstance(c, RunPrologQuery)]
        assert submitted, "the /goal submission resolves through the registry"
        assert any("resolve_slash_decision" in c.goal for c in submitted)
    finally:
        dispose_chat(window)


def test_escape_dismisses_the_menu(tmp_path):
    qt, _bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/")
        qt.processEvents()
        assert window.slash_menu.isVisible()
        QTest.keyClick(window.composer, Qt.Key.Key_Escape)
        qt.processEvents()
        assert not window.slash_menu.isVisible()
    finally:
        dispose_chat(window)


def test_menu_grows_and_shrinks_with_the_filtered_list(tmp_path):
    qt, _bridge, _service, window = make_chat(tmp_path)
    try:
        menu = window.slash_menu
        window.composer.setPlainText("/")
        qt.processEvents()
        full_height = menu.height()
        window.composer.setPlainText("/go")
        qt.processEvents()
        narrow_height = menu.height()
        assert narrow_height <= full_height
        assert menu.command_name(0) == "goal"
    finally:
        dispose_chat(window)


def test_menu_sits_above_the_composer(tmp_path):
    qt, _bridge, _service, window = make_chat(tmp_path)
    try:
        window.show()
        qt.processEvents()
        window.composer.setPlainText("/")
        qt.processEvents()
        menu_bottom = window.slash_menu.mapTo(window, window.slash_menu.rect().bottomLeft()).y()
        composer_top = window.composer.mapTo(window, window.composer.rect().topLeft()).y()
        assert menu_bottom <= composer_top
    finally:
        dispose_chat(window)


def test_insert_manual_composes_into_the_composer_without_sending(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/review diff~3")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        assert "diff~3" in window.composer.toPlainText()
        assert not any(isinstance(command, SubmitTurn) for command in bridge.commands)
    finally:
        dispose_chat(window)


def test_insert_auto_sends_the_expanded_text(tmp_path):
    qt, bridge, service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/standup")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        turns = [c for c in bridge.commands if isinstance(c, SubmitTurn)]
        assert turns
        assert "done:" in turns[-1].text
    finally:
        dispose_chat(window)


def test_unknown_command_shows_an_actionable_error(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/frobnicate")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        assert not any(isinstance(command, SubmitTurn) for command in bridge.commands)
        assert window.command_error_label.isVisible()
        assert "frobnicate" in window.command_error_label.text()
    finally:
        dispose_chat(window)


def test_missing_arguments_error_is_visible(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/review")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        assert not any(isinstance(command, SubmitTurn) for command in bridge.commands)
        assert window.command_error_label.isVisible()
        assert "argument" in window.command_error_label.text().lower()
    finally:
        dispose_chat(window)


def test_pure_invoke_runs_through_the_prolog_seam(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/reload")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        queries = [
            c.goal
            for c in bridge.commands
            if isinstance(c, RunPrologQuery)
        ]
        assert any("reload_user_config" in goal for goal in queries)
    finally:
        dispose_chat(window)


def test_synchronous_submit_failure_does_not_leak_pending(tmp_path):
    """A bridge that raises on submit must leave no pending entry behind:
    the resolve submission pops its registration before surfacing the
    failure, so the controller returns to its pre-submission state."""

    class RejectingBridge(SlashBridge):
        def submit(self, command):
            if isinstance(command, RunPrologQuery) and "resolve_slash_decision" in getattr(command, "goal", ""):
                raise RuntimeError("client handshake is not ready")
            return super().submit(command)

    qt, bridge, _service, window = make_chat(tmp_path, bridge=RejectingBridge())
    try:
        baseline = window.slash_controller.pending_count()
        intercepted = window.slash_controller.handle_submission("/goal ship it")
        qt.processEvents()

        assert intercepted
        assert window.command_error_label.isVisible()
        assert "handshake" in window.command_error_label.text()
        assert window.slash_controller.pending_count() == baseline
        assert not window.slash_controller._resolving
    finally:
        dispose_chat(window)


def test_desktop_gate_failure_stays_gated(tmp_path):
    """A failed gate classification (mixed-version daemon without
    command_loop:query_touches_effects/1) must never degrade to ungated
    execution: the command is refused with a visible error."""
    qt, bridge, _service, window = make_chat(tmp_path, bridge=GateFailingBridge())
    try:
        from zara.slash_commands import SlashDecision

        window.slash_controller._apply_decision(
            SlashDecision("invoke", "config_loader:reload_user_config", ""),
            original_text="/reload",
        )
        qt.processEvents()
        assert window.command_error_label.isVisible()
        assert not any(
            isinstance(command, RunPrologQuery)
            and "reload_user_config" in command.goal
            and "query_touches_effects" not in command.goal
            for command in bridge.commands
        )
    finally:
        dispose_chat(window)


def test_desktop_gate_shares_the_service_fail_closed_semantics():
    """The desktop gate must route through the shared classifier decision
    helper, not hand-roll its own solution counting."""
    support = (Path(__file__).resolve().parents[1] / "zara" / "desktop" / "slash_support.py").read_text(
        encoding="utf-8"
    )
    assert "invoke_gate_from_solutions" in support
    assert "bool(solutions)" not in support


def test_empty_slash_submit_shows_usage_text(tmp_path):
    qt, bridge, _service, window = make_chat(
        tmp_path, resolver=empty_registry_resolver
    )
    try:
        # A daemon with zero registered commands cannot open the menu, so the
        # bare "/" reaches the resolution path and must answer the usage text.
        window.composer.setPlainText("/")
        qt.processEvents()
        assert not window.slash_menu.isVisible()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        assert window.command_error_label.isVisible()
        assert "Type a command name" in window.command_error_label.text()
    finally:
        dispose_chat(window)


def test_second_submit_while_resolving_gets_feedback(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.slash_controller._resolving = True
        intercepted = window.slash_controller.handle_submission("/goal x")
        qt.processEvents()
        assert intercepted
        assert window.command_error_label.isVisible()
        assert "resolving" in window.command_error_label.text().lower()
    finally:
        dispose_chat(window)


def test_failed_invoke_lands_a_system_row(tmp_path):
    qt, bridge, service, window = make_chat(tmp_path, bridge=GateFailingBridge())
    try:
        conversation_id = window.current_conversation_id
        from zara.slash_commands import SlashDecision

        window.slash_controller._apply_decision(
            SlashDecision("invoke", "config_loader:reload_user_config", ""),
            original_text="/reload",
        )
        qt.processEvents()

        system_rows = [
            m
            for m in service.get_state(conversation_id).messages
            if m.role is MessageRole.SYSTEM
        ]
        assert system_rows, "a failed invoke must land a one-line system row"
        joined = " ".join(row.content for row in system_rows)
        assert "reload_user_config" in joined or "invoke" in joined.lower()
    finally:
        dispose_chat(window)


def test_gated_invoke_requires_confirmation_and_refusal_shows_error(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        from zara.slash_commands import SlashDecision

        window.slash_controller.confirm_invoke = lambda info: False
        window.slash_controller._apply_decision(
            SlashDecision("invoke", "commands:launch_process('deploy', [])", ""),
            original_text="/deploy prod",
        )
        qt.processEvents()
        assert window.command_error_label.isVisible()
        assert not any(
            isinstance(command, RunPrologQuery)
            and "launch_process" in command.goal
            and "query_touches_effects" not in command.goal
            for command in bridge.commands
        )
    finally:
        dispose_chat(window)


def test_gated_invoke_confirmed_executes(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        from zara.slash_commands import SlashDecision

        window.slash_controller.confirm_invoke = lambda info: True
        window.slash_controller._apply_decision(
            SlashDecision("invoke", "commands:launch_process('deploy', [])", ""),
            original_text="/deploy prod",
        )
        qt.processEvents()
        assert any(
            isinstance(command, RunPrologQuery)
            and "launch_process" in command.goal
            for command in bridge.commands
        )
    finally:
        dispose_chat(window)


def test_goal_command_sets_and_surfaces_the_goal(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.composer.setPlainText("/goal ship the batch")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        queries = [
            c.goal
            for c in bridge.commands
            if isinstance(c, RunPrologQuery)
        ]
        assert any(
            "set_conversation_goal" in goal and "ship the batch" in goal
            for goal in queries
        )
        assert window.goal_label.isVisible()
        assert "ship the batch" in window.goal_label.text()
    finally:
        dispose_chat(window)


def test_goal_clear_resets_the_banner(tmp_path):
    qt, bridge, _service, window = make_chat(tmp_path)
    try:
        window.goal_label.setText("Active goal: old")
        window.goal_label.setVisible(True)
        window.composer.setPlainText("/goal clear")
        qt.processEvents()
        QTest.keyClick(window.composer, Qt.Key.Key_Return)
        qt.processEvents()
        queries = [
            c.goal
            for c in bridge.commands
            if isinstance(c, RunPrologQuery)
        ]
        assert any("clear_conversation_goal" in goal for goal in queries)
        assert not window.goal_label.isVisible()
    finally:
        dispose_chat(window)

