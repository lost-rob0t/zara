"""Composer slash-command flow shared by desktop surfaces (#648/#652).

The controller owns the registry-driven menu and the submit-time resolution
state machine. Every resolution, gate classification, and invoke execution
runs through the authenticated runtime Prolog seam (``RunPrologQuery``); the
controller adds no authorization logic of its own beyond refusing to run an
effect-touching invoke without an explicit confirmation.
"""

from __future__ import annotations

from typing import Callable, Optional

from PySide6.QtCore import QObject, Signal

from zara.runtime.commands import RunPrologQuery
from zara.slash_commands import (
    SlashDecision,
    command_from_solution,
    decision_from_solution,
    invoke_gate_from_solutions,
    prolog_string_literal,
)

COMMAND_LIST_QUERY = "slash_commands:slash_command_summary(N, D, K, A)"

_MENU_OPEN_QUERY_LIMIT = 64

_ERROR_USAGE = {
    "missing_goal_text": "Usage: /goal <text> to pin a goal, /goal clear to reset it.",
    "empty_command": "Type a command name after '/'.",
    "not_a_command": "Type a command name after '/'.",
}


class SlashCommandController(QObject):
    """One surface's slash menu plus its submit-time resolution flow."""

    goal_changed = Signal(str)

    def __init__(
        self,
        *,
        composer,
        menu,
        submit_turn: Callable[[str], None],
        submit_composer: Callable[[], None],
        query: Callable[[RunPrologQuery], object],
        conversation_id: Callable[[], str],
        report_error: Callable[[str], None],
        system_notice: Optional[Callable[[str, str], None]] = None,
        parent: Optional[QObject] = None,
    ) -> None:
        super().__init__(parent)
        self._composer = composer
        self.menu = menu
        self._submit_turn = submit_turn
        self._submit_composer = submit_composer
        self._query = query
        self._conversation_id = conversation_id
        self._report_error = report_error
        self._system_notice = system_notice
        self.confirm_invoke: Callable[[str], bool] = self._confirm_invoke_dialog
        self._pending: dict[str, tuple[str, str]] = {}
        self._resolving = False
        self._dismissed_for_text: Optional[str] = None
        self.menu.dismissed_callback = self._on_menu_dismissed
        composer.slash_menu = menu
        composer.textChanged.connect(self._on_composer_changed)
        menu.command_chosen.connect(self._on_command_chosen)

    # -- composer-driven menu ------------------------------------------------

    def _on_menu_dismissed(self) -> None:
        self._dismissed_for_text = self._composer.toPlainText()

    def _on_composer_changed(self) -> None:
        text = self._composer.toPlainText()
        if self._menu_openable(text):
            self._dismissed_for_text = None
            self.menu.open_for(text)
            self.refresh_commands()
        else:
            self.menu.dismiss()

    @staticmethod
    def _menu_openable(text: str) -> bool:
        return (
            text.startswith("/")
            and len(text) > 0
            and "\n" not in text
            and not any(character.isspace() for character in text[1:])
        )

    def _dispatch(
        self,
        role: str,
        context: str,
        command: RunPrologQuery,
        *,
        report: bool = False,
    ) -> None:
        """Register and submit one query, degrading on a dead daemon.

        A bridge that refuses the submit (client not ready) must never take
        down window construction or the composer flow: banner and menu
        refreshes degrade silently, submissions and executions surface the
        failure through the error reporter.
        """

        self._pending[command.request_id] = (role, context)
        try:
            self._query(command)
        except Exception as error:  # noqa: BLE001 - bridges raise freely
            self._pending.pop(command.request_id, None)
            self._fail(role, context, str(error) or "Command failed.")

    def _fail(self, role: str, context: str, message: str) -> None:
        """Surface one failed slash query: error label, plus a one-line
        system row for executed/gated invokes so the failure stays visible
        in the transcript instead of being consumed silently. Callers must
        already have removed the pending entry."""

        if role == "resolve":
            self._resolving = False
        self._report_error(message or "Command failed.")
        if role in {"gate", "invoke"} and self._system_notice is not None:
            subject = context or "prolog query"
            self._system_notice(
                f"Command failed: {subject}",
                message or "the command could not be executed",
            )

    def refresh_commands(self) -> None:
        command = RunPrologQuery(goal=COMMAND_LIST_QUERY, max_solutions=_MENU_OPEN_QUERY_LIMIT)
        self._dispatch("list", "", command)

    def refresh_goal(self) -> None:
        conversation_id = self._conversation_id()
        if not conversation_id:
            return
        command = RunPrologQuery(
            goal=f"goal_store:active_goal({prolog_string_literal(conversation_id)}, T)",
            max_solutions=1,
        )
        self._dispatch("goal_read", "", command)

    def _on_command_chosen(self, command) -> None:
        self._composer.setPlainText(f"/{command.name} ")
        cursor = self._composer.textCursor()
        cursor.movePosition(cursor.MoveOperation.End)
        self._composer.setTextCursor(cursor)
        if not getattr(command, "takes_args", True):
            self.menu.dismiss()
            self._submit_composer()

    # -- submission resolution ----------------------------------------------

    def handle_submission(self, text: str) -> bool:
        """Intercept one leading-slash submission; False sends it as a turn."""

        if not text.startswith("/"):
            return False
        if self._resolving:
            self._report_error(
                "Still resolving the previous command — try again in a moment."
            )
            return True
        self._resolving = True
        command = RunPrologQuery(
            goal=(
                "slash_commands:resolve_slash_decision("
                f"{prolog_string_literal(text)}, Kind, A, B)"
            ),
            max_solutions=1,
        )
        self._dispatch("resolve", text, command, report=True)
        return True

    def handle_receipt(self, receipt: object) -> bool:
        """Consume one pending slash receipt; False is not ours."""

        request_id = getattr(receipt, "request_id", None)
        if request_id not in self._pending:
            return False
        role, context = self._pending.pop(request_id)
        solutions = tuple(getattr(receipt, "solutions", ()) or ())
        if role == "list":
            commands = [
                command for command in (command_from_solution(item) for item in solutions)
                if command is not None
            ]
            self.menu.set_commands(commands)
            text = self._composer.toPlainText()
            if (
                self._menu_openable(text)
                and self._dismissed_for_text != text
            ):
                self.menu.open_for(text)
            return True
        if role == "resolve":
            self._resolving = False
            decision = decision_from_solution(solutions[0] if solutions else None)
            if decision is None:
                decision = SlashDecision(kind="error", text="empty_command", detail="")
            self._apply_decision(decision, context)
            return True
        if role == "gate":
            self._run_gated_invoke(
                context, gated=invoke_gate_from_solutions(solutions)
            )
            return True
        if role == "invoke":
            return True
        if role == "goal_set":
            self.refresh_goal()
            return True
        if role == "goal_read":
            goal_text = ""
            if solutions:
                goal_text = str(solutions[0].get("T", "") or "").strip()
            self.goal_changed.emit(goal_text)
            return True
        return True

    def handle_failure(self, request_id: str, message: str) -> bool:
        if request_id not in self._pending:
            return False
        role, context = self._pending.pop(request_id)
        self._fail(role, context, message or "Command failed.")
        return True

    def pending_count(self) -> int:
        return len(self._pending)

    # -- decision application ------------------------------------------------

    def _apply_decision(self, decision: SlashDecision, original_text: str) -> None:
        if decision.kind == "insert":
            self._composer.setPlainText(decision.text)
            cursor = self._composer.textCursor()
            cursor.movePosition(cursor.MoveOperation.End)
            self._composer.setTextCursor(cursor)
            if decision.detail == "auto":
                self._submit_turn(decision.text)
            return
        if decision.kind == "invoke":
            command = RunPrologQuery(
                goal=(
                    "command_loop:query_touches_effects("
                    f"{prolog_string_literal(decision.text)})"
                ),
                max_solutions=1,
            )
            self._dispatch("gate", decision.text, command, report=True)
            return
        if decision.kind == "builtin":
            self._apply_builtin(decision, original_text)
            return
        if decision.kind == "unknown":
            available = decision.detail or "no commands registered"
            self._report_error(
                f"Unknown command '{decision.text}'. Available commands: {available}."
            )
            return
        reason = decision.text
        if reason == "missing_arguments":
            name = original_text.split(maxsplit=1)[0] if original_text else "/"
            self._report_error(
                f"Command '{name}' is missing its arguments; "
                "the %s slots in its template need text."
            )
            return
        self._report_error(_ERROR_USAGE.get(reason, f"Command error: {reason}."))

    def _apply_builtin(self, decision: SlashDecision, original_text: str) -> None:
        name = decision.text
        argument = decision.detail.strip()
        if name != "goal":
            self._report_error(f"Command '{name}' has no harness handler.")
            return
        conversation_id = self._conversation_id()
        if not conversation_id:
            self._report_error("Open a conversation before running /goal.")
            return
        if argument.lower() == "clear":
            goal_text = ""
            goal_query = f"goal_store:clear_conversation_goal({prolog_string_literal(conversation_id)})"
        elif argument:
            goal_text = argument
            goal_query = (
                f"goal_store:set_conversation_goal("
                f"{prolog_string_literal(conversation_id)}, "
                f"{prolog_string_literal(argument)})"
            )
        else:
            self._report_error(_ERROR_USAGE["missing_goal_text"])
            return
        command = RunPrologQuery(goal=goal_query, max_solutions=1)
        self._dispatch("goal_set", goal_text, command, report=True)

    def _run_gated_invoke(self, goal_text: str, *, gated: bool) -> None:
        if not gated:
            self._execute_invoke(goal_text)
            return
        if not self.confirm_invoke(goal_text):
            self._report_error(
                "That command changes state and was not executed. "
                "Approve the prompt or run the goal through the Prolog console."
            )
            return
        self._execute_invoke(goal_text)

    def _execute_invoke(self, goal_text: str) -> None:
        command = RunPrologQuery(goal=goal_text, max_solutions=1)
        self._dispatch("invoke", "", command, report=True)

    def _confirm_invoke_dialog(self, goal_text: str) -> bool:
        from PySide6.QtWidgets import QMessageBox

        answer = QMessageBox.question(
            None,
            "Run gated command",
            "This slash command would run a state-changing goal:\n\n"
            f"{goal_text}\n\nRun it now?",
            QMessageBox.StandardButton.Yes | QMessageBox.StandardButton.No,
            QMessageBox.StandardButton.No,
        )
        return answer == QMessageBox.StandardButton.Yes


__all__ = ["SlashCommandController"]
