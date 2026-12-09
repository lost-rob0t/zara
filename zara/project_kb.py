"""Project ledger facade (Avesta phase 1, RAGE #1549).

The only Python boundary to the Prolog project ledger. Verbs validate
input, run module-qualified goals through PrologEngine, and append the
Prolog-rendered term lines to ``<project>/ledger.pl`` so ledger state
survives engine restarts. All ledger logic lives in Prolog
(kb/project_kb.pl + modules/project_kb.pl); this module owns validation
at the boundary and file persistence only.

Scope note: the ledger scope defaults to the project directory basename
because ledger files carry the scope inside the project. Two projects
with the same basename loaded into one engine share a scope; pass an
explicit ``scope`` for that case.
"""

from __future__ import annotations

import logging
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Optional

from .prolog_engine import PrologEngine, _prolog_atom

logger = logging.getLogger(__name__)

_ID_PATTERN = re.compile(r"^[a-z][a-z0-9_]{0,63}$")
_KINDS = ("bug", "feature")
_LEDGER_FILE = "ledger.pl"
_QUERY_LIMIT = 256


class ProjectKBError(RuntimeError):
    """A verb was rejected at the boundary or by the ledger itself."""


class LedgerRows(list):
    """Ledger query result that reports when the row cap hid records.

    List queries cap at ``_QUERY_LIMIT`` rows; ``truncated`` is True when
    the ledger held at least one more matching row, so callers never
    mistake a capped page for the whole ledger.
    """

    def __init__(self, rows: "list[Any]" = (), *, truncated: bool = False) -> None:
        super().__init__(rows)
        self.truncated = truncated


def _query_rows(engine: PrologEngine, goal: str) -> LedgerRows:
    rows = engine.query_all(goal, max_solutions=_QUERY_LIMIT + 1)
    truncated = len(rows) > _QUERY_LIMIT
    if truncated:
        logger.warning(
            "project ledger query truncated at %d rows: %s",
            _QUERY_LIMIT,
            goal,
        )
        rows = rows[:_QUERY_LIMIT]
    return LedgerRows(rows, truncated=truncated)


@dataclass(frozen=True)
class LoadRow:
    file: str
    status: str


@dataclass(frozen=True)
class LedgerTask:
    id: str
    kind: str
    state: str
    text: str
    born: str
    weight: Optional[int] = None
    worktree: Optional[str] = None
    agent_id: Optional[str] = None


@dataclass(frozen=True)
class LedgerIdea:
    id: str
    text: str
    at: str


@dataclass(frozen=True)
class LedgerIssue:
    id: str
    task_id: str
    text: str
    at: str


@dataclass(frozen=True)
class LedgerBranch:
    id: str
    issue_ids: list[str]
    at: str


@dataclass(frozen=True)
class LedgerFact:
    id: str
    topic: str
    subject: str
    pred: str
    args: list[str]
    author: str
    at: str
    status: str


@dataclass(frozen=True)
class LedgerConflict:
    subject: str
    fact_a: str
    fact_b: str
    at: str


def _valid_id(value: str) -> bool:
    return isinstance(value, str) and _ID_PATTERN.fullmatch(value) is not None


def _sized(value: Any, maximum: int) -> bool:
    return (
        isinstance(value, str)
        and 0 < len(value) <= maximum
    )


def _valid_text(value: Any) -> bool:
    return _sized(value, 512)


def _quote(value: str) -> str:
    return _prolog_atom(value)


def _quote_list(values: list[str]) -> str:
    return "[" + ", ".join(_quote(item) for item in values) + "]"


def _decode(value: Any) -> Any:
    if isinstance(value, bytes):
        return value.decode("utf-8")
    return value


class ProjectKB:
    def __init__(
        self,
        engine: PrologEngine,
        project_dir: Path | str,
        scope: Optional[str] = None,
    ) -> None:
        self._engine = engine
        self._dir = Path(project_dir)
        self._scope = scope if scope is not None else self._dir.name
        self.generation = 0
        self.load()

    @property
    def project_dir(self) -> Path:
        return self._dir

    def load(self) -> list[LoadRow]:
        row = self._engine.query_once(
            f"project_kb:project_kb_load({_quote(str(self._dir))}, Report)"
        )
        if row is None:
            raise ProjectKBError("project_kb_load returned no solution")
        rows = [
            LoadRow(file=str(_decode(item["File"])),
                    status=str(_decode(item["Status"])))
            for item in row["Report"]
        ]
        for item in rows:
            if item.status != "ok":
                logger.warning(
                    "[ProjectKB] ledger file %s failed to load (status=%s); "
                    "its records are absent from the active KB",
                    item.file,
                    item.status,
                )
        self.generation += 1
        return rows

    # ------------------------------------------------------------------
    # Verb plumbing
    # ------------------------------------------------------------------

    def _verb(self, name: str, args: list[Any]) -> list[str]:
        rendered = [_quote(str(self._scope))]
        for arg in args:
            if isinstance(arg, list):
                rendered.append(_quote_list([str(item) for item in arg]))
            elif isinstance(arg, float):
                rendered.append(repr(arg))
            elif isinstance(arg, int):
                rendered.append(str(arg))
            else:
                rendered.append(_quote(str(arg)))
        goal = (
            f"project_kb:{name}({', '.join(rendered)}, Status, Payload)"
        )
        row = self._engine.query_once(goal)
        if row is None:
            raise ProjectKBError(f"{name}: ledger verb returned no solution")
        status = str(_decode(row["Status"]))
        if status != "ok":
            raise ProjectKBError(
                f"{name}: {str(_decode(row['Payload']))}"
            )
        payload = _decode(row["Payload"])
        lines = [str(_decode(line)) for line in payload]
        self._append(lines)
        return lines

    def _append(self, lines: list[str]) -> None:
        if not lines:
            return
        ledger = self._dir / _LEDGER_FILE
        with ledger.open("a", encoding="utf-8") as handle:
            for line in lines:
                handle.write(line)
                handle.write("\n")

    # ------------------------------------------------------------------
    # Verbs
    # ------------------------------------------------------------------

    def record_idea(self, idea_id: str, text: str) -> list[str]:
        self._require_id(idea_id)
        self._require_text(text)
        return self._verb("record_idea", [idea_id, text])

    def promote_idea(self, idea_id: str, task_id: str) -> list[str]:
        self._require_id(idea_id)
        self._require_id(task_id)
        return self._verb("promote_idea", [idea_id, task_id])

    def record_task(self, task_id: str, kind: str, text: str) -> list[str]:
        self._require_id(task_id)
        self._require_kind(kind)
        self._require_text(text)
        return self._verb("record_task", [task_id, kind, text])

    def report_bug(self, bug_id: str, text: str, weight: int) -> list[str]:
        self._require_id(bug_id)
        self._require_text(text)
        self._require_weight(weight)
        return self._verb("report_bug", [bug_id, text, weight])

    def promote_next(self, task_id: str) -> list[str]:
        self._require_id(task_id)
        return self._verb("promote_next", [task_id])

    def start_task(
        self, task_id: str, worktree: str, agent_id: str, commit: str
    ) -> list[str]:
        self._require_id(task_id)
        self._require_sized(worktree, "worktree", 256)
        self._require_sized(agent_id, "agent_id", 128)
        self._require_sized(commit, "commit", 64)
        return self._verb("start_task", [task_id, worktree, agent_id, commit])

    def release_claim(self, task_id: str, worktree: str) -> list[str]:
        self._require_id(task_id)
        self._require_sized(worktree, "worktree", 256)
        return self._verb("release_claim", [task_id, worktree])

    def complete_task(
        self, task_id: str, commit: str, evidence: str
    ) -> list[str]:
        self._require_id(task_id)
        self._require_sized(commit, "commit", 64)
        self._require_text(evidence)
        return self._verb("complete_task", [task_id, commit, evidence])

    def cancel_task(self, task_id: str) -> list[str]:
        self._require_id(task_id)
        return self._verb("cancel_task", [task_id])

    def record_issue(
        self, issue_id: str, task_id: str, text: str
    ) -> list[str]:
        self._require_id(issue_id)
        self._require_id(task_id)
        self._require_text(text)
        return self._verb("record_issue", [issue_id, task_id, text])

    def open_branch(self, branch_id: str, issue_ids: list[str]) -> list[str]:
        self._require_id(branch_id)
        if not issue_ids or len(issue_ids) > 64:
            raise ProjectKBError("open_branch: issue_ids must be 1..64 items")
        for issue_id in issue_ids:
            self._require_id(issue_id)
        return self._verb("open_branch", [branch_id, list(issue_ids)])

    def note_fact(
        self,
        fact_id: str,
        topic: str,
        subject: str,
        pred: str,
        args: list[str],
        author: str,
        confidence: float,
    ) -> list[str]:
        self._require_id(fact_id)
        self._require_sized(topic, "topic", 128)
        self._require_sized(subject, "subject", 128)
        self._require_sized(pred, "pred", 128)
        self._require_sized(author, "author", 128)
        if not isinstance(args, list) or len(args) > 16:
            raise ProjectKBError("note_fact: args must be a list of at most 16")
        for item in args:
            if not _sized(item, 128):
                raise ProjectKBError("note_fact: invalid arg entry")
        if not isinstance(confidence, (int, float)) or not 0 <= confidence <= 1:
            raise ProjectKBError("note_fact: confidence must be 0..1")
        return self._verb(
            "note_fact",
            [fact_id, topic, subject, pred, [str(item) for item in args],
             author, float(confidence)],
        )

    def retract_fact(self, fact_id: str) -> list[str]:
        self._require_id(fact_id)
        return self._verb("retract_fact", [fact_id])

    # ------------------------------------------------------------------
    # Queries
    # ------------------------------------------------------------------

    def task(self, task_id: str) -> Optional[LedgerTask]:
        self._require_id(task_id)
        row = self._engine.query_once(self._task_row_goal(task_id))
        if row is None:
            return None
        return self._task_from_row(task_id, row)

    def tasks(self) -> list[LedgerTask]:
        rows = _query_rows(self._engine, self._task_row_goal(None))
        results = []
        for row in rows:
            task_id = str(_decode(row["Id"]))
            results.append(self._task_from_row(task_id, row))
        return LedgerRows(results, truncated=rows.truncated)

    def queue(self, worktree: str) -> list[LedgerTask]:
        if not _sized(worktree, 256):
            raise ProjectKBError("queue: invalid worktree")
        row = self._engine.query_once(
            f"project_kb:queue_ids({_quote(self._scope)}, "
            f"{_quote(worktree)}, Ids)"
        )
        if row is None:
            raise ProjectKBError("queue: ledger returned no solution")
        entries = []
        for item in row["Ids"]:
            task_id = str(_decode(item))
            task = self.task(task_id)
            if task is not None:
                entries.append(task)
        return entries

    def ideas(self) -> list[LedgerIdea]:
        rows = _query_rows(
            self._engine,
            f"project_kb:idea_row({_quote(self._scope)}, Id, Text, At)",
        )
        return LedgerRows(
            [
                LedgerIdea(
                    id=str(_decode(row["Id"])),
                    text=str(_decode(row["Text"])),
                    at=str(_decode(row["At"])),
                )
                for row in rows
            ],
            truncated=rows.truncated,
        )

    def issues(self, task_id: Optional[str] = None) -> list[LedgerIssue]:
        if task_id is not None:
            self._require_id(task_id)
        goal = f"project_kb:issue_row({_quote(self._scope)}, Id, TaskId, Text, At)"
        if task_id is not None:
            goal += f", TaskId == {_quote(task_id)}"
        rows = _query_rows(self._engine, goal)
        return LedgerRows(
            [
                LedgerIssue(
                    id=str(_decode(row["Id"])),
                    task_id=str(_decode(row["TaskId"])),
                    text=str(_decode(row["Text"])),
                    at=str(_decode(row["At"])),
                )
                for row in rows
            ],
            truncated=rows.truncated,
        )

    def branches(self) -> list[LedgerBranch]:
        rows = _query_rows(
            self._engine,
            f"project_kb:branch_row({_quote(self._scope)}, Id, IssueIds, At)",
        )
        return LedgerRows(
            [
                LedgerBranch(
                    id=str(_decode(row["Id"])),
                    issue_ids=[str(_decode(item)) for item in row["IssueIds"]],
                    at=str(_decode(row["At"])),
                )
                for row in rows
            ],
            truncated=rows.truncated,
        )

    def facts(self, topic: Optional[str] = None) -> list[LedgerFact]:
        if topic is not None and not _sized(topic, 128):
            raise ProjectKBError("facts: invalid topic")
        goal = (
            f"project_kb:fact_row({_quote(self._scope)}, Id, Topic, "
            "Subject, Pred, Args, Origin, Author, At, Status)"
        )
        if topic is not None:
            goal += f", Topic == {_quote(topic)}"
        rows = _query_rows(self._engine, goal)
        return LedgerRows(
            [
                LedgerFact(
                    id=str(_decode(row["Id"])),
                    topic=str(_decode(row["Topic"])),
                    subject=str(_decode(row["Subject"])),
                    pred=str(_decode(row["Pred"])),
                    args=[str(_decode(item)) for item in row["Args"]],
                    author=str(_decode(row["Author"])),
                    at=str(_decode(row["At"])),
                    status=str(_decode(row["Status"])),
                )
                for row in rows
            ],
            truncated=rows.truncated,
        )

    def conflicts(self) -> list[LedgerConflict]:
        rows = _query_rows(
            self._engine,
            f"project_kb:conflict_row({_quote(self._scope)}, Subject, "
            "FactA, FactB, At)",
        )
        return LedgerRows(
            [
                LedgerConflict(
                    subject=str(_decode(row["Subject"])),
                    fact_a=str(_decode(row["FactA"])),
                    fact_b=str(_decode(row["FactB"])),
                    at=str(_decode(row["At"])),
                )
                for row in rows
            ],
            truncated=rows.truncated,
        )

    # ------------------------------------------------------------------
    # Internals
    # ------------------------------------------------------------------

    def _task_row_goal(self, task_id: Optional[str]) -> str:
        bound = _quote(task_id) if task_id is not None else "Id"
        return (
            f"project_kb:task_row({_quote(self._scope)}, {bound}, Kind, "
            "State, Text, Born, Weight)"
        )

    def _task_from_row(self, task_id: str, row: dict) -> LedgerTask:
        weight_value = _decode(row["Weight"])
        weight = None if str(weight_value) == "none" else int(weight_value)
        task = LedgerTask(
            id=task_id,
            kind=str(_decode(row["Kind"])),
            state=str(_decode(row["State"])),
            text=str(_decode(row["Text"])),
            born=str(_decode(row["Born"])),
            weight=weight,
        )
        if task.state == "strt":
            claim = self._engine.query_once(
                f"project_kb:active_claim({_quote(self._scope)}, "
                f"{_quote(task_id)}, Worktree, AgentId, _)"
            )
            if claim is not None:
                task = LedgerTask(
                    id=task.id,
                    kind=task.kind,
                    state=task.state,
                    text=task.text,
                    born=task.born,
                    weight=task.weight,
                    worktree=str(_decode(claim["Worktree"])),
                    agent_id=str(_decode(claim["AgentId"])),
                )
        return task

    def _require_id(self, value: str) -> None:
        if not _valid_id(value):
            raise ProjectKBError(f"invalid id: {value!r}")

    def _require_text(self, value: str) -> None:
        if not _valid_text(value):
            raise ProjectKBError("text must be 1..512 characters")

    def _require_kind(self, value: str) -> None:
        if value not in _KINDS:
            raise ProjectKBError(f"kind must be one of {_KINDS}")

    def _require_weight(self, value: int) -> None:
        if not isinstance(value, int) or isinstance(value, bool):
            raise ProjectKBError("weight must be an int 1..10")
        if not 1 <= value <= 10:
            raise ProjectKBError("weight must be an int 1..10")

    def _require_sized(self, value: str, label: str, maximum: int) -> None:
        if not _sized(value, maximum):
            raise ProjectKBError(f"{label} must be 1..{maximum} characters")
