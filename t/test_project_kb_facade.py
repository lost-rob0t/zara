"""Avesta project-ledger facade tests (RAGE #1549 slice 2).

The facade (zara/project_kb.py) is the only Python boundary: verbs
validate input, run through PrologEngine, and append Prolog-rendered
term lines to <project>/ledger.pl for durable persistence.
"""

from __future__ import annotations

import itertools
import logging
import pathlib

import pytest

from zara.prolog_engine import PrologEngine
from zara.project_kb import ProjectKB, ProjectKBError

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

_ENGINE = None
_PROJECT_SEQ = itertools.count()


def get_engine() -> PrologEngine:
    global _ENGINE
    if _ENGINE is not None:
        return _ENGINE
    engine = PrologEngine()
    engine.consult(REPO_ROOT / "kb" / "project_kb.pl")
    engine.consult(REPO_ROOT / "modules" / "project_kb.pl")
    _ENGINE = engine
    return _ENGINE


@pytest.fixture()
def kb(tmp_path: pathlib.Path) -> ProjectKB:
    project = tmp_path / f"proj{next(_PROJECT_SEQ)}"
    project.mkdir()
    return ProjectKB(get_engine(), project)


def test_list_queries_report_truncation_past_the_cap(kb: ProjectKB) -> None:
    """Row caps surface instead of hiding records (review r4847644997).

    Every list query caps at 256 rows; results carry an explicit
    ``truncated`` flag so callers never mistake a capped page for the
    whole ledger.
    """

    for index in range(260):
        kb.record_task(f"cap_task_{index}", "feature", f"Task {index}")
    rows = kb.tasks()
    assert len(rows) == 256
    assert rows.truncated is True
    assert rows[0].id == "cap_task_0"

    ideas = kb.ideas()
    assert ideas.truncated is False
    assert isinstance(ideas, list)


def test_persistence_roundtrip(tmp_path: pathlib.Path) -> None:
    engine = get_engine()
    project = tmp_path / "roundtrip"
    project.mkdir()
    kb = ProjectKB(engine, project)
    kb.record_idea("idea_1", "Ship the ledger")
    kb.promote_idea("idea_1", "task_1")
    kb.report_bug("bug_1", "It is slow", 7)
    kb.record_task("task_2", "feature", "Write facade")
    kb.promote_next("task_2")
    kb.start_task("task_2", "wt-r", "agent-1", "aabb0011")
    kb.complete_task("task_2", "aabb0011", "pytest gate")

    ledger = project / "ledger.pl"
    assert ledger.exists()
    content = ledger.read_text(encoding="utf-8")
    assert "idea(" in content
    assert "task_created(" in content
    assert "claim(" in content
    assert "completion(" in content

    reloaded = ProjectKB(engine, project)
    done_task = reloaded.task("task_2")
    assert done_task is not None and done_task.state == "done"
    assert reloaded.task("bug_1") is not None
    assert reloaded.task("bug_1").kind == "bug"
    assert [idea.id for idea in reloaded.ideas()] == ["idea_1"]
    remaining = reloaded.queue("wt-r")
    assert [entry.id for entry in remaining] == ["bug_1", "task_1"]


def test_boundary_validation(kb: ProjectKB) -> None:
    with pytest.raises(ProjectKBError):
        kb.record_idea("Bad-Id", "text")
    with pytest.raises(ProjectKBError):
        kb.record_idea("", "text")
    with pytest.raises(ProjectKBError):
        kb.record_idea("ok_id", "")
    with pytest.raises(ProjectKBError):
        kb.report_bug("bug_x", "text", 0)
    with pytest.raises(ProjectKBError):
        kb.report_bug("bug_x", "text", 11)
    with pytest.raises(ProjectKBError):
        kb.record_task("task_x", "hobby", "text")
    with pytest.raises(ProjectKBError):
        kb.note_fact(
            "fact_1", "topic", "subject", "pred", ["a"], "author", 1.5
        )
    with pytest.raises(ProjectKBError):
        kb.start_task("task_1", "", "agent-1", "c0ffee00")


def test_error_reasons(kb: ProjectKB) -> None:
    kb.record_task("task_1", "feature", "Do it")
    with pytest.raises(ProjectKBError, match="must_be_next"):
        kb.start_task("task_1", "wt-e", "agent-1", "c0ffee01")
    with pytest.raises(ProjectKBError, match="unknown_task"):
        kb.start_task("missing_task", "wt-e", "agent-1", "c0ffee01")
    with pytest.raises(ProjectKBError, match="terminal_state"):
        kb.cancel_task("task_1")
        kb.promote_next("task_1")


def test_queue_projection(kb: ProjectKB) -> None:
    kb.record_task("feat_todo", "feature", "A")
    kb.report_bug("bug_w5", "B", 5)
    kb.report_bug("bug_w9", "C", 9)
    kb.record_task("feat_next", "feature", "D")
    kb.promote_next("feat_next")
    queue = kb.queue("wt-q")
    assert [entry.id for entry in queue] == ["feat_next", "bug_w9", "bug_w5", "feat_todo"]
    bug = queue[1]
    assert bug.kind == "bug" and bug.weight == 9 and bug.state == "todo"
    kb.start_task("feat_next", "wt-q", "agent-1", "cc000001")
    queue = kb.queue("wt-q")
    assert queue[0].id == "feat_next" and queue[0].state == "strt"
    assert queue[0].worktree == "wt-q" and queue[0].agent_id == "agent-1"


def test_degraded_load_facade(tmp_path: pathlib.Path) -> None:
    engine = get_engine()
    project = tmp_path / "degraded"
    (project / "kb").mkdir(parents=True)
    (project / "kb" / "good.pl").write_text(
        'kb_fact(degraded, f1, wake, loop, drops, ["cold"], "agent", 0.9, '
        '"2026-01-01T00:00:00Z").\n',
        encoding="utf-8",
    )
    (project / "kb" / "bad.pl").write_text("idea(s, broken,\n", encoding="utf-8")
    kb = ProjectKB(engine, project)
    rows = {row.file: row.status for row in kb.load()}
    assert rows["good.pl"] == "ok"
    assert rows["bad.pl"] == "error"
    facts = kb.facts()
    assert len(facts) == 1
    assert facts[0].subject == "loop"
    assert facts[0].args == ["cold"]
    rows_again = {row.file: row.status for row in kb.load()}
    assert rows_again["good.pl"] == "ok", "reload must stay idempotent"


def test_legacy_master_ledger_history_survives_upgrade(
    tmp_path: pathlib.Path,
) -> None:
    """A master-era ledger loads through the facade (review 21716).

    Master wrote ``claim/6``; the claim/7 loader used to degrade the
    whole file to error while ``ProjectKB.__init__`` discarded the load
    report, so persisted history silently vanished from the active KB on
    upgrade. The migrated claim must surface with its worktree held.
    """

    project = tmp_path / "legacy_upgrade"
    project.mkdir()
    (project / "ledger.pl").write_text(
        "task_created('up_scope', 'upgrade_task', feature, "
        "\"Claimed on master\", '2026-12-01T00:00:00Z').\n"
        "promote_next('up_scope', 'upgrade_task', '2026-12-01T00:00:01Z').\n"
        "claim('up_scope', 'upgrade_task', 'wt-up', 'agent-7', '0deadbee', "
        "'2026-12-01T00:00:02Z').\n",
        encoding="utf-8",
    )
    kb = ProjectKB(get_engine(), project, scope="up_scope")
    task = kb.task("upgrade_task")
    assert task is not None, "legacy history must load through the facade"
    assert task.state == "strt"
    assert task.worktree == "wt-up"
    assert task.agent_id == "agent-7"


def test_errored_load_files_log_a_warning(
    tmp_path: pathlib.Path, caplog: pytest.LogCaptureFixture
) -> None:
    """Per-file load errors surface in the log (review 21716).

    ``ProjectKB.__init__`` discards the load report, so a file that
    degrades to error on load was invisible: persisted history vanished
    without a trace. Each errored file must log a warning.
    """

    project = tmp_path / "warn_upgrade"
    (project / "kb").mkdir(parents=True)
    (project / "kb" / "broken.pl").write_text(
        "idea('warn_scope', 'broken',\n", encoding="utf-8"
    )
    with caplog.at_level(logging.WARNING, logger="zara.project_kb"):
        ProjectKB(get_engine(), project)
    messages = [record.getMessage() for record in caplog.records]
    assert any(
        "[ProjectKB]" in message and "broken.pl" in message
        for message in messages
    ), f"no load-error warning for broken.pl: {messages}"


def test_conflicts_facade(kb: ProjectKB) -> None:
    kb.note_fact(
        "fact_1", "stt", "pipeline", "latency_class", ["cold-start"],
        "agent-a", 0.8,
    )
    kb.note_fact(
        "fact_2", "stt", "pipeline", "latency_class", ["warm"],
        "agent-b", 0.6,
    )
    conflicts = kb.conflicts()
    assert len(conflicts) == 1
    assert conflicts[0].subject == "pipeline"
    assert {conflicts[0].fact_a, conflicts[0].fact_b} == {"fact_1", "fact_2"}

    ledger = kb.project_dir / "ledger.pl"
    before = ledger.read_bytes()
    assert kb.note_fact(
        "fact_1", "stt", "pipeline", "latency_class", ["cold-start"],
        "agent-a", 0.8,
    ) == []
    assert ledger.read_bytes() == before


def test_scope_isolation_facade(tmp_path: pathlib.Path) -> None:
    engine = get_engine()
    dir_a = tmp_path / "alpha"
    dir_b = tmp_path / "beta"
    dir_a.mkdir()
    dir_b.mkdir()
    kb_a = ProjectKB(engine, dir_a)
    kb_b = ProjectKB(engine, dir_b)
    kb_a.record_task("shared_id", "feature", "In alpha")
    kb_b.record_task("shared_id", "feature", "In beta")
    assert kb_a.task("shared_id").text == "In alpha"
    assert kb_b.task("shared_id").text == "In beta"
    assert [entry.id for entry in kb_a.queue("wt")] == ["shared_id"]
    assert [entry.id for entry in kb_b.queue("wt")] == ["shared_id"]


def test_issue_branch_facade(kb: ProjectKB) -> None:
    kb.record_task("task_1", "feature", "Real")
    kb.record_issue("issue_1", "task_1", "Back it")
    kb.open_branch("branch_1", ["issue_1"])
    assert [issue.id for issue in kb.issues("task_1")] == ["issue_1"]
    branches = kb.branches()
    assert len(branches) == 1
    assert branches[0].issue_ids == ["issue_1"]
    with pytest.raises(ProjectKBError, match="unknown_task"):
        kb.record_issue("issue_2", "missing_task", "x")
