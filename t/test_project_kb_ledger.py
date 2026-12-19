"""Avesta project-ledger core tests (RAGE #1549, issue 1549).

Drives the Prolog ledger verbs directly through PrologEngine, the same
house pattern as t/test_semantic_corpus.py. Verbs return flat
``Status, Payload`` rows: ``ok`` with rendered term lines, or ``error``
with a reason atom.
"""

from __future__ import annotations

import pathlib

import pytest

from zara.prolog_engine import PrologEngine

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

_ENGINE = None


def _atom(value: str) -> str:
    escaped = (
        value.replace("\\", "\\\\")
        .replace("'", "\\'")
        .replace("\n", "\\n")
        .replace("\r", "\\r")
        .replace("\t", "\\t")
    )
    return f"'{escaped}'"


def get_engine() -> PrologEngine:
    global _ENGINE
    if _ENGINE is not None:
        return _ENGINE
    engine = PrologEngine()
    engine.consult(REPO_ROOT / "kb" / "project_kb.pl")
    engine.consult(REPO_ROOT / "modules" / "project_kb.pl")
    _ENGINE = engine
    return _ENGINE


def verb(engine: PrologEngine, goal: str) -> tuple[str, str]:
    result = engine.query_once(goal)
    assert result is not None, f"verb returned no solution: {goal}"
    status = str(result.get("Status"))
    payload = result.get("Payload")
    if isinstance(payload, bytes):
        payload = payload.decode("utf-8")
    if isinstance(payload, list):
        payload = [str(item) for item in payload]
    else:
        payload = str(payload)
    return status, payload


def call(engine: PrologEngine, verb_name: str, args: list[str]) -> tuple[str, str]:
    joined = ", ".join(str(arg) for arg in args + ["Status", "Payload"])
    return verb(engine, f"project_kb:{verb_name}({joined})")


def expect_error(engine: PrologEngine, verb_name: str, args: list[str], reason: str) -> None:
    status, payload = call(engine, verb_name, args)
    assert status == "error", f"expected error, got ok: {payload}"
    assert payload == reason, f"expected reason {reason!r}, got {payload!r}"


@pytest.fixture(scope="module")
def engine() -> PrologEngine:
    return get_engine()


def test_transition_rules(engine: PrologEngine) -> None:
    scope = "'t1_transition'"
    status, _ = call(engine, "record_task", [scope, "'t1_task'", "feature", "'Write the spec'"])
    assert status == "ok"
    status, payload = call(engine, "promote_next", [scope, "'t1_task'"])
    assert status == "ok", payload
    status, payload = call(engine, "promote_next", [scope, "'t1_task'"])
    assert status == "error" and payload == "must_be_todo", payload
    status, payload = call(
        engine, "start_task",
        [scope, "'t1_task'", "'wt-a'", "'agent-1'", "'0beef00d'"],
    )
    assert status == "ok", payload
    row = engine.query_once(
        f"project_kb:task_state({scope}, 't1_task', State)"
    )
    assert row is not None and str(row["State"]) == "strt"
    status, payload = call(
        engine, "complete_task",
        [scope, "'t1_task'", "'0beef00d'", "'pytest gate'"],
    )
    assert status == "ok", payload
    row = engine.query_once(f"project_kb:task_state({scope}, 't1_task', State)")
    assert row is not None and str(row["State"]) == "done"
    expect_error(engine, "promote_next", [scope, "'t1_task'"], "terminal_state")
    expect_error(engine, "cancel_task", [scope, "'t1_task'"], "terminal_state")


def test_start_requires_proof(engine: PrologEngine) -> None:
    scope = "'t2_proof'"
    status, payload = call(engine, "record_task", [scope, "'t2_task'", "feature", "'Do it'"])
    assert status == "ok", payload
    expect_error(
        engine, "start_task",
        [scope, "'t2_task'", "''", "'agent-1'", "'deadbee1'"],
        "must_worktree",
    )
    expect_error(
        engine, "start_task",
        [scope, "'t2_task'", "'wt-b'", "''", "'deadbee1'"],
        "must_agent",
    )
    expect_error(
        engine, "start_task",
        [scope, "'t2_task'", "'wt-b'", "'agent-1'", "''"],
        "must_commit",
    )
    expect_error(
        engine, "start_task",
        [scope, "'t2_task'", "'wt-b'", "'agent-1'", "'deadbee1'"],
        "must_be_next",
    )


def test_claim_uniqueness(engine: PrologEngine) -> None:
    scope = "'t3_claim'"
    call(engine, "record_task", [scope, "'t3_task'", "feature", "'One job'"])
    call(engine, "promote_next", [scope, "'t3_task'"])
    status, payload = call(
        engine, "start_task",
        [scope, "'t3_task'", "'wt-1'", "'agent-1'", "'c0ffee00'"],
    )
    assert status == "ok", payload
    expect_error(
        engine, "start_task",
        [scope, "'t3_task'", "'wt-2'", "'agent-2'", "'c0ffee01'"],
        "already_claimed",
    )


def test_one_claim_per_worktree(engine: PrologEngine) -> None:
    scope = "'t4_worktree'"
    for task_id in ("'t4_a'", "'t4_b'"):
        call(engine, "record_task", [scope, task_id, "feature", "'Work'"])
        call(engine, "promote_next", [scope, task_id])
    status, payload = call(
        engine, "start_task",
        [scope, "'t4_a'", "'wt-shared'", "'agent-1'", "'aa000001'"],
    )
    assert status == "ok", payload
    expect_error(
        engine, "start_task",
        [scope, "'t4_b'", "'wt-shared'", "'agent-1'", "'aa000002'"],
        "worktree_busy",
    )


def test_complete_frees_worktree(engine: PrologEngine) -> None:
    scope = "'t14_freeslot'"
    call(engine, "record_task", [scope, "'t14_a'", "feature", "'First'"])
    call(engine, "record_task", [scope, "'t14_b'", "feature", "'Second'"])
    call(engine, "promote_next", [scope, "'t14_a'"])
    call(engine, "promote_next", [scope, "'t14_b'"])
    status, payload = call(
        engine, "start_task",
        [scope, "'t14_a'", "'wt-z'", "'agent-1'", "'dd000001'"],
    )
    assert status == "ok", payload
    status, payload = call(
        engine, "complete_task",
        [scope, "'t14_a'", "'dd000001'", "'pytest gate'"],
    )
    assert status == "ok", payload
    status, payload = call(
        engine, "start_task",
        [scope, "'t14_b'", "'wt-z'", "'agent-1'", "'dd000002'"],
    )
    assert status == "ok", payload


def test_release_claim(engine: PrologEngine) -> None:
    scope = "'t5_release'"
    call(engine, "record_task", [scope, "'t5_task'", "feature", "'Handoff'"])
    call(engine, "promote_next", [scope, "'t5_task'"])
    status, payload = call(
        engine, "start_task",
        [scope, "'t5_task'", "'wt-x'", "'agent-1'", "'bb000001'"],
    )
    assert status == "ok", payload
    expect_error(
        engine, "release_claim",
        [scope, "'t5_task'", "'wt-other'"],
        "not_claim_owner",
    )
    status, payload = call(engine, "release_claim", [scope, "'t5_task'", "'wt-x'"])
    assert status == "ok", payload
    row = engine.query_once(f"project_kb:task_state({scope}, 't5_task', State)")
    assert row is not None and str(row["State"]) == "next"
    status, payload = call(
        engine, "start_task",
        [scope, "'t5_task'", "'wt-y'", "'agent-2'", "'bb000002'"],
    )
    assert status == "ok", payload


def test_queue_ordering(engine: PrologEngine) -> None:
    scope = "'t6_queue'"
    call(engine, "record_task", [scope, "'t6_feature_todo'", "feature", "'A'"])
    call(engine, "report_bug", [scope, "'t6_bug_w5'", "'B'", 5])
    call(engine, "report_bug", [scope, "'t6_bug_w9'", "'C'", 9])
    call(engine, "record_task", [scope, "'t6_feature_next'", "feature", "'D'"])
    call(engine, "promote_next", [scope, "'t6_feature_next'"])
    call(engine, "report_bug", [scope, "'t6_bug_next'", "'E'", 2])
    call(engine, "promote_next", [scope, "'t6_bug_next'"])
    result = engine.query_once(
        f"project_kb:queue_ids({scope}, 'wt-q', Ids)"
    )
    assert result is not None
    ids = [str(item) for item in result["Ids"]]
    assert ids == [
        "t6_bug_next",
        "t6_feature_next",
        "t6_bug_w9",
        "t6_bug_w5",
        "t6_feature_todo",
    ]
    call(
        engine, "start_task",
        [scope, "'t6_feature_next'", "'wt-q'", "'agent-1'", "'cc000001'"],
    )
    result = engine.query_once(f"project_kb:queue_ids({scope}, 'wt-q', Ids)")
    assert result is not None
    ids = [str(item) for item in result["Ids"]]
    assert ids[0] == "t6_feature_next"
    call(
        engine, "start_task",
        [scope, "'t6_bug_next'", "'wt-foreign'", "'agent-2'", "'cc000002'"],
    )
    result = engine.query_once(f"project_kb:queue_ids({scope}, 'wt-q', Ids)")
    assert result is not None
    ids = [str(item) for item in result["Ids"]]
    assert "t6_bug_next" not in ids


def test_conflict_detection(engine: PrologEngine) -> None:
    scope = "'t7_conflict'"
    status, payload = call(
        engine, "note_fact",
        [scope, "'t7_f1'", "stt", "pipeline", "latency_class", "['cold-start']",
         "'agent-a'", "0.8"],
    )
    assert status == "ok", payload
    status, payload = call(
        engine, "note_fact",
        [scope, "'t7_f2'", "stt", "pipeline", "latency_class", "['warm']",
         "'agent-b'", "0.6"],
    )
    assert status == "ok", payload
    row = engine.query_once(
        f"project_kb:conflict_row({scope}, Subject, FactA, FactB, At)"
    )
    assert row is not None
    assert str(row["Subject"]) == "pipeline"
    for status_out in ("t7_f1", "t7_f2"):
        fact = engine.query_once(
            f"project_kb:fact_row({scope}, {status_out}, _, _, _, _, _, _, _, Status)"
        )
        assert fact is not None
        assert str(fact["Status"]) == "active"


def test_note_fact_idempotent(engine: PrologEngine) -> None:
    scope = "'t8_idem'"
    args = ["['shared']", "user", "0.5"]
    status, payload = call(
        engine, "note_fact",
        [scope, "'t8_f1'", "topic", "subject", "pred", args[0], args[1], args[2]],
    )
    assert status == "ok", payload
    status, payload = call(
        engine, "note_fact",
        [scope, "'t8_f1'", "topic", "subject", "pred", args[0], args[1], args[2]],
    )
    assert status == "ok"
    assert payload == [], f"idempotent write must append nothing, got {payload!r}"
    count = engine.query_all(
        f"project_kb:fact_row({scope}, _, _, 'subject', _, _, _, _, _, _)",
        max_solutions=10,
    )
    assert len(count) == 1


def test_fact_provenance(engine: PrologEngine) -> None:
    scope = "'t9_prov'"
    call(
        engine, "note_fact",
        [scope, "'t9_f1'", "wake", "loop", "drops_frames", "['cold']", "'agent-a'", "0.9"],
    )
    row = engine.query_once(
        f"project_kb:fact_row({scope}, 't9_f1', Topic, Subject, Pred, Args, "
        "Origin, Author, At, Status)"
    )
    assert row is not None
    assert str(row["Topic"]) == "wake"
    assert str(row["Origin"]) == "agent-a"
    assert str(row["Author"]) == "agent-a"
    assert str(row["Status"]) == "active"


def test_retraction_preserves_history(engine: PrologEngine) -> None:
    scope = "'t10_retract'"
    call(
        engine, "note_fact",
        [scope, "'t10_f1'", "t", "s", "p", "['a']", "user", "0.5"],
    )
    status, payload = call(engine, "retract_fact", [scope, "'t10_f1'"])
    assert status == "ok", payload
    row = engine.query_once(
        f"project_kb:fact_row({scope}, 't10_f1', _, _, _, _, _, _, _, Status)"
    )
    assert row is not None, "retracted fact row must survive"
    assert str(row["Status"]) == "retracted"


def test_scope_isolation(engine: PrologEngine) -> None:
    scope_a = "'t11_scope_a'"
    scope_b = "'t11_scope_b'"
    call(engine, "record_task", [scope_a, "'t11_task'", "feature", "'In A'"])
    call(engine, "record_task", [scope_b, "'t11_task'", "feature", "'In B'"])
    row_a = engine.query_once(
        f"project_kb:task_row({scope_a}, 't11_task', _, _, Text, _, _)"
    )
    row_b = engine.query_once(
        f"project_kb:task_row({scope_b}, 't11_task', _, _, Text, _, _)"
    )
    assert row_a is not None and str(row_a["Text"]) == "In A"
    assert row_b is not None and str(row_b["Text"]) == "In B"
    result = engine.query_once(f"project_kb:queue_ids({scope_a}, 'wt', Ids)")
    assert result is not None
    assert [str(item) for item in result["Ids"]] == ["t11_task"]
    result = engine.query_once(
        f"project_kb:queue_ids({scope_b}, 'wt', Ids)"
    )
    assert result is not None
    assert [str(item) for item in result["Ids"]] == ["t11_task"]


def test_issue_branch_references(engine: PrologEngine) -> None:
    scope = "'t12_refs'"
    expect_error(
        engine, "record_issue",
        [scope, "'t12_i1'", "'t12_missing'", "'No task'"],
        "unknown_task",
    )
    call(engine, "record_task", [scope, "'t12_task'", "feature", "'Real'"])
    status, payload = call(
        engine, "record_issue", [scope, "'t12_i1'", "'t12_task'", "'Back it'"]
    )
    assert status == "ok", payload
    expect_error(
        engine, "open_branch",
        [scope, "'t12_br'", "['t12_i1', 't12_missing']"],
        "unknown_issue",
    )
    status, payload = call(engine, "open_branch", [scope, "'t12_br'", "['t12_i1']"])
    assert status == "ok", payload


def test_release_then_reclaim_same_worktree(engine: PrologEngine) -> None:
    """A release must cancel only its own claim occurrence (review r4847644989).

    Release-then-reclaim of the same worktree used to leave the new claim
    inactive forever: the historical release matched the fresh claim, the
    task stayed ``next``, and the new owner could not release.
    """

    scope = "'t5b_reclaim'"
    call(engine, "record_task", [scope, "'t5b_task'", "feature", "'Reclaim'"])
    call(engine, "promote_next", [scope, "'t5b_task'"])
    status, payload = call(
        engine, "start_task",
        [scope, "'t5b_task'", "'wt-r'", "'agent-1'", "'cc000001'"],
    )
    assert status == "ok", payload
    status, payload = call(engine, "release_claim", [scope, "'t5b_task'", "'wt-r'"])
    assert status == "ok", payload
    status, payload = call(
        engine, "start_task",
        [scope, "'t5b_task'", "'wt-r'", "'agent-2'", "'cc000002'"],
    )
    assert status == "ok", payload
    row = engine.query_once(f"project_kb:task_state({scope}, 't5b_task', State)")
    assert row is not None and str(row["State"]) == "strt"
    status, payload = call(engine, "release_claim", [scope, "'t5b_task'", "'wt-r'"])
    assert status == "ok", payload
    row = engine.query_once(f"project_kb:task_state({scope}, 't5b_task', State)")
    assert row is not None and str(row["State"]) == "next"


def test_load_rejects_builtin_shaped_terms_without_executing(
    tmp_path: pathlib.Path,
) -> None:
    """Fact files are data, never goals (review r4847554690).

    ``load_facts_term/1`` used to call each loaded term against
    ``kb_project_kb`` for duplicate detection, so a ledger line like
    ``assertz(probe_executed).`` executed during load. Only the declared
    fact shapes may load; anything else degrades that file to error and
    leaves no side effect behind.
    """

    engine = get_engine()
    project = tmp_path / "hostile"
    (project / "kb").mkdir(parents=True)
    (project / "kb" / "hostile.pl").write_text(
        "assertz(zara_load_probe_executed).\n"
        "halt.\n"
        "idea('t14_hostile', 't14_i1', \"Should not load\", "
        "'2026-01-01T00:00:00Z').\n",
        encoding="utf-8",
    )
    result = engine.query_once(
        f"project_kb:project_kb_load({_atom(str(project))}, Report)"
    )
    assert result is not None
    report = {str(row["File"]): str(row["Status"]) for row in result["Report"]}
    assert report["hostile.pl"] == "error"
    probe = "catch(kb_project_kb:zara_load_probe_executed, _, fail)"
    assert engine.query_once(probe) is None
    missing_idea = "catch(kb_project_kb:idea('t14_hostile', 't14_i1', _, _), _, fail)"
    assert engine.query_once(missing_idea) is None


def test_load_deduplicates_declared_facts(tmp_path: pathlib.Path) -> None:
    """Duplicate allowlisted facts stay deduplicated on reload."""

    engine = get_engine()
    project = tmp_path / "dupes"
    (project / "kb").mkdir(parents=True)
    line = (
        "idea('t15_dupes', 't15_i1', \"Once only\", "
        "'2026-01-01T00:00:00Z').\n"
    )
    (project / "kb" / "facts.pl").write_text(line + line, encoding="utf-8")
    result = engine.query_once(
        f"project_kb:project_kb_load({_atom(str(project))}, Report)"
    )
    assert result is not None
    report = {str(row["File"]): str(row["Status"]) for row in result["Report"]}
    assert report["facts.pl"] == "ok"
    rows = engine.query_all(
        "kb_project_kb:idea('t15_dupes', 't15_i1', _, _)", max_solutions=8
    )
    assert len(rows) == 1


def test_legacy_master_ledger_loads_with_claims_as_left(
    tmp_path: pathlib.Path,
) -> None:
    """Ledgers written by master survive the claim/7 upgrade (review 21716).

    Master wrote ``claim/6`` and ``claim_released/4`` with an ISO
    timestamp as the last argument. The claim/7 allowlist rejects those
    shapes, which degrades the whole file to error and silently drops
    all persisted history on upgrade. The loader migrates legacy terms
    on load: a claim/6 maps to occurrence 0 and a timestamped
    claim_released/4 releases occurrence 0, so every claim is exactly
    as active as master left it and new occurrences never collide with
    the migrated sentinel.
    """

    engine = get_engine()
    project = tmp_path / "legacy"
    (project / "kb").mkdir(parents=True)
    (project / "kb" / "ledger.pl").write_text(
        "idea('lg_scope', 'lg_i1', \"Legacy idea\", '2026-12-01T00:00:00Z').\n"
        "task_created('lg_scope', 'lg_open', feature, \"Still claimed\", "
        "'2026-12-01T00:00:01Z').\n"
        "promote_next('lg_scope', 'lg_open', '2026-12-01T00:00:02Z').\n"
        "claim('lg_scope', 'lg_open', 'wt-old', 'agent-7', '0deadbee', "
        "'2026-12-01T00:00:03Z').\n"
        "task_created('lg_scope', 'lg_gone', bug, \"Released pre-upgrade\", "
        "'2026-12-01T00:00:04Z').\n"
        "promote_next('lg_scope', 'lg_gone', '2026-12-01T00:00:05Z').\n"
        "claim('lg_scope', 'lg_gone', 'wt-old', 'agent-7', '1deadbee', "
        "'2026-12-01T00:00:06Z').\n"
        "claim_released('lg_scope', 'lg_gone', 'wt-old', "
        "'2026-12-01T00:00:07Z').\n",
        encoding="utf-8",
    )
    result = engine.query_once(
        f"project_kb:project_kb_load({_atom(str(project))}, Report)"
    )
    assert result is not None
    report = {str(row["File"]): str(row["Status"]) for row in result["Report"]}
    assert report["ledger.pl"] == "ok", (
        "a master-era ledger must not degrade to error on load"
    )
    open_state = engine.query_once(
        "project_kb:task_state('lg_scope', 'lg_open', State)"
    )
    assert open_state is not None and str(open_state["State"]) == "strt", (
        "a claim master left active must load active"
    )
    gone_state = engine.query_once(
        "project_kb:task_state('lg_scope', 'lg_gone', State)"
    )
    assert gone_state is not None and str(gone_state["State"]) == "next", (
        "a claim master released must load released"
    )
    status, payload = call(
        engine, "release_claim", ["'lg_scope'", "'lg_open'", "'wt-old'"]
    )
    assert status == "ok", payload
    status, payload = call(
        engine, "start_task",
        ["'lg_scope'", "'lg_open'", "'wt-old'", "'agent-8'", "'2deadbee'"],
    )
    assert status == "ok", payload


def test_load_missing_dir(tmp_path: pathlib.Path) -> None:
    engine = get_engine()
    missing = tmp_path / "nope"
    result = engine.query_once(
        f"project_kb:project_kb_load({_atom(str(missing))}, Report)"
    )
    assert result is not None
    report = result["Report"]
    assert isinstance(report, list) and list(report) == []


def test_degraded_load(tmp_path: pathlib.Path) -> None:
    engine = get_engine()
    project = tmp_path / "proj"
    (project / "kb").mkdir(parents=True)
    (project / "kb" / "good.pl").write_text(
        "idea('t13_scope', 't13_i1', \"Good fact\", '2026-01-01T00:00:00Z').\n",
        encoding="utf-8",
    )
    (project / "kb" / "bad.pl").write_text("idea('t13_scope', 'broken',\n", encoding="utf-8")
    result = engine.query_once(
        f"project_kb:project_kb_load({_atom(str(project))}, Report)"
    )
    assert result is not None
    report = {str(row["File"]): str(row["Status"]) for row in result["Report"]}
    assert report["good.pl"] == "ok"
    assert report["bad.pl"].startswith("error")
    row = engine.query_once(
        "kb_project_kb:idea('t13_scope', 't13_i1', Text, _)"
    )
    assert row is not None and str(row["Text"]) == "Good fact"
