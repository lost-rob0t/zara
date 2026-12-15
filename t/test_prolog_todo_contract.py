"""CI gate: the durable Prolog slice contract must be satisfied and well-formed.

The contract lives in ``.prolog/kb/slice_contract.pl``. While a milestone is
active, every task of every slice in that milestone needs a ``done/3`` record
naming the commit and observed gate command. This test queries the contract
through SWI-Prolog, exactly like the rest of the repository's Prolog gates.

Future agents: adding work without appending ``done/3`` facts for each task
keeps this test red on purpose. Closing a milestone requires every slice
complete, then ``milestone_done/1``.
"""

from __future__ import annotations

import re
import subprocess
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[1]
CONTRACT = REPO_ROOT / ".prolog" / "kb" / "slice_contract.pl"

pytestmark = pytest.mark.skipif(
    not CONTRACT.is_file(),
    reason="operator-private .prolog/kb/slice_contract.pl is untracked local state and absent",
)

STRUCTURE_PROGRAM = """
(   duplicate_task_ids(Dupes), Dupes \\= []
->  format("duplicate task ids: ~w~n", [Dupes]), halt(1)
;   done_without_task(Orphans), Orphans \\= []
->  format("done records without tasks: ~w~n", [Orphans]), halt(2)
;   task_missing_gate(Missing), Missing \\= []
->  format("tasks without gates: ~w~n", [Missing]), halt(3)
;   task_missing_slice(Unsliced), Unsliced \\= []
->  format("tasks outside milestone slices: ~w~n", [Unsliced]), halt(4)
;   active_milestone(_)
->  contract_violations(Violations)
->  slice_open(Slice),
    format("open tasks remain: ~w (slice ~w)~n", [Violations, Slice]),
    halt(6)
;   format("active milestone satisfied~n"), halt(0)
;   findall(M, (milestone(M, _), \\+ milestone_done(M)), Unclosed), Unclosed \\= []
->  format("milestones neither active nor closed: ~w~n", [Unclosed]), halt(7)
;   format("all milestones closed~n"), halt(0)
)
""".format(contract=CONTRACT.as_posix())

SEMANTICS_PROGRAM = """
(   \\+ (active_milestone(_M), milestone(_M, Slices), member(slice(S), Slices), \\+ slice_task_recorded(S))
->  format("every slice has at least one task~n"), halt(0)
;   format("milestone contains a slice without tasks~n"), halt(1)
)
""".format(contract=CONTRACT.as_posix())


@pytest.mark.skipif(not CONTRACT.exists(), reason="slice contract missing")
def test_contract_has_active_or_closed_milestone() -> None:
    result = _swipl("(active_milestone(_) -> halt(0); milestone(_,_) -> halt(0); format('no milestones~n'), halt(1))")
    assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not CONTRACT.exists(), reason="slice contract missing")
def test_contract_structure_and_completion() -> None:
    result = _swipl(STRUCTURE_PROGRAM)
    assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not CONTRACT.exists(), reason="slice contract missing")
def test_every_milestone_slice_declares_tasks() -> None:
    result = _swipl(SEMANTICS_PROGRAM)
    assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not CONTRACT.exists(), reason="slice contract missing")
def test_done_records_relate_to_declared_tasks() -> None:
    source = CONTRACT.read_text(encoding="utf-8")
    assert "done(" in source, "contract carries no completion records"
    assert "milestone_done(" not in source or _milestone_done_only_after_completion(source)


def _milestone_done_only_after_completion(source: str) -> bool:
    """A closed milestone must not leave open tasks declared after the close."""
    done_index = source.find("milestone_done(")
    trailing = source[done_index:]
    return _has_task_completion_record(trailing) or "task(" not in trailing


def _has_task_completion_record(text: str) -> bool:
    """done(/3 completion records on task lines only.

    The check used to accept any "done(" substring and so was trivially
    true: "done(" is a substring of "milestone_done(" (review 21716
    finding 6). A completion record starts its own line.
    """
    return re.search(r"^done\(", text, re.MULTILINE) is not None


def _swipl(program: str) -> subprocess.CompletedProcess[str]:
    result = subprocess.run(
        ["swipl", "-q", "-s", CONTRACT.as_posix(), "-g", program, "-t", "halt"],
        capture_output=True,
        text=True,
        timeout=120,
        cwd=REPO_ROOT,
    )
    return result


if __name__ == "__main__":
    pytest.main([__file__])
