"""KB atom-conformance gate for .prolog/kb/desktop_copilot_ui.pl (#520).

Unquoted capitalized identifiers inside a Prolog clause parse as singleton
variables, so the clause loads but the fact it states is lost: it matches
anything and reads back unground. The file must consult with zero singleton
variables and every previously-variable position must read back as the
intended quoted atom.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[1]
KB_FILE = REPO_ROOT / ".prolog" / "kb" / "desktop_copilot_ui.pl"

pytestmark = pytest.mark.skipif(
    not KB_FILE.is_file(),
    reason="operator-private .prolog/kb/desktop_copilot_ui.pl is untracked local state and absent",
)

SINGLETON_SCAN = """
main :-
    setup_call_cleanup(
        open('~a', read, In),
        scan(In),
        close(In)
    ).
scan(In) :-
    read_term(In, Term, [singletons(Vars)]),
    (   Term == end_of_file -> true
    ;   (   Vars == [] -> true
        ;   format('SINGLETON ~w~n', [Vars])
        ),
        scan(In)
    ).
"""

GROUND_FACTS = [
    (
        "desktop_scroll_contract(bottom_pin, 'zara/desktop/chat_widgets.py', C{index})",
        "'BottomPinScroller'",
    ),
    (
        "desktop_composer_fit_contract(document_lineCount, C{index})",
        "'QPlainTextEdit_document_size_height_is_unreliable'",
    ),
    (
        "desktop_render_mutation_trap(C{index})",
        "'ConversationService_mutates_MessageRecord_in_place'",
    ),
    (
        "desktop_roots_persistence(C{index})",
        "'SettingsDocument_toml_array_validators_reject_edits_never_touch_file'",
    ),
    ("desktop_org_pitfall(C{index})", "'QTextDocument_size_height_stale_use_lineCount'"),
]

MISMATCH_PROBES = [
    "desktop_scroll_contract(bottom_pin, _Path, 'BottomPinScrollerWrong')",
    "desktop_composer_fit_contract(_, 'UnrelatedReason')",
    "desktop_render_mutation_trap('UnrelatedTrap')",
    "desktop_roots_persistence('UnrelatedValidator')",
    "desktop_org_pitfall('UnrelatedPitfall')",
]


def readback_goals() -> str:
    conjunctions = [
        f"clause({head.format(index=index)}, true), C{index} == {expected}"
        for index, (head, expected) in enumerate(GROUND_FACTS)
    ]
    return "(" + ",".join(conjunctions) + ") -> halt(0) ; halt(1)"


def mismatch_goal() -> str:
    negations = [
        f"\\+ clause({probe}, true)" for probe in MISMATCH_PROBES
    ]
    return "(" + ",".join(negations) + ") -> halt(0) ; halt(1)"


def run_swipl(*arguments: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["swipl", "-f", "none", *arguments],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )


@pytest.mark.skipif(not KB_FILE.exists(), reason="desktop copilot kb missing")
def test_kb_file_loads_with_zero_syntax_errors():
    result = run_swipl("-s", str(KB_FILE), "-g", "halt", "-t", "halt")
    assert result.returncode == 0, result.stderr


@pytest.mark.skipif(not KB_FILE.exists(), reason="desktop copilot kb missing")
def test_kb_file_has_no_singleton_variables():
    scan = KB_FILE.parent / "desktop_copilot_ui_singletons_scan.pl"
    scan.write_text(SINGLETON_SCAN.replace("~a", str(KB_FILE)))
    try:
        result = run_swipl("-s", str(scan), "-g", "main", "-t", "halt")
    finally:
        scan.unlink(missing_ok=True)
    assert result.returncode == 0, result.stderr
    assert "SINGLETON" not in result.stdout, result.stdout


@pytest.mark.skipif(not KB_FILE.exists(), reason="desktop copilot kb missing")
def test_previously_variable_positions_read_back_as_quoted_atoms():
    result = run_swipl("-s", str(KB_FILE), "-g", readback_goals(), "-t", "halt")
    assert result.returncode == 0, (
        "the five repaired clauses do not read back as their intended "
        f"quoted atoms: {result.stderr}"
    )


@pytest.mark.skipif(not KB_FILE.exists(), reason="desktop copilot kb missing")
def test_repaired_clauses_no_longer_match_arbitrary_atoms():
    result = run_swipl("-s", str(KB_FILE), "-g", mismatch_goal(), "-t", "halt")
    assert result.returncode == 0, (
        "a clause still binds an unrelated atom where a capitalized "
        f"identifier should have been a quoted atom: {result.stderr}"
    )
