"""KB atom-conformance gate for .prolog/kb/plugin_catalog.pl (#570).

Follow-up of #520 (desktop_copilot_ui.pl): unquoted capitalized identifiers
inside a Prolog clause parse as singleton variables, so the clause loads but
the fact it states is lost - it matches anything and reads back unground.
One clause here even fails the whole-file consult (missing comma). The file
must consult with zero singleton variables, every previously-variable
position must read back as the intended quoted atom, and the repaired
clauses must stop matching arbitrary atoms.
"""

from __future__ import annotations

import subprocess
import tempfile
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[1]
KB_FILE = REPO_ROOT / ".prolog" / "kb" / "plugin_catalog.pl"

pytestmark = pytest.mark.skipif(
    not KB_FILE.is_file(),
    reason="operator-private .prolog/kb/plugin_catalog.pl is untracked local state and absent",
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

READBACK_GOAL = (
    "("
    "plugin_catalog_wire_receipt('zara/runtime/commands.py', C0),"
    " C0 == 'PluginCatalogReceipt',"
    "plugin_catalog_wire_validator('zara/protocol.py', C1),"
    " C1 == '_validate_plugin_catalog_envelope',"
    "plugin_catalog_wire_android_decoder(_, C2),"
    " C2 == 'PluginCatalogWire',"
    "plugin_catalog_regression_rule(desktop_host_method, C3, C4),"
    " C3 == 'RuntimeHost.plugin_catalog(health=None)',"
    " C4 == returns_catalog_object"
    ") -> halt(0) ; halt(1)"
)

MISMATCH_PROBES = [
    "\\+ plugin_catalog_wire_receipt(_, 'UnrelatedReceipt')",
    "\\+ plugin_catalog_wire_validator(_, 'UnrelatedValidator')",
    "\\+ plugin_catalog_wire_android_decoder(_, 'UnrelatedDecoder')",
    "\\+ plugin_catalog_regression_rule(desktop_host_method, 'UnrelatedCall', _)",
    "\\+ plugin_catalog_regression_rule(_, _, unrelated_expectation)",
]


def mismatch_goal() -> str:
    conjunction = ",".join(MISMATCH_PROBES)
    return f"({conjunction}) -> halt(0) ; halt(1)"


def run_swipl(*arguments: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["swipl", "-f", "none", *arguments],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )


def test_kb_file_loads_with_zero_syntax_errors():
    result = run_swipl("-s", str(KB_FILE), "-g", "halt", "-t", "halt")
    assert result.returncode == 0, result.stderr
    assert not result.stderr, result.stderr


def test_kb_file_has_no_singleton_variables():
    with tempfile.TemporaryDirectory() as scratch:
        scan = Path(scratch) / "plugin_catalog_singletons_scan.pl"
        scan.write_text(SINGLETON_SCAN.replace("~a", str(KB_FILE)))
        result = run_swipl("-s", str(scan), "-g", "main", "-t", "halt")
    assert result.returncode == 0, result.stderr
    assert "SINGLETON" not in result.stdout, result.stdout


def test_previously_variable_positions_read_back_as_quoted_atoms():
    result = run_swipl("-s", str(KB_FILE), "-g", READBACK_GOAL, "-t", "halt")
    assert result.returncode == 0, (
        "the repaired clauses do not read back as their intended "
        f"quoted atoms: {result.stderr}"
    )


def test_repaired_clauses_no_longer_match_arbitrary_atoms():
    result = run_swipl("-s", str(KB_FILE), "-g", mismatch_goal(), "-t", "halt")
    assert result.returncode == 0, (
        "a clause still binds an unrelated atom where a capitalized "
        f"identifier should have been a quoted atom: {result.stderr}"
    )
