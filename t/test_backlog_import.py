import re
import subprocess
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parent.parent
SCRIPT = REPO / "scripts" / "import-backlog.py"
BACKLOG_FILE = REPO / "planning" / "backlog.pl"

sys.path.insert(0, str(SCRIPT.parent))

import importlib.util

spec = importlib.util.spec_from_file_location("import_backlog", SCRIPT)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def test_parse_depends_extracts_issue_ids():
    body = "Parent: #152\nDepends on: #171, #156\nDepends on: #133\n"
    assert mod.parse_depends(body) == [171, 156, 133]


def test_parse_depends_handles_integrates_and_prose():
    body = (
        "Integrates with: #132, #133, #134, #150, #151, #152, #159, #170-#179\n"
        "Some prose mentioning #999 casually but not as a dependency.\n"
        "Depends on: #122\n"
    )
    assert mod.parse_depends(body) == [122]


def test_parse_depends_empty_body():
    assert mod.parse_depends("") == []
    assert mod.parse_depends(None) == []


def test_parse_parent_single_epic():
    assert mod.parse_parent("Parent: #152\nDepends on: #170") == 152
    assert mod.parse_parent("no parent here") is None


def test_parse_priority_from_title_prefix():
    assert mod.parse_priority("P0 — Daemon release gate") == 0
    assert mod.parse_priority("P1 — wire transcript normalization") == 1
    assert mod.parse_priority("P2 — add the in-repo Android project skeleton") == 2
    assert mod.parse_priority("no prefix here") is None
    assert mod.parse_priority("P4 — future") is None
    assert mod.parse_priority("[P2] ZARA-028 — Stream phrase-sized TTS") == 2
    assert mod.parse_priority("[P0] release gate — prove Zara daemon") == 0


def test_render_backlog_deterministic_and_complete():
    issues = [
        mod.GhIssue(171, 2, "P2 — add the in-repo Android project skeleton", "Parent: #152", True),
        mod.GhIssue(170, 2, "P2 — RAGE Android Prolog/ZeroMQ/NDK/WASM feasibility bakeoff and architecture decision", "Parent: #152\nDepends on: #133", True),
        mod.GhIssue(172, 2, "P2 — extract and prove a portable shared Prolog semantic core", "Parent: #152\nDepends on: #171, #156", False),
        mod.GhIssue(133, None, "old closed issue", "", True),
        mod.GhIssue(156, 1, "P1 — Prolog IntentFrame adaptation + corpus", "Parent: #150\nDepends on: #155", False),
        mod.GhIssue(155, 1, "P1 — Typed slots + clarification dialogue", "Parent: #150\nDepends on: #154", False),
        mod.GhIssue(154, 1, "P1 — RAGE research the post-client-split semantic intent architecture and freeze an IntentFrame contract", "Parent: #150\nDepends on: #133", False),
        mod.GhIssue(152, None, "EPIC — Android client", "", False),
        mod.GhIssue(150, 1, "EPIC — semantic intents", "", False),
    ]
    phases = ["phase(7, [170, 171, 172]).", "phase(5, [154, 155, 156])."]
    out = mod.render_backlog(issues, phases, "2026-08-30")

    assert "closed(133). closed(170). closed(171)." in out
    assert "issue(172, p2, open," in out
    assert 'idea_issue(152, "EPIC — Android client").' in out
    assert "depends_on(172, 171)." in out
    assert "depends_on(172, 156)." in out
    assert "epic_children(152, [170,171,172])." in out
    assert "epic_children(150, [154,155,156])." in out
    assert "master_last_merge(2026-08-30)." in out
    assert "phase(7, [170, 171, 172])." in out
    assert out.endswith("\n")
    assert out == mod.render_backlog(list(reversed(issues)), list(reversed(phases)), "2026-08-30")


def _phase_facts(text: str) -> dict[int, list[int]]:
    phases = {}
    for line in text.splitlines():
        code = line.split("%", 1)[0].strip()
        match = re.fullmatch(r"phase\((\d+),\s*\[([^\]]*)\]\)\.", code)
        if match:
            phases[int(match.group(1))] = [int(m) for m in re.findall(r"\d+", match.group(2))]
    return phases


def test_backlog_phase_facts_survive_line_comments():
    text = BACKLOG_FILE.read_text()
    phases = _phase_facts(text)
    mentioned = {int(m) for m in re.findall(r"phase\((\d+),", text)}
    assert mentioned <= set(phases), "phase(N, ...) appears in the file but is not a parsable fact"
    assert phases[3] == [124, 216, 217, 218, 219, 220, 122]


def test_backlog_file_phase3_is_queryable_in_prolog():
    proc = subprocess.run(
        ["swipl", "-q", "-s", "planning/backlog.pl",
         "-g", "(phase(3, L) -> format(\"~w~n\", [L]) ; halt(1)), halt",
         "-t", "halt(1)"],
        capture_output=True, text=True, cwd=REPO, timeout=60,
    )
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout.strip() == "[124,216,217,218,219,220,122]"


def test_render_backlog_loads_in_prolog():
    issues = [
        mod.GhIssue(171, 2, "P2 — skeleton", "", False),
        mod.GhIssue(170, 2, "P2 — bakeoff", "Depends on: #133", False),
        mod.GhIssue(172, 2, "P2 — core", "Parent: #152\nDepends on: #171, #156", False),
        mod.GhIssue(156, 1, "P1 — adaptation", "Depends on: #155", False),
        mod.GhIssue(133, None, "closed", "", True),
    ]
    out = mod.render_backlog(issues, ["phase(7, [170, 171, 172])."], "2026-08-30")
    tmp = REPO / "t" / ".backlog-render-check.pl"
    tmp.write_text(out)
    try:
        proc = subprocess.run(
            ["swipl", "-q", "-g", "consult('t/.backlog-render-check.pl'), "
             "(blockers(172, Bs) -> format(\"~w\", [Bs]) ; write(none)), halt",
             "-t", "halt(1)"],
            capture_output=True, text=True, cwd=REPO, timeout=60,
        )
        assert proc.returncode == 0, proc.stderr
        assert "156" in proc.stdout
    finally:
        tmp.unlink(missing_ok=True)


def test_default_repo_is_forgejo():
    assert mod.DEFAULT_REPO == "nsaspy/zara"
    assert mod.FORGEJO_URL == "https://git.starintel.actor"


def test_forgejo_null_pull_request_is_not_a_pr():
    assert not mod.is_pull_request({"number": 122, "pull_request": None})
    assert mod.is_pull_request({"number": 419, "pull_request": {"merged": False}})
    assert not mod.is_pull_request({"number": 1})


def test_render_backlog_header_is_forgejo_primary():
    out = mod.render_backlog([], [], "2026-12-08")
    assert "Forgejo issues remain authoritative" in out
    assert "GitHub issues remain authoritative" not in out


def test_parse_edges_reads_preserved_lines():
    assert mod.parse_edges(
        ["depends_on(134, 31).", "depends_on(169,134).", "% not an edge"]
    ) == [(134, 31), (169, 134)]


def test_parse_forgejo_mapping_reads_preserved_facts():
    assert mod.parse_forgejo_mapping(
        ["forgejo_issue(400, 29).", "forgejo_issue(403,134).", "% prose"]
    ) == {400: 29, 403: 134}


def test_translate_numbers_maps_canonical_and_drops_stale_twins():
    fetched = [
        mod.GhIssue(29, 2, "stale twin of ZARA-028", "", False),
        mod.GhIssue(400, 2, "[P2] ZARA-028 — canonical", "", False),
        mod.GhIssue(122, 0, "P0 — unnumbered native issue", "", False),
    ]
    translated = mod.translate_numbers(fetched, {400: 29})
    assert [i.number for i in translated] == [29, 122]
    assert translated[0].title == "[P2] ZARA-028 — canonical"


def test_render_backlog_keeps_forgejo_facts_and_preserved_edges():
    issues = [
        mod.GhIssue(31, 2, "P2 — duplex gate", "", False),
        mod.GhIssue(134, 0, "P0 — release gate", "", False),
    ]
    out = mod.render_backlog(
        issues, ["phase(1, [134])."], "2026-12-08",
        forgejo_issues=["forgejo_issue(403, 134).", "forgejo_issue(402, 31)."],
        preserved_edges=[(134, 31), (169, 134)],
    )
    assert "forgejo_issue(402, 31)." in out
    assert "forgejo_issue(403, 134)." in out
    assert "depends_on(134, 31)." in out
    assert "depends_on(169, 134)." in out


def test_render_backlog_dedups_body_and_preserved_edges():
    issues = [
        mod.GhIssue(31, 2, "P2 — duplex gate", "", False),
        mod.GhIssue(134, 0, "P0 — release gate", "Depends on: #31", False),
    ]
    out = mod.render_backlog(issues, [], "2026-12-08", preserved_edges=[(134, 31)])
    assert out.count("depends_on(134, 31).") == 1
