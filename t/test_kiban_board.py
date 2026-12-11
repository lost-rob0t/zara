"""CI gate: the internal kiban board and the forgejo issue mirror must agree.

The canonical board lives in ``.zara/kiban/board.pl``; the generated issue
mirror in ``.zara/kiban/issues.pl`` (rebuilt by
``.zara/plugins/kiban/import_issues.py`` from tea/gh, never hand-edited).
This gate fails while:

- the mirror drifts from its own provenance (counts, unique indexes);
- board cards collide, cite unknown ranks/columns, or reference closed
  issues;
- triage coverage is incomplete (every open issue must be carded exactly
  once);
- the bug-first selection contract breaks (``kiban_select_next/1``,
  ``kiban_select_bug/1``, ``kiban_bugs_first/1``);
- the committed rendered view (``kiban/BOARD.md``) drifts from a fresh
  deterministic render;
- ``kiban_init_into/2`` stops being idempotent.

Future agents: query this state through the prolog MCP server, never by
re-reading HTML from the remote tracker.
"""

from __future__ import annotations

import hashlib
import importlib.util
import shutil
import subprocess
from pathlib import Path

import pytest
from langchain_core.tools import BaseTool

from test_prolog_skills import get_engine

from zara.prolog_skills import PrologSkillRegistry

REPO_ROOT = Path(__file__).resolve().parents[1]
ISSUES = REPO_ROOT / ".zara" / "kiban" / "issues.pl"
BOARD = REPO_ROOT / ".zara" / "kiban" / "board.pl"
RENDER = REPO_ROOT / ".zara" / "plugins" / "kiban" / "render.pl"
BOARD_VIEW = REPO_ROOT / ".zara" / "kiban" / "BOARD.md"

CANONICAL_COLUMNS = [
    "triage",
    "update",
    "p0",
    "p1",
    "p2",
    "working",
    "validate",
    "finished",
]


def _swipl(goal: str, files: tuple[Path, ...] = (ISSUES, BOARD)) -> subprocess.CompletedProcess[str]:
    cmd = ["swipl", "-q"]
    for path in files:
        cmd += ["-s", path.as_posix()]
    cmd += ["-g", goal, "-t", "halt"]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=120, cwd=REPO_ROOT)


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestIssueMirror:
    def test_provenance_count_matches_facts(self) -> None:
        result = _swipl(
            "issues_synced(_Src, _Repo, _Stamp, Count), "
            "findall(I, kiban_issue(I, _, _, _), Issues), "
            "length(Issues, N), sort(Issues, Unique), length(Unique, N), "
            "( Count =:= N -> halt(0) ; "
            "format('provenance says ~w issues, file carries ~w~n', [Count, N]), halt(1) )"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_indexes_unique_and_states_valid(self) -> None:
        result = _swipl(
            "findall(I, kiban_issue(I, _, _, _), All), sort(All, Unique), "
            "length(All, N), length(Unique, N), "
            "forall(kiban_issue(_, S, _, _), member(S, [open, closed])), "
            "halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestBoardStructure:
    def test_canonical_columns_declared(self) -> None:
        result = _swipl(
            "forall(member(C, [" + ",".join(CANONICAL_COLUMNS) + "]), "
            "kiban_column(_, C, _)), "
            "findall(C, kiban_column(_, C, _), Cs), sort(Cs, UC), length(UC, 8), halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_cards_unique_wellranked_on_open_issues(self) -> None:
        result = _swipl(
            "findall(C-I-R, kiban_card(I, C, R, _), Cards), "
            "sort(Cards, Keyed), length(Cards, N), length(Keyed, N), "
            "forall(member(C-I-R, Cards), (kiban_column(_, C, _), integer(R), R >= 1, "
            "catch(kiban_issue(I, open, _, _), _, fail))), "
            "halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_ranks_contiguous_per_column(self) -> None:
        result = _swipl(
            "forall((kiban_column(_, C, _), findall(R, kiban_card(_, C, R, _), Rs), "
            "sort(Rs, Sorted), length(Sorted, N)), "
            "(N == 0 ; (numlist(1, N, Expected), Sorted == Expected))), halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_triage_coverage_complete(self) -> None:
        result = _swipl(
            "findall(I, kiban_issue(I, open, _, _), Open), length(Open, NOpen), "
            "findall(I, kiban_card(I, _, _, _), Carded0), sort(Carded0, Carded), "
            "length(Carded, NCarded), "
            "(   NOpen =:= NCarded, forall(member(I, Open), kiban_card(I, _, _, _)) "
            "->  halt(0) ; "
            "    findall(M, (kiban_issue(M, open, _, _), \\+ kiban_card(M, _, _, _)), Missing), "
            "    findall(E, (kiban_card(E, _, _, _), \\+ member(E, Open)), Extra), "
            "    format('uncarded open issues: ~w~ncarded but not open: ~w~n', [Missing, Extra]), "
            "    halt(1) )"
        )
        assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestBugFirstSelection:
    def test_bugs_first_returns_only_bugs_deterministically(self) -> None:
        result = _swipl(
            "findall(I, (kiban_current_card(I, C, _, _), kiban_backlog_column(C), kiban_is_bug(I)), Bugs), "
            "sort(Bugs, BugSet), "
            "kiban_bugs_first(Ordered), sort(Ordered, OSet), OSet == BugSet, "
            "kiban_bugs_first(Ordered2), Ordered2 == Ordered, "
            "(   Ordered == [] -> true "
            ";   nth1(1, Ordered, Head), kiban_select_bug(B), kiban_select_bug(B2), "
            "    B == B2, B == Head ), "
            "halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_select_next_deterministic(self) -> None:
        result = _swipl(
            "kiban_select_next(P1), kiban_select_next(P2), kiban_select_next(P3), "
            "P1 == P2, P2 == P3, "
            "(   kiban_order(working, []) -> "
            "        (   kiban_bugs_first([B|_]) -> P1 == B ; true ) "
            ";   true ), halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_select_next_skips_parked_columns(self) -> None:
        result = _swipl(
            "kiban_select_next(P), "
            "\\+ (kiban_current_card(P, C, _, _), member(C, [update, finished, validate])), halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestMoveReplaySemantics:
    """A recorded kiban_move/5 must change the effective board (PR #424 MAJOR-A).

    ``kiban_card/4`` is the authored board; the current position of a card is
    its authored position replayed through its append-only ``kiban_move/5``
    records. Selection, ordering, and the tools must read the effective view
    (``kiban_current_card/4``), never the raw authored facts.
    """

    def _copy_state(self, tmp_path: Path) -> tuple[Path, Path]:
        issues = tmp_path / "issues.pl"
        board = tmp_path / "board.pl"
        shutil.copyfile(ISSUES, issues)
        shutil.copyfile(BOARD, board)
        return issues, board

    def _bug_pick_and_column(self, files: tuple[Path, ...]) -> tuple[str, str]:
        probe = _swipl(
            "kiban_select_bug(B), kiban_card(B, C, _, _), format('~w ~w', [B, C]), halt(0)",
            files=files,
        )
        assert probe.returncode == 0, probe.stdout + probe.stderr
        pick, column = probe.stdout.split()
        return pick, column

    def test_appended_move_moves_card_and_selection(self, tmp_path: Path) -> None:
        issues, board = self._copy_state(tmp_path)
        pick, column = self._bug_pick_and_column((issues, board))
        assert pick != "none"
        with board.open("a", encoding="utf-8") as handle:
            handle.write(
                f"kiban_move('2026-12-08T00:00:01Z', {pick}, {column}, working, "
                f"'gate: move #{pick} to working').\n"
            )
        # The committed working column may already host in-progress cards
        # (e.g. the desktop chat batch); the replay contract is that the
        # appended move lands the pick IN working, removes it from its old
        # column, and selection resumes the effective working head — not
        # that working was empty beforehand.
        result = _swipl(
            f"kiban_order(working, Working), member({pick}, Working), "
            f"kiban_order({column}, Old), \\+ member({pick}, Old), "
            f"kiban_current_card({pick}, working, _, _), "
            f"kiban_select_next(P), kiban_first_of(working, H), P == H, "
            f"member(H, Working), halt(0)",
            files=(issues, board),
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_displaced_card_ranks_after_authored_cards(self, tmp_path: Path) -> None:
        issues, board = self._copy_state(tmp_path)
        pick, column = self._bug_pick_and_column((issues, board))
        assert column != "p2"
        with board.open("a", encoding="utf-8") as handle:
            handle.write(
                f"kiban_move('2026-12-08T00:00:01Z', {pick}, {column}, p2, "
                f"'gate: move #{pick} onto p2').\n"
            )
        result = _swipl(
            f"kiban_current_card({pick}, p2, Rank, _), "
            "findall(R, kiban_card(_, p2, R, _), Rs), length(Rs, Base), "
            "Rank is Base + 1, "
            f"kiban_order(p2, Ordered), last(Ordered, {pick}), halt(0)",
            files=(issues, board),
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_two_displaced_cards_rank_in_arrival_order(self, tmp_path: Path) -> None:
        issues, board = self._copy_state(tmp_path)
        probe = _swipl(
            "kiban_bugs_first([First, Second|_]), "
            "kiban_card(First, FirstCol, _, _), kiban_card(Second, SecondCol, _, _), "
            "format('~w ~w ~w ~w', [First, FirstCol, Second, SecondCol]), halt(0)",
            files=(issues, board),
        )
        assert probe.returncode == 0, probe.stdout + probe.stderr
        first, first_col, second, second_col = probe.stdout.split()
        with board.open("a", encoding="utf-8") as handle:
            handle.write(
                f"kiban_move('2026-12-08T00:00:01Z', {first}, {first_col}, finished, "
                f"'gate: move #{first} out').\n"
                f"kiban_move('2026-12-08T00:00:02Z', {second}, {second_col}, finished, "
                f"'gate: move #{second} out').\n"
            )
        result = _swipl(
            # Expected ranks derive from the documented replay rules directly:
            # authored cards in the target column first, then displaced peers
            # ordered by arrival count with the issue number breaking ties —
            # never assuming the probed bugs are the first pair displaced there.
            "findall(R-I, kiban_card(I, finished, R, _), APairs0), sort(APairs0, APairs), "
            "findall(A-I, (kiban_card(I, AI, _, _), AI \\== finished, "
            "              kiban_issue_moves(I, M), M \\== [], last(M, finished), "
            "              length(M, A)), DPairs0), "
            "sort(DPairs0, DPairs), length(APairs, Base), "
            f"member(AF-{first}, DPairs), nth1(PosF, DPairs, AF-{first}), RankF is Base + PosF, "
            f"member(AS-{second}, DPairs), nth1(PosS, DPairs, AS-{second}), RankS is Base + PosS, "
            f"kiban_current_card({first}, finished, GotF, _), GotF == RankF, "
            f"kiban_current_card({second}, finished, GotS, _), GotS == RankS, "
            "findall(I, member(_-I, APairs), AOrd), findall(I, member(_-I, DPairs), DOrd), "
            "append(AOrd, DOrd, Expected), "
            f"kiban_order(finished, Ordered), Ordered == Expected, halt(0)",
            files=(issues, board),
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_move_back_to_authored_column_restores_authored_rank(self, tmp_path: Path) -> None:
        issues, board = self._copy_state(tmp_path)
        probe = _swipl(
            "kiban_card(I, p2, R, _), format('~w ~w', [I, R]), halt(0)",
        )
        assert probe.returncode == 0, probe.stdout + probe.stderr
        issue, rank = probe.stdout.split()
        with board.open("a", encoding="utf-8") as handle:
            handle.write(
                f"kiban_move('2026-12-08T00:00:01Z', {issue}, p2, working, 'gate: out').\n"
                f"kiban_move('2026-12-08T00:00:02Z', {issue}, working, p2, 'gate: back').\n"
            )
        result = _swipl(
            f"kiban_current_card({issue}, p2, {rank}, _), halt(0)",
            files=(issues, board),
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_initial_annotation_moves_stay_on_authored_cards(self) -> None:
        # The two initial uncategorized->p1 records annotate cards already
        # authored in p1: replay must keep their authored positions.
        result = _swipl(
            "kiban_current_card(417, p1, 1, _), kiban_current_card(418, p1, 2, _), halt(0)",
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_plugin_reports_effective_column(
        self, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
    ) -> None:
        plugin_init = REPO_ROOT / ".zara" / "plugins" / "kiban" / "__init__.py"
        assert plugin_init.is_file(), "kiban plugin entry missing"
        spec = importlib.util.spec_from_file_location("kiban_plugin_replay_test", plugin_init)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        from zara.prolog_engine import PrologEngine

        issues, board = self._copy_state(tmp_path)
        pick, column = self._bug_pick_and_column((issues, board))
        with board.open("a", encoding="utf-8") as handle:
            handle.write(
                f"kiban_move('2026-12-08T00:00:01Z', {pick}, {column}, working, "
                f"'gate: move #{pick} to working').\n"
            )
        monkeypatch.setattr(module, "ISSUES_PATH", issues)
        monkeypatch.setattr(module, "BOARD_PATH", board)
        engine = PrologEngine()
        report = module.KibanNextTool(engine=engine).invoke({})
        assert "[working" in report, report
        assert f"[{column}" not in report.split("reason:")[0], report


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestMirrorPredicateNamespacing:
    """The generated mirror must not collide with the backlog (PR #424 MAJOR-C).

    ``planning/backlog.pl`` owns ``forgejo_issue/2`` (migrated-id mapping).
    The kiban mirror therefore uses ``kiban_issue/4`` — same numbers, no
    shared functor.
    """

    def test_mirror_defines_kiban_issue_not_forgejo_issue_4(self) -> None:
        result = _swipl(
            "kiban_issue(418, open, _, _), "
            "\\+ current_predicate(forgejo_issue/4), halt(0)"
        )
        assert result.returncode == 0, result.stdout + result.stderr

    def test_coexists_with_backlog_forgejo_issue_2(self) -> None:
        backlog = REPO_ROOT / "planning" / "backlog.pl"
        if not backlog.is_file():
            pytest.skip("planning/backlog.pl missing")
        result = _swipl(
            "forgejo_issue(399, 127), "  # backlog migrated-id mapping survives
            "kiban_issue(399, open, _, _), "  # kiban mirror resolves the same issue
            "\\+ current_predicate(forgejo_issue/4), halt(0)",
            files=(backlog, ISSUES, BOARD),
        )
        assert result.returncode == 0, result.stdout + result.stderr


@pytest.mark.skipif(not ISSUES.exists(), reason="issue mirror missing")
@pytest.mark.skipif(not BOARD.exists(), reason="kiban board missing")
class TestInitAndRender:
    def test_kiban_init_into_is_idempotent(self, tmp_path: Path) -> None:
        target = tmp_path / "kb"
        first = _swipl(
            f"kiban_init_into('{target.as_posix()}'), halt(0)",
            files=(BOARD,),
        )
        assert first.returncode == 0, first.stdout + first.stderr
        created = target / "kiban_board.pl"
        assert created.is_file(), "init did not create the board file"
        digest_one = hashlib.sha256(created.read_bytes()).hexdigest()
        body = created.read_text(encoding="utf-8")
        assert body.count("kiban_column(") == 8, "skeleton must seed the 8 canonical columns"

        second = _swipl(
            f"kiban_init_into('{target.as_posix()}'), halt(0)",
            files=(BOARD,),
        )
        assert second.returncode == 0, second.stdout + second.stderr
        digest_two = hashlib.sha256(created.read_bytes()).hexdigest()
        assert digest_one == digest_two, "init must not rewrite an existing board"

    def test_render_is_deterministic(self) -> None:
        assert RENDER.is_file(), "renderer script missing"
        runs = [
            subprocess.run(
                ["swipl", "-q", RENDER.as_posix()],
                capture_output=True,
                text=True,
                timeout=120,
                cwd=REPO_ROOT,
            )
            for _ in range(2)
        ]
        for run in runs:
            assert run.returncode == 0, run.stdout + run.stderr
        assert runs[0].stdout == runs[1].stdout, "renderer output is not deterministic"
        assert "Next (bug-first)" in runs[0].stdout
        for column in CANONICAL_COLUMNS:
            assert column in runs[0].stdout, f"rendered board misses column {column}"

    def test_committed_view_matches_render(self) -> None:
        assert BOARD_VIEW.is_file(), ".zara/kiban/BOARD.md missing; run the renderer"
        fresh = subprocess.run(
            ["swipl", "-q", RENDER.as_posix()],
            capture_output=True,
            text=True,
            timeout=120,
            cwd=REPO_ROOT,
        )
        assert fresh.returncode == 0, fresh.stdout + fresh.stderr
        committed = BOARD_VIEW.read_text(encoding="utf-8")
        assert committed == fresh.stdout, ".zara/kiban/BOARD.md drifted; re-run .zara/plugins/kiban/render.pl"


@pytest.mark.skipif(not (REPO_ROOT / ".zara" / "skills" / "kiban").is_dir(), reason="runtime skill not installed")
class TestRuntimeSkillWiring:
    def test_kiban_runtime_skills_register(self) -> None:
        engine = get_engine()
        roots = [REPO_ROOT / ".zara" / "skills"]
        registry = PrologSkillRegistry(engine, roots, repo_root=REPO_ROOT)
        names = {descriptor.name for descriptor in registry.catalog()}
        assert {"kiban", "kiban_next", "kiban_init", "kiban_status"} <= names

    def test_runtime_init_creates_board(self, tmp_path: Path) -> None:
        engine = get_engine()
        roots = [REPO_ROOT / ".zara" / "skills"]
        registry = PrologSkillRegistry(engine, roots, repo_root=REPO_ROOT)
        report = registry.invoke("kiban_init", {"repo": str(tmp_path)})
        created = tmp_path / ".zara" / "kiban" / "board.pl"
        assert created.is_file(), report
        assert "kiban_column(" in created.read_text(encoding="utf-8")
        before = created.read_bytes()
        again = registry.invoke("kiban_init", {"repo": str(tmp_path)})
        assert "exists" in again
        assert created.read_bytes() == before


class TestKibanPlugin:
    def test_plugin_registers_langchain_tools(self) -> None:
        plugin_init = REPO_ROOT / ".zara" / "plugins" / "kiban" / "__init__.py"
        assert plugin_init.is_file(), "kiban plugin entry missing"
        spec = importlib.util.spec_from_file_location("kiban_plugin_under_test", plugin_init)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        tools = module.register_tools(None)  # loader contract: callable without engine
        names = {tool.name for tool in tools}
        assert {"kiban_next", "kiban_status", "kiban_init"} <= names
        assert all(isinstance(tool, BaseTool) for tool in tools)

    def test_kiban_init_requires_approval_and_reads_stay_open(self) -> None:
        plugin_init = REPO_ROOT / ".zara" / "plugins" / "kiban" / "__init__.py"
        assert plugin_init.is_file(), "kiban plugin entry missing"
        spec = importlib.util.spec_from_file_location("kiban_plugin_approval_test", plugin_init)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        tools = {tool.name: tool for tool in module.register_tools(None)}
        # kiban_init creates/force-overwrites board.pl — the write path needs
        # canonical approval; kiban_next/kiban_status are read-only.
        assert (tools["kiban_init"].metadata or {}).get("zara_requires_approval") is True
        assert not (tools["kiban_next"].metadata or {}).get("zara_requires_approval", False)
        assert not (tools["kiban_status"].metadata or {}).get("zara_requires_approval", False)


if __name__ == "__main__":
    pytest.main([__file__])
