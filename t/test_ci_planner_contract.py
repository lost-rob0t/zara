"""Contract: the Prolog planner decides which CI gates a change requires.

Provenance: Forgejo run 497 (PR 419, head db4b3a39) spent the whole
zara-gate lock slot on a KB-only commit (+10 lines in
.prolog/kb/agent_tool_domains.pl) by re-running fast-gates, all six
pytest shards and the security-script battery.

The policy lives in kb/ci_policy.pl (facts), the planning logic in
modules/ci_planner.pl (pure logic). The plan job in
.github/workflows/ci.yml consults the planner through the same swipl
invocation used here, falls closed to the full battery when the planner
cannot answer, and gates every other job on its outputs. Tiering is a
workflow concern: the planner always answers for a merge, and ci.yml
runs the pytest shards and the security-script battery only on master
pushes (agents run the full battery pre-push via the hook).

The planner protocol (swipl exit codes and ``row(Key, Bool)`` output
lines) is pinned here because the workflow's fail-closed fallback
depends on it.
"""

from __future__ import annotations

import re
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
POLICY = ROOT / "kb" / "ci_policy.pl"
PLANNER = ROOT / "modules" / "ci_planner.pl"
CI = ROOT / ".github" / "workflows" / "ci.yml"
GATES_SCRIPT = ROOT / "scripts" / "test-prolog-gates.sh"
PHASES = ROOT / "scripts" / "phases.sh"

GATE_KEYS = ("fast_gates", "prolog_gates", "python_suite", "security_scripts")

# A python-surface change runs the full battery; the focused prolog tests
# live inside the shards, so a separate prolog job would be redundant.
FULL_BATTERY = {
    "fast_gates": "true",
    "prolog_gates": "false",
    "python_suite": "true",
    "security_scripts": "true",
}
# Unknown surfaces and empty change sets fail closed to every gate.
ALL_GATES = {key: "true" for key in GATE_KEYS}
NO_GATES = {key: "false" for key in GATE_KEYS}


def _swipl(goal: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["swipl", "-q", "-s", str(PLANNER.relative_to(ROOT)), "-g", goal, "-t", "halt(1)"],
        capture_output=True,
        text=True,
        cwd=ROOT,
    )


def _plan(paths: list[str]) -> dict[str, str]:
    """Run the planner exactly the way the ci.yml plan job does."""
    with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False) as handle:
        handle.write("".join(f"{path}\n" for path in paths))
        paths_file = handle.name
    goal = (
        f"catch((ci_plan_from_file('{paths_file}', Rows), "
        "forall(member(row(K, V), Rows), format('~w=~w~n', [K, V]))), "
        "E, (print_message(error, E), halt(1))), halt(0)"
    )
    result = _swipl(goal)
    assert result.returncode == 0, f"planner failed: {result.stdout}\n{result.stderr}"
    rows: dict[str, str] = {}
    for line in result.stdout.splitlines():
        key, sep, value = line.partition("=")
        assert sep == "=", f"unparseable planner line: {line!r}"
        rows[key] = value
    assert set(rows) == set(GATE_KEYS), f"planner answered {sorted(rows)}"
    assert set(rows.values()) <= {"true", "false"}, f"planner answered {rows}"
    return rows


def _domain(path: str) -> str:
    goal = (
        f"catch((path_domain('{path}', D), format('~w~n', [D])), "
        "E, (print_message(error, E), halt(1))), halt(0)"
    )
    result = _swipl(goal)
    assert result.returncode == 0, f"classification failed: {result.stdout}\n{result.stderr}"
    return result.stdout.strip()


def _workflow_text() -> str:
    return CI.read_text(encoding="utf-8")


def _job(workflow: str, name: str) -> str:
    """The YAML text of one top-level job block."""
    marker = f"\n  {name}:\n"
    start = workflow.index(marker)
    rest = workflow[start + len(marker):]
    nxt = re.search(r"\n  [A-Za-z][\w-]*:\n", rest)
    body = rest[: nxt.start()] if nxt else rest
    return workflow[start: start + len(marker)] + body


# --- Planner behavior ---------------------------------------------------------


def test_kb_only_change_skips_the_python_suite() -> None:
    assert _plan([".prolog/kb/agent_tool_domains.pl"]) == {
        "fast_gates": "false",
        "prolog_gates": "true",
        "python_suite": "false",
        "security_scripts": "false",
    }


def test_zara_config_only_change_skips_the_python_suite() -> None:
    assert _plan([".zara/experts/ci/pack/pack.pl", "skills/foo/SKILL.md"]) == {
        "fast_gates": "false",
        "prolog_gates": "true",
        "python_suite": "false",
        "security_scripts": "false",
    }


def test_kb_facts_only_change_skips_the_python_suite() -> None:
    assert _plan(["kb/intents.pl"]) == {
        "fast_gates": "false",
        "prolog_gates": "true",
        "python_suite": "false",
        "security_scripts": "false",
    }


def test_prolog_runtime_change_runs_prolog_gates_only() -> None:
    assert _plan(["modules/intent_resolver.pl", "main.pl"]) == {
        "fast_gates": "false",
        "prolog_gates": "true",
        "python_suite": "false",
        "security_scripts": "false",
    }


def test_python_runtime_change_requires_the_full_battery() -> None:
    assert _plan(["zara/agent/tools/builtin_tools.py"]) == FULL_BATTERY


def test_test_change_requires_the_full_battery() -> None:
    assert _plan(["t/test_server.py"]) == FULL_BATTERY


def test_tooling_and_packaging_changes_require_the_full_battery() -> None:
    assert _plan(["scripts/pytest-shard.py"]) == FULL_BATTERY
    assert _plan(["flake.nix"]) == FULL_BATTERY
    assert _plan(["setup.py", "MANIFEST.in"]) == FULL_BATTERY


def test_ci_infra_change_requires_the_full_battery() -> None:
    assert _plan([".github/workflows/ci.yml"]) == FULL_BATTERY


def test_docs_only_change_requires_no_gate_job() -> None:
    assert _plan(["wiki/ci-test-tiering.org", "CHANGELOG.md", "rage/500-note.org"]) == NO_GATES


def test_mixed_kb_and_python_change_requires_the_full_battery() -> None:
    assert _plan(["kb/intents.pl", "zara/wake.py"]) == {
        "fast_gates": "true",
        "prolog_gates": "true",
        "python_suite": "true",
        "security_scripts": "true",
    }


def test_unknown_surface_fails_closed() -> None:
    assert _plan(["weird/thing.bin", ".env"]) == ALL_GATES


def test_empty_changeset_fails_closed() -> None:
    assert _plan([]) == ALL_GATES


def test_planner_is_deterministic() -> None:
    paths = ["kb/intents.pl", "zara/wake.py", "wiki/x.org"]
    assert _plan(paths) == _plan(paths)


def test_planner_reads_blank_lines_and_answers_totality() -> None:
    with tempfile.NamedTemporaryFile("w", suffix=".txt", delete=False) as handle:
        handle.write("\n\nkb/intents.pl\n\n")
        paths_file = handle.name
    result = subprocess.run(
        ["swipl", "-q", "-s", "modules/ci_planner.pl", "-g",
         f"ci_plan_from_file('{paths_file}', Rows), format('~w~n', [Rows]), halt(0)",
         "-t", "halt(1)"],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert result.returncode == 0, result.stderr
    assert "row(python_suite,false)" in result.stdout.replace(" ", "")


def test_goal_surfaces_classify_as_knowledge_domains() -> None:
    assert _domain(".prolog/kb/agent_tool_domains.pl") == "prolog_memory"
    assert _domain(".zara/experts/ci/pack/pack.pl") == "zara_config"
    assert _domain("kb/intents.pl") == "prolog_kb"
    assert _domain("modules/ci_planner.pl") == "prolog_runtime"
    assert _domain("wiki/ci-test-tiering.org") == "docs"


def test_planner_survives_a_missing_paths_file_by_throwing() -> None:
    goal = "catch(ci_plan_from_file('/nonexistent/paths.txt', _), _, halt(7)), halt(0)"
    result = _swipl(goal)
    assert result.returncode == 7, (
        "the planner must throw on a missing paths file so the workflow "
        "fallback engages"
    )


def test_policy_has_no_gate_facts_for_docs() -> None:
    policy = POLICY.read_text(encoding="utf-8")
    for line in policy.splitlines():
        fact = line.strip()
        if fact.startswith("ci_gate(docs"):
            raise AssertionError(f"docs must require no gates: {fact}")


# --- Workflow contract --------------------------------------------------------


def test_ci_defines_the_plan_job_with_gate_outputs() -> None:
    plan = _job(CI.read_text(encoding="utf-8"), "plan")
    for key in GATE_KEYS:
        assert f"{key}: ${{{{ steps.plan.outputs.{key} }}}}" in plan
    assert "summary:" in plan


def test_every_artifact_referencing_job_defines_the_artifact_dir_env() -> None:
    """$ARTIFACT_DIR must exist wherever a step uses it (run 586).

    The plan job's preinstall steps reference $ARTIFACT_DIR under
    ``set -euo pipefail``; with no job-level env the shell dies on the
    first use with ``ARTIFACT_DIR: unbound variable`` in seconds
    (Forgejo run 586, job 18088).
    """

    import yaml

    jobs = yaml.safe_load(CI.read_text(encoding="utf-8"))["jobs"]
    for job_name, job in jobs.items():
        uses_artifact_dir = any(
            "$ARTIFACT_DIR" in str(step.get("run") or "")
            for step in job.get("steps") or []
        )
        if not uses_artifact_dir:
            continue
        env = job.get("env") or {}
        assert env.get("ARTIFACT_DIR") == "${{ github.workspace }}/artifacts", (
            f"{job_name} references $ARTIFACT_DIR in its steps but does not "
            "define the job-level env ARTIFACT_DIR: "
            "${{ github.workspace }}/artifacts"
        )


def test_plan_job_is_fail_closed_without_nix() -> None:
    plan = _job(CI.read_text(encoding="utf-8"), "plan")
    assert "planner-fallback-full-battery" in plan, (
        "the plan job must fall closed to the full battery when the "
        "planner cannot answer"
    )
    for key in GATE_KEYS:
        assert f"{key}=true" in plan
    assert "install-nix-portable" not in plan and "nix develop" not in plan, (
        "the plan job runs the planner, not tests: it must stay off nix"
    )
    assert "swi-prolog" in plan


def test_plan_job_carries_the_whitespace_gate() -> None:
    plan = _job(CI.read_text(encoding="utf-8"), "plan")
    fast = _job(CI.read_text(encoding="utf-8"), "fast-gates")
    assert "git diff --check" in plan
    assert "git diff --check" in fast


def test_gate_jobs_are_planned_and_heavy_tier_is_merge_only() -> None:
    workflow = _workflow_text()
    fast = _job(workflow, "fast-gates")
    prolog = _job(workflow, "prolog-gates")
    pytest_job = _job(workflow, "pytest")
    security = _job(workflow, "integration-scripts")

    assert "needs: plan" in fast
    assert "needs.plan.outputs.fast_gates == 'true'" in fast
    assert "needs: plan" in prolog
    assert "needs.plan.outputs.prolog_gates == 'true'" in prolog
    assert "needs: plan" in pytest_job
    assert "needs.plan.outputs.python_suite == 'true'" in pytest_job
    assert "needs: plan" in security
    assert "needs.plan.outputs.security_scripts == 'true'" in security

    merge_only = "github.event_name == 'push' && github.ref == 'refs/heads/master'"
    assert merge_only in pytest_job, "the pytest shards must run only at merge"
    assert merge_only in security, "the security battery must run only at merge"
    assert merge_only not in fast and merge_only not in prolog


def test_every_test_job_stays_on_nix() -> None:
    workflow = _workflow_text()
    for name in ("fast-gates", "prolog-gates", "pytest", "integration-scripts"):
        assert "install-nix-portable.sh" in _job(workflow, name), (
            f"{name} must run its tests inside nix develop"
        )


def test_prolog_gates_job_reuses_the_phase_library() -> None:
    script = GATES_SCRIPT.read_text(encoding="utf-8")
    assert 'source "$(dirname "${BASH_SOURCE[0]}")/phases.sh"' in script
    assert 'run_phase "Prolog module load" phase_prolog_load' in script
    assert 'run_phase "Prolog resolver corpus" phase_resolver_corpus' in script
    assert 'run_phase "Planner and prolog contract tests" phase_ci_planner_contract' in script
    assert "gate_summary" in script

    phases = PHASES.read_text(encoding="utf-8")
    assert "phase_ci_planner_contract()" in phases
    assert "t/test_prolog_todo_contract.py" in phases
    assert "t/test_ci_planner_contract.py" in phases

    workflow = CI.read_text(encoding="utf-8")
    prolog = _job(workflow, "prolog-gates")
    assert "scripts/test-prolog-gates.sh" in prolog


def test_prolog_gates_job_reports_failures_to_the_evidence_issue() -> None:
    prolog = _job(CI.read_text(encoding="utf-8"), "prolog-gates")
    assert "/issues/383/comments" in prolog, (
        "forgejo v17 has no job-log API: the comment channel is the only "
        "machine-readable failure evidence"
    )


def test_workflows_still_parse_strictly() -> None:
    result = subprocess.run(
        ["python", "-c", (
            "import sys; sys.path.insert(0, 't'); "
            "from test_ci_tiering_contract import test_workflow_yaml_has_no_duplicate_keys; "
            "test_workflow_yaml_has_no_duplicate_keys()"
        )],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert result.returncode == 0, result.stderr
