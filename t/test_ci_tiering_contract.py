"""Test tiering contract: push / nightly / release tiers.

The full battery (test-all.sh, 13 phases, thousands of integration
tests) must keep existing as the single ZARA-021 command and keep
gating releases, but it must NOT run four to five times per change.
The tiers:

- push (ci.yml, every push/PR): fast phases + pytest once, sharded
  across parallel jobs on the multi-slot runner;
- nightly (nightly.yml, scheduled): the heavy, environment-sensitive
  battery - hash-seed matrices, sandboxed suite re-run, packaged
  builds, microphone stacks, emulator evidence, formal gates;
- release (release.yml, v* tags): everything, as the final barrier.

Nothing is deleted: every tier-2 job moves off the push path intact,
and contract tests pin both the assignment and the invariants.
"""

from pathlib import Path
import re
import subprocess
import sys

import yaml
from yaml.constructor import SafeConstructor
from yaml.resolver import BaseResolver

ROOT = Path(__file__).resolve().parents[1]
CI = ROOT / ".github" / "workflows" / "ci.yml"
NIGHTLY = ROOT / ".github" / "workflows" / "nightly.yml"
SHARD = ROOT / "scripts" / "pytest-shard.py"
TEST_ALL = ROOT / "scripts" / "test-all.sh"
PUSH_GATE = ROOT / "scripts" / "test-fast.sh"


def _run_shard(*args: str) -> list[str]:
    result = subprocess.run(
        [sys.executable, str(SHARD), *args],
        capture_output=True,
        text=True,
        check=True,
    )
    return result.stdout.split()


def test_shard_script_partitions_suite_exactly() -> None:
    all_files = set(_run_shard("1", "0"))
    assert all_files, "the suite must contain pytest files"
    shards = [_run_shard("7", str(shard)) for shard in range(7)]
    union: set[str] = set()
    for shard in shards:
        assert not union & set(shard), "a test file must live in exactly one shard"
        union |= set(shard)
    assert union == all_files, "shards must cover the suite with no gaps"


def test_shard_script_is_deterministic() -> None:
    assert _run_shard("5", "2") == _run_shard("5", "2")
    assert len(_run_shard("5", "0")) > 0


def test_shard_script_rejects_bad_arguments() -> None:
    for args in (("7", "7"), ("0", "0"), ("3", "x"), (), ("3", "1", "extra")):
        result = subprocess.run(
            [sys.executable, str(SHARD), *args], capture_output=True, text=True
        )
        assert result.returncode != 0, f"must reject {args!r}"


def test_push_tier_keeps_the_full_battery_off_the_critical_path() -> None:
    workflow = CI.read_text(encoding="utf-8")
    for heavy_marker in (
        "deep-regression",
        "PYTHONHASHSEED",
        "nix flake check",
        "reactivecircus/android-emulator-runner",
        "shared-mic",
        "agentic-gate",
    ):
        assert heavy_marker not in workflow, (
            f"heavy gate {heavy_marker!r} must run nightly, not on every push"
        )


def test_nightly_workflow_carries_the_heavy_tier() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")
    assert "schedule:" in workflow and "cron:" in workflow
    assert "workflow_dispatch:" in workflow
    for heavy_marker in (
        "deep-regression",
        "flake-gates",
        "package-gates",
        "shared-mic",
        "android",
        "agentic-gate",
    ):
        assert f"\n  {heavy_marker}:" in workflow, (
            f"nightly must carry the {heavy_marker} job"
        )
    assert "/issues/383/comments" in workflow, (
        "nightly failures must reach the evidence issue"
    )


def test_workflow_yaml_has_no_duplicate_keys() -> None:
    # Forgejo's workflow parser rejects duplicate mapping keys and fails
    # the whole workflow with a synthetic job named after the commit
    # (run 393, 2026-12-01: deep-regression carried two env: blocks).
    # PyYAML's default loader silently keeps the last duplicate, so parse
    # strictly and pin the invariant across every workflow.
    problems = []

    class StrictLoader(yaml.SafeLoader):
        pass

    def construct_mapping(loader, node, deep=False):
        seen = set()
        for key_node, _ in node.value:
            key = loader.construct_object(key_node, deep=True)
            if key in seen:
                problems.append(
                    f"{node.start_mark.name}: duplicate key {key!r} "
                    f"near line {key_node.start_mark.line + 1}"
                )
            seen.add(key)
        return SafeConstructor.construct_mapping(loader, node, deep)

    StrictLoader.add_constructor(BaseResolver.DEFAULT_MAPPING_TAG, construct_mapping)
    for path in sorted((ROOT / ".github" / "workflows").glob("*.yml")):
        yaml.load(path.read_text(encoding="utf-8"), Loader=StrictLoader)
    assert not problems, (
        "duplicate YAML keys reject whole workflows on Forgejo:\n"
        + "\n".join(problems)
    )


def test_workflow_action_refs_are_portable() -> None:
    # GitHub Actions rejects full-URL uses outright ("Unable to resolve
    # action https:/github.com, repository not found" — github.com has
    # never accepted that form, actions/checkout#254), while Forgejo
    # resolves unqualified refs through actions.DEFAULT_ACTIONS_URL. CI
    # runs on BOTH platforms, so every uses: must be the unqualified
    # owner/action@ref form (run 46802638705, 2026-12-02: the
    # install-nix-action full URL insta-failed every GitHub job in
    # seconds; the Nov 29 tree with unqualified refs was green).
    offenders = []
    for path in sorted((ROOT / ".github" / "workflows").glob("*.yml")):
        for line_no, line in enumerate(
            path.read_text(encoding="utf-8").splitlines(), start=1
        ):
            stripped = line.strip()
            if stripped.startswith("uses:") and "https://" in stripped:
                offenders.append(f"{path.name}:{line_no}: {stripped}")
    assert not offenders, (
        "full-URL uses: refs insta-fail on GitHub Actions; use the "
        "unqualified owner/action@ref form:\n" + "\n".join(offenders)
    )


def test_heavy_workflows_share_one_runner_lock() -> None:
    # The 10-slot runner OOM-kills concurrent heavy jobs: runs 388/392/394
    # (2026-12-01) lost gradle daemons and pytest-spawned servers to
    # SIGKILL when several nix+pytest-grade workflows ran at once. ci.yml,
    # nightly.yml and android-latest.yml must therefore share ONE fixed
    # concurrency group so at most one of them executes at a time.
    for path in (CI, NIGHTLY, ROOT / ".github" / "workflows" / "android-latest.yml"):
        workflow = path.read_text(encoding="utf-8")
        assert "group: zara-gate" in workflow, (
            f"{path.name} must share the zara-gate runner lock"
        )


def test_pytest_shards_capped_against_runner_oom() -> None:
    # Six server-spawning shards at once OOM-killed each other (run 392):
    # the pytest matrix must cap its own parallelism.
    workflow = CI.read_text(encoding="utf-8")
    pytest_job = workflow.split("\n  pytest:", 1)[1].split("\n  integration-scripts:", 1)[0]
    assert "max-parallel: 2" in pytest_job


def test_nightly_chains_its_heavy_jobs() -> None:
    # Within a nightly run the needs-graph must keep the peak at ~2-3
    # pytest-grade jobs: package-gates queues behind flake-gates, and the
    # mic/android/formal gates follow the regressions.
    workflow = NIGHTLY.read_text(encoding="utf-8")
    package_job = workflow.split("\n  package-gates:", 1)[1].split("\n  deep-regression:", 1)[0]
    assert "needs: flake-gates" in package_job
    assert "needs: [deep-regression]" in workflow
    assert "needs: [shared-mic]" in workflow
    assert "needs: [android]" in workflow


def test_nightly_jobs_stay_under_the_runner_wall() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")
    timeouts = [int(v) for v in re.findall(r"timeout-minutes: (\d+)", workflow)]
    assert timeouts and max(timeouts) <= 175



def test_push_tier_shards_pytest_instead_of_running_it_monolithically() -> None:
    workflow = CI.read_text(encoding="utf-8")
    assert "pytest-shard.py" in workflow
    assert "strategy:" in workflow and "matrix:" in workflow


def test_fast_gate_script_is_a_strict_subset_of_test_all() -> None:
    fast = PUSH_GATE.read_text(encoding="utf-8")
    full = TEST_ALL.read_text(encoding="utf-8")
    phase_name = re.compile(r'^run_phase "([^"]+)"', re.M)
    fast_phases = set(phase_name.findall(fast))
    full_phases = set(phase_name.findall(full))
    assert fast_phases, "the fast gate must run real phases"
    assert fast_phases < full_phases, (
        "the fast gate must be a strict subset of the full battery"
    )
    assert "Pytest suite" not in fast_phases, (
        "pytest is sharded at the job level, not inside the fast gate"
    )
