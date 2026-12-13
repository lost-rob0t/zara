"""Nightly flake-gate memory contract.

The nightly "flake + formal gates" job runs ``nix flake check`` inside
the Forgejo runner's per-job memory budget. The runner caps each job
container (a hard 2 GiB cgroup was measured in run 425) and
``scripts/install-nix-portable.sh`` sets ``max-jobs = auto``, so an
unbounded flake check builds roughly ten derivations at once. At head
0f9f0e90 (nightly run 665) that OOM-killed the monolithic pytest check
(exit 137 at 59% of the suite). Two distinct, independently verified
failure modes are pinned here:

- flake-gates OOM (concurrency-driven): with ``max-jobs = auto`` the
  container hosted ~10 builders and the fattest - the whole suite in
  one process - was SIGKILLed at 59%, while the six-way ci.yml shard
  execution passed on the same runner the same day (run 670). The
  monolithic suite does fit solo (deep-regression passed both hash
  seeds in the same run; ~1.7 GiB peak measured locally) but leaves no
  headroom for even one concurrent builder, so the flake carries the
  suite as six sharded checks and the nightly bounds the flake check
  to one builder at a time (``--max-jobs 1``).
- artifact reachability: the same run's deep-regression job passed the
  whole suite at both hash seeds and still failed, because ``tee``
  could not create ``$ARTIFACT_DIR/deep-regression.log`` under
  ``pipefail``. Every tee into ``$ARTIFACT_DIR`` must be preceded by
  its ``mkdir`` in the same step.

The contract, so the nightly flake gate survives the runner without
losing any regression coverage:

- flake.nix carries the suite as six pytest shard checks that exactly
  partition ``t/test_*.py`` the same way ``scripts/pytest-shard.py``
  partitions it for the ci.yml matrix;
- no check derivation runs the bare suite in a single process;
- the nightly flake-gates step bounds nix to one builder at a time
  (``--max-jobs 1``), still runs the whole check surface after the
  formal AGENTIC-15 verification, and creates its artifact directory
  before teeing the log so the failure report can quote the output.
"""

from pathlib import Path
import subprocess
import sys

import yaml

ROOT = Path(__file__).resolve().parents[1]
FLAKE = (ROOT / "flake.nix").read_text()
NIGHTLY = yaml.safe_load(
    (ROOT / ".github" / "workflows" / "nightly.yml").read_text(encoding="utf-8")
)
SHARD = ROOT / "scripts" / "pytest-shard.py"
SUITE_TOTAL = 6


def _script_shard(index: int) -> list[str]:
    result = subprocess.run(
        [sys.executable, str(SHARD), str(SUITE_TOTAL), str(index)],
        capture_output=True,
        text=True,
        check=True,
    )
    return sorted(result.stdout.split())


def _suite_files() -> list[str]:
    return sorted(path.name for path in (ROOT / "t").glob("test_*.py"))


def _flake_gate_steps() -> list[dict]:
    return NIGHTLY["jobs"]["flake-gates"]["steps"]


def test_flake_has_no_monolithic_pytest_check() -> None:
    assert "pytest = pkgs.runCommand" not in FLAKE, (
        "a single-process suite check OOM-kills inside the runner budget "
        "(nightly run 665); the suite must stay sharded"
    )
    assert "-m pytest -q\n" not in FLAKE, (
        "the bare un-sharded suite invocation must not come back"
    )


def test_flake_partitions_the_suite_like_the_ci_shard_script() -> None:
    # The flake derives the shard file lists at eval time from the same
    # suite directory with the same sorted round-robin over six shards;
    # the ci.yml script is its behavioral twin, so both must agree with
    # the actual t/ directory right now.
    assert "pytestShardCount = 6;" in FLAKE
    assert "builtins.readDir ./t" in FLAKE
    suite = _suite_files()
    assert suite, "the suite must contain pytest files"
    for index in range(SUITE_TOTAL):
        expected = [
            f"t/{name}"
            for position, name in enumerate(suite)
            if position % SUITE_TOTAL == index
        ]
        assert expected == _script_shard(index)


def test_flake_shard_checks_carry_their_file_list_into_pytest() -> None:
    # Each shard derivation exposes its exact file list in the derivation
    # env (so the partition is behaviorally evaluable) and runs pytest on
    # that list with the same hang bound the ci.yml shards use.
    for marker in (
        "PYTEST_FILES",
        "python -m pytest -q -o faulthandler_timeout=300 $PYTEST_FILES",
        '"pytest-${toString index}"',
        "checks = checks // pytestShardChecks",
    ):
        assert marker in FLAKE, marker


def test_nightly_bounds_the_flake_check_to_one_builder() -> None:
    step = next(
        step for step in _flake_gate_steps() if step.get("name") == "Run flake checks"
    )
    script = step["run"]
    assert "nix flake check --max-jobs 1" in script, (
        "install-nix-portable.sh sets max-jobs = auto; the nightly flake "
        "check must cap builder concurrency to stay inside the runner's "
        "per-container memory budget"
    )
    assert 'mkdir -p "$ARTIFACT_DIR"' in script, (
        "the flake-check log tee needs the artifact dir to exist, or the "
        "failure report posts '(log missing: ...)' instead of evidence"
    )
    assert 'tee "$ARTIFACT_DIR/flake-check.log"' in script


def test_nightly_keeps_the_formal_gates_and_drops_the_stale_check_name() -> None:
    names = [step.get("name") for step in _flake_gate_steps()]
    assert "Run formal AGENTIC-15 verification" in names
    assert names.index("Run flake checks") > names.index(
        "Run formal AGENTIC-15 verification"
    )
    assert "checks.pytest" not in (
        ROOT / ".github" / "workflows" / "nightly.yml"
    ).read_text(encoding="utf-8"), (
        "the monolithic check name is gone from the flake; the nightly "
        "comment must not keep pretending it exists"
    )


def test_every_artifact_tee_has_a_preceding_mkdir() -> None:
    # Run 665's deep-regression job passed the whole suite at both hash
    # seeds and still failed: `set -o pipefail` turned the tee's "No
    # such file or directory" into exit 1 because the artifact
    # directory was never created. Every tee into $ARTIFACT_DIR must be
    # preceded by its mkdir in the same step.
    for job_name, job in NIGHTLY["jobs"].items():
        for step in job.get("steps", []):
            script = step.get("run")
            if not script or 'tee "$ARTIFACT_DIR/' not in script:
                continue
            prefix = script[: script.index('tee "$ARTIFACT_DIR/')]
            assert 'mkdir -p "$ARTIFACT_DIR"' in prefix, (
                f"{job_name}/{step.get('name')!r}: tee into $ARTIFACT_DIR "
                "without a preceding mkdir -p (the run 665 deep-regression "
                "failure mode)"
            )


def test_deep_regression_suite_step_writes_a_reachable_log() -> None:
    step = next(
        step
        for step in NIGHTLY["jobs"]["deep-regression"]["steps"]
        if step.get("name") == "Run full Python suite under adversarial runtime settings"
    )
    script = step["run"]
    assert 'mkdir -p "$ARTIFACT_DIR"' in script
    assert script.index('mkdir -p "$ARTIFACT_DIR"') < script.index(
        'tee "$ARTIFACT_DIR/deep-regression.log"'
    )
