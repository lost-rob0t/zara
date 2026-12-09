"""CI workflows must stay runner-portable across the dual-host gate.

One byte-identical workflow set gates on two runners: GitHub Actions and
the Forgejo instance. Their action-resolution rules are incompatible for
full URLs and for slugs outside the Forgejo default host:

- GitHub's runner only parses ``owner/repo@ref`` slugs; a ``uses:`` with
  a URL scheme dies at "Set up job" with ``Unable to resolve action``
  (verified on run 48028363317: every job red in under 4 seconds).
- The Forgejo instance resolves bare slugs against data.forgejo.org,
  which does not mirror cachix/install-nix-action or
  reactivecircus/android-emulator-runner (404 verified 2026-12-08).

``uses:`` cannot be conditional, so the portable contract is: every
``uses:`` is a slug that the Forgejo default host mirrors, and the two
unmirrored actions are replaced by runner-neutral run steps backed by
repository scripts.
"""

from pathlib import Path
import re

import yaml

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW_DIR = ROOT / ".github" / "workflows"
WORKFLOWS = sorted(WORKFLOW_DIR.glob("*.yml"))


def _steps():
    for workflow in WORKFLOWS:
        doc = yaml.safe_load(workflow.read_text(encoding="utf-8"))
        assert isinstance(doc, dict), f"{workflow.name} must parse to a mapping"
        for job_name, job in (doc.get("jobs") or {}).items():
            for step in job.get("steps") or []:
                yield workflow.name, job_name, step


def test_workflows_present() -> None:
    assert len(WORKFLOWS) >= 6, "the gated workflow set must exist"


def test_no_uses_ref_carries_a_url_scheme() -> None:
    offenders = [
        f"{workflow}:{job}: {step['uses']}"
        for workflow, job, step in _steps()
        if "://" in str(step.get("uses", ""))
    ]
    assert not offenders, (
        "every uses: must be an owner/repo@ref slug; full URLs are fatal "
        "on GitHub's runner at Set up job:\n" + "\n".join(offenders)
    )


def test_unmirrored_actions_are_replaced_by_runner_neutral_steps() -> None:
    for workflow in WORKFLOWS:
        text = workflow.read_text(encoding="utf-8")
        assert "cachix/install-nix-action" not in text, (
            f"{workflow.name}: install-nix-action is not mirrored on "
            "data.forgejo.org; use scripts/install-nix-portable.sh"
        )
        assert "android-emulator-runner" not in text, (
            f"{workflow.name}: android-emulator-runner is not mirrored on "
            "data.forgejo.org; boot the emulator with "
            "scripts/android-emulator-boot.sh"
        )


def test_nix_jobs_install_nix_without_an_action() -> None:
    for workflow_name, job_name, step in _steps():
        run = str(step.get("run") or "")
        if not re.search(r"\bnix (develop|build|run|flake)\b", run):
            continue
        job = yaml.safe_load(
            (WORKFLOW_DIR / workflow_name).read_text(encoding="utf-8")
        )["jobs"][job_name]
        steps = "\n".join(str(s.get("run") or "") for s in job.get("steps") or [])
        assert "install-nix-portable.sh" in steps, (
            f"{workflow_name}:{job_name} invokes the nix CLI without the "
            "portable install step"
        )


def test_nix_installer_is_checksum_verified_before_execution() -> None:
    """The pinned installer is verified, never run blind (review r4847554742).

    The script downloads the Nix installer and executes it with root
    privileges in every CI job; it must also download the published
    ``install.sha256`` for the pinned version and verify the installer
    with ``sha256sum -c`` before the first execution.
    """

    script = (ROOT / "scripts" / "install-nix-portable.sh").read_text(
        encoding="utf-8"
    )
    assert "install.sha256" in script, (
        "install-nix-portable.sh must download the published install.sha256"
    )
    assert "sha256sum -c" in script, (
        "install-nix-portable.sh must verify the installer with sha256sum -c"
    )
    verify_at = script.index("sha256sum -c")
    execute_at = script.rindex('sh "$workdir/install"')
    assert verify_at < execute_at, (
        "checksum verification must run before the installer executes"
    )


def test_single_user_install_provisions_the_build_group() -> None:
    """The container recipe is implemented, not just the conf workaround.

    The Forgejo runner containers need the standard nixbld group to exist
    with the invoking user as a member before a single-user install
    (verified operator recipe); the script previously only emptied
    build-users-group.
    """

    script = (ROOT / "scripts" / "install-nix-portable.sh").read_text(
        encoding="utf-8"
    )
    single_user_at = script.index("use_daemon=false")
    installer_at = script.index("installer_options=")
    single_user_block = script[single_user_at:installer_at]
    assert "groupadd" in single_user_block, (
        "the single-user path must create the nixbld group"
    )
    assert "gpasswd -a" in single_user_block, (
        "the single-user path must add the invoking user to nixbld"
    )


def test_fast_gates_capture_the_install_log() -> None:
    """Install failures must reach the #383 report with evidence.

    The report step only grepped test-fast.log, so a fast-gates failure
    in checkout, whitespace, or Install Nix produced an empty report
    (Forgejo runs 449/451/453) with no way to tell which step died.
    """

    ci = (WORKFLOW_DIR / "ci.yml").read_text(encoding="utf-8")
    assert re.search(
        r"install-nix-portable\.sh.*2>&1 \| tee \"\$ARTIFACT_DIR/install-nix\.log\"",
        ci,
        re.DOTALL,
    ) or re.search(
        r"bash scripts/install-nix-portable\.sh 2>&1 \| tee .*install-nix\.log",
        ci,
    ), "the Install Nix step must tee its output into the artifact dir"
    assert "install-nix.log" in ci.split("Report failure summary")[1], (
        "the failure report must include the install log when present"
    )


def _fast_gates_steps() -> list[tuple[str, str]]:
    doc = yaml.safe_load((WORKFLOW_DIR / "ci.yml").read_text(encoding="utf-8"))
    job = doc["jobs"]["fast-gates"]
    return [
        (str(step.get("name")), str(step.get("run") or ""))
        for step in job.get("steps") or []
    ]


def test_fast_gates_install_step_creates_the_artifact_dir() -> None:
    """The tee target must exist before Install Nix runs (run 473).

    Teeing into $ARTIFACT_DIR/install-nix.log failed instantly on a fresh
    workspace because only the later test step ran `mkdir -p`; with
    pipefail the job died before the installer ever started.
    """

    steps = dict(_fast_gates_steps())
    install_run = steps["Install Nix"]
    tee_at = install_run.index("tee")
    assert "mkdir -p \"$ARTIFACT_DIR\"" in install_run[:tee_at], (
        "Install Nix must create the artifact dir before teeing into it"
    )


def test_fast_gates_run_starts_from_a_fresh_artifact_dir() -> None:
    """A run must not inherit the previous run's evidence (review 21716).

    On a reused self-hosted workspace a stale prior-run install-nix.log
    or test-fast.log masquerades as this run's evidence in the failure
    report, so the first shell step resets the artifact dir before
    anything in that step can fail — and before the Install Nix tee.
    """

    steps = _fast_gates_steps()
    names = [name for name, _ in steps]
    first_name, first_run = next((name, run) for name, run in steps if run)
    assert first_name == "Verify exact source checkout", (
        "the artifact-dir reset must be the first shell step"
    )
    assert 'rm -rf "$ARTIFACT_DIR"' in first_run, (
        "the first shell step must reset the artifact dir: stale prior-run "
        "logs masquerade as this run's evidence in the failure report"
    )
    assert first_run.index('rm -rf "$ARTIFACT_DIR"') < first_run.index(
        'mkdir -p "$ARTIFACT_DIR"'
    ), "the reset must precede the (re)creation of the artifact dir"
    assert names.index("Install Nix") > 0, (
        "the reset must happen in a step before the Install Nix tee"
    )


def test_fast_gates_preinstall_steps_leave_progress_markers() -> None:
    """Completed pre-install steps leave markers the report can print.

    With no step-level API on Forgejo v17, markers are the only way a
    pre-install death names its step: the first missing marker is the
    failing one (runs 449/451/453 are still unidentified).
    """

    steps = dict(_fast_gates_steps())
    for step_name, marker in (
        ("Verify exact source checkout", "step=exact_source ok"),
        ("Check whitespace errors", "step=whitespace ok"),
        ("Install Nix", "step=install_nix ok"),
    ):
        assert marker in steps[step_name], (
            f"{step_name} must append {marker!r} to the steps log"
        )

    ci = (WORKFLOW_DIR / "ci.yml").read_text(encoding="utf-8")
    report = ci.split("Report failure summary")[1]
    assert "steps.log" in report, (
        "the failure report must include the completed-step markers"
    )
