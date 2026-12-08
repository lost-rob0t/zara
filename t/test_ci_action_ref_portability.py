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
