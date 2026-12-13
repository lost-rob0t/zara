"""Release-stability contract (issue #585).

Forgejo v17 renders a green "Stable" label on every release that is neither
a draft nor a prerelease; there is no separate maturity field on the release
API. That label is therefore a claim, and stability claims about Zara belong
to the operator alone: alpha today, beta when the operator daily-drives Zara
every day, stable when the operator is confident that conversations do not
keep breaking themselves. Minting automation must publish every versioned
release as a prerelease and must never clear the flag anywhere in CI; a
release becomes "Stable" only through an explicit operator declaration for
that one version, and the AGENTS.md policy documents that authority.
"""

from __future__ import annotations

import re
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
WORKFLOWS = REPO_ROOT / ".github" / "workflows"
RELEASE = WORKFLOWS / "release.yml"
AGENTS = REPO_ROOT / "AGENTS.md"


def _mint_payload_source() -> str:
    script = RELEASE.read_text(encoding="utf-8")
    match = re.search(r"python3 -c '([^']*json\.dumps\(\{.*?\}\)[^']*)'", script, re.S)
    assert match, "release.yml must mint the release through its json.dumps payload"
    return match.group(1)


def test_versioned_releases_mint_as_prerelease() -> None:
    payload = _mint_payload_source()
    assert '"prerelease": True' in payload, (
        "minting must publish the release as a prerelease; Forgejo's default "
        "'Stable' label must never be claimed by automation"
    )
    assert "os.environ" in payload


def test_no_workflow_clears_the_prerelease_flag() -> None:
    for workflow in sorted(WORKFLOWS.glob("*.yml")):
        text = workflow.read_text(encoding="utf-8")
        assert not re.search(r'"prerelease"\s*:\s*[Ff]alse', text), (
            f"{workflow.name} claims stability by clearing prerelease; only an "
            "explicit operator declaration may do that"
        )


def test_agents_md_records_the_operator_claim_authority() -> None:
    text = AGENTS.read_text(encoding="utf-8")
    assert "## Release Stability Labels" in text
    for phrase in (
        "only the operator",
        "alpha",
        "daily-driv",
        "break itself",
        "prerelease",
    ):
        assert phrase in text.lower(), f"missing stability-policy phrase: {phrase}"
