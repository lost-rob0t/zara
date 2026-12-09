"""Test the Discord announce contract for the gate workflows.

ci.yml, nightly.yml and android-latest.yml each end in a
notify-discord job that runs `if: always()`, needs every other job of
its workflow, folds their needs.<job>.result values into one PASS/FAIL
verdict, and posts it to the DISCORD_WEBHOOK_URL Actions secret with
mentions disabled. The webhook URL is a secret: it may only enter a
workflow through the secret expression, never as a literal endpoint.
"""

from pathlib import Path

import yaml
from yaml.constructor import SafeConstructor
from yaml.resolver import BaseResolver

ROOT = Path(__file__).resolve().parents[1]
WORKFLOWS = ROOT / ".github" / "workflows"
NOTIFIED = (
    WORKFLOWS / "ci.yml",
    WORKFLOWS / "nightly.yml",
    WORKFLOWS / "android-latest.yml",
)


def _load_strict(path: Path):
    # Forgejo's workflow parser rejects duplicate mapping keys and fails
    # the whole workflow; PyYAML's default loader silently keeps the last
    # duplicate (see t/test_ci_tiering_contract.py), so parse strictly.
    problems = []

    class StrictLoader(yaml.SafeLoader):
        pass

    def construct_mapping(loader, node, deep=False):
        seen = set()
        for key_node, _ in node.value:
            key = loader.construct_object(key_node, deep=True)
            if key in seen:
                problems.append(
                    f"{path.name}: duplicate key {key!r} "
                    f"near line {key_node.start_mark.line + 1}"
                )
            seen.add(key)
        return SafeConstructor.construct_mapping(loader, node, deep)

    StrictLoader.add_constructor(BaseResolver.DEFAULT_MAPPING_TAG, construct_mapping)
    document = yaml.load(path.read_text(encoding="utf-8"), Loader=StrictLoader)
    return document, problems


def _notify_job(path: Path) -> dict:
    document, problems = _load_strict(path)
    assert not problems, "\n".join(problems)
    jobs = document["jobs"]
    assert "notify-discord" in jobs, f"{path.name} must define a notify-discord job"
    return jobs["notify-discord"]


def test_notify_discord_needs_every_other_job() -> None:
    for path in NOTIFIED:
        document, problems = _load_strict(path)
        assert not problems, "\n".join(problems)
        jobs = document["jobs"]
        job = jobs["notify-discord"]
        assert job["if"] == "always()", (
            f"{path.name}: notify-discord must report on skipped and failed needs"
        )
        assert "runs-on" in job, f"{path.name}: notify-discord needs runs-on"
        assert "timeout-minutes" in job, (
            f"{path.name}: notify-discord needs timeout-minutes"
        )
        needs = job["needs"]
        if isinstance(needs, str):
            needs = [needs]
        assert len(needs) == len(set(needs)), f"{path.name}: duplicate needs entries"
        assert set(needs) == set(jobs) - {"notify-discord"}, (
            f"{path.name}: notify-discord must need exactly every other job "
            f"(found {sorted(needs)}, expected {sorted(set(jobs) - {'notify-discord'})})"
        )


def test_notify_discord_maps_the_secret_and_every_needed_result() -> None:
    for path in NOTIFIED:
        job = _notify_job(path)
        needed = job["needs"]
        if isinstance(needed, str):
            needed = [needed]
        env = {
            key: value
            for step in job["steps"]
            for key, value in (step.get("env") or {}).items()
        }
        assert env["DISCORD_WEBHOOK_URL"] == "${{ secrets.DISCORD_WEBHOOK_URL }}", (
            f"{path.name}: DISCORD_WEBHOOK_URL must come from the Actions secret"
        )
        need_results = env["NEED_RESULTS"]
        for name in needed:
            assert f"{name}=${{{{ needs.{name}.result }}}}" in need_results, (
                f"{path.name}: NEED_RESULTS must map {name} to needs.{name}.result"
            )


def test_notify_discord_script_skips_without_secret_and_gates_delivery() -> None:
    for path in NOTIFIED:
        job = _notify_job(path)
        script = "\n".join(
            step["run"] for step in job["steps"] if isinstance(step.get("run"), str)
        )
        # Empty secret means no Discord announce configured: skip quietly.
        assert 'if [ -z "$DISCORD_WEBHOOK_URL" ]; then' in script
        assert "skipping" in script
        # success/skipped needs pass; anything else fails the verdict.
        assert "success|skipped" in script
        assert 'verdict="FAIL"' in script
        # Payload is built with jq and pings nobody.
        assert "jq -n" in script
        assert "allowed_mentions: {parse: []}" in script
        # Delivery is curl, its HTTP code is captured, and non-2xx exits non-zero.
        assert "curl" in script
        assert "%{http_code}" in script
        assert 'case "$code" in 20*)' in script
        assert "exit 1" in script


def test_no_workflow_embeds_a_discord_webhook_url() -> None:
    for path in sorted(WORKFLOWS.glob("*.yml")):
        assert "discord.com/api/webhooks" not in path.read_text(encoding="utf-8"), (
            f"{path.name}: webhook URLs are secrets; "
            "use ${{ secrets.DISCORD_WEBHOOK_URL }}"
        )


def test_every_workflow_still_parses_as_yaml() -> None:
    problems = []
    for path in sorted(WORKFLOWS.glob("*.yml")):
        _, path_problems = _load_strict(path)
        problems.extend(path_problems)
    assert not problems, "\n".join(problems)
