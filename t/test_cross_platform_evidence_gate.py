from __future__ import annotations

import hashlib
import importlib.util
import json
from pathlib import Path
import re
import subprocess
import sys

import pytest
import yaml


ROOT = Path(__file__).resolve().parents[1]
VALIDATOR = ROOT / "scripts" / "validate-ui-evidence.py"
# The Android gate, screenshots, and formal gates live in nightly.yml
# since the tiering change (wiki/ci-test-tiering.org); ci.yml is the
# push tier. Pins on Android/heavy content read the nightly workflow.
WORKFLOW = ROOT / ".github" / "workflows" / "ci.yml"
NIGHTLY = ROOT / ".github" / "workflows" / "nightly.yml"
DEVICE_ACCEPTANCE = ROOT / "android" / "integration" / "device_acceptance.py"


def _png_bytes(label: str) -> bytes:
    return b"\x89PNG\r\n\x1a\n" + label.encode("utf-8") + (b"x" * 96)


def _write_desktop_evidence(root: Path, source_sha: str) -> Path:
    evidence = root / "desktop"
    evidence.mkdir(parents=True)
    payload = _png_bytes("desktop")
    screenshot = evidence / "copilot-empty-compact.png"
    screenshot.write_bytes(payload)
    manifest = {
        "schema": 1,
        "fixtures": [
            {
                "state": "empty-compact",
                "path": screenshot.name,
                "width": 680,
                "height": 460,
                "theme": "signal-cabin",
                "source_commit": source_sha,
                "sha256": hashlib.sha256(payload).hexdigest(),
            }
        ],
    }
    manifest_path = evidence / "manifest.json"
    manifest_path.write_text(json.dumps(manifest), encoding="utf-8")

    org_fixtures = []
    for mode, filename in (
        ("editor", "org-editor.png"),
        ("todo", "org-todo.png"),
        ("sync", "org-sync.png"),
        ("notebook", "org-notebook.png"),
    ):
        org_payload = _png_bytes(f"org-{mode}")
        (evidence / filename).write_bytes(org_payload)
        org_fixtures.append(
            {
                "mode": mode,
                "path": filename,
                "source_commit": source_sha,
                "width": 840,
                "height": 620,
                "sha256": hashlib.sha256(org_payload).hexdigest(),
            }
        )
    (evidence / "org-manifest.json").write_text(
        json.dumps({"schema": 1, "fixtures": org_fixtures}),
        encoding="utf-8",
    )
    return manifest_path


def _write_android_evidence(root: Path, source_sha: str, *, passed: bool = True) -> Path:
    evidence = root / "android"
    evidence.mkdir(parents=True)
    payload = _png_bytes("android")
    screenshot = evidence / "empty-shell.png"
    screenshot.write_bytes(payload)
    manifest = {
        "source_sha": source_sha,
        "serial": "emulator-5554",
        "passed": passed,
        "screenshots": [
            {
                "state": "empty-shell",
                "file": screenshot.name,
                "sha256": hashlib.sha256(payload).hexdigest(),
            }
        ],
    }
    manifest_path = evidence / "manifest.json"
    manifest_path.write_text(json.dumps(manifest), encoding="utf-8")
    return manifest_path


def _run_validator(source_sha: str, desktop: Path, android: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [
            sys.executable,
            str(VALIDATOR),
            "--source-sha",
            source_sha,
            "--desktop",
            str(desktop),
            "--android",
            str(android),
        ],
        text=True,
        capture_output=True,
        check=False,
    )


def _load_device_acceptance_module():
    spec = importlib.util.spec_from_file_location("zara_device_acceptance_test", DEVICE_ACCEPTANCE)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_dual_surface_validator_accepts_exact_sha_png_evidence(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, source_sha)

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode == 0, result.stderr
    assert "desktop" in result.stdout
    assert "android" in result.stdout


def test_dual_surface_validator_rejects_wrong_sha(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, "fedcba9876543210fedcba9876543210fedcba98")

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode != 0
    assert "source" in result.stderr.lower()


def test_dual_surface_validator_rejects_failed_android_acceptance(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, source_sha, passed=False)

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode != 0
    assert "passed" in result.stderr.lower()


def test_dual_surface_validator_rejects_tampered_desktop_png(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, source_sha)
    (desktop.parent / "copilot-empty-compact.png").write_bytes(_png_bytes("tampered"))

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode != 0
    assert "desktop screenshot hash mismatch" in result.stderr.lower()


def test_dual_surface_validator_rejects_tampered_android_png(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, source_sha)
    (android.parent / "empty-shell.png").write_bytes(_png_bytes("tampered"))

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode != 0
    assert "hash mismatch" in result.stderr.lower()


def test_dual_surface_validator_rejects_manifest_path_escape(tmp_path: Path) -> None:
    source_sha = "0123456789abcdef0123456789abcdef01234567"
    desktop = _write_desktop_evidence(tmp_path, source_sha)
    android = _write_android_evidence(tmp_path, source_sha)
    manifest = json.loads(desktop.read_text(encoding="utf-8"))
    manifest["fixtures"][0]["path"] = "../outside.png"
    desktop.write_text(json.dumps(manifest), encoding="utf-8")
    (desktop.parent.parent / "outside.png").write_bytes(_png_bytes("outside"))

    result = _run_validator(source_sha, desktop, android)

    assert result.returncode != 0
    assert "escapes" in result.stderr.lower()


def test_ci_generates_android_screenshots_and_validates_both_surfaces() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")
    emulator_smoke = (ROOT / "scripts/test-android-emulator-install.sh").read_text(encoding="utf-8")

    assert "reactivecircus/android-emulator-runner" not in workflow
    assert "bash scripts/android-emulator-boot.sh" in workflow
    assert "Capture Android screenshot evidence" in workflow
    assert 'bash scripts/test-android-emulator-install.sh "emulator-5554" "$SOURCE_SHA"' in workflow
    assert "android/integration/device_acceptance.py" in emulator_smoke
    assert '--source-sha "$source_sha"' in emulator_smoke
    assert "--output android/app/build/reports/device" in emulator_smoke
    assert "android-ui-evidence" in workflow
    assert "Validate dual-surface screenshot evidence" in workflow
    assert "scripts/validate-ui-evidence.py" in workflow
    # The dual-surface validation runs inside the Android job: the desktop
    # fixtures render deterministically from the exact source SHA, so the
    # gate never depends on an artifact transport (Forgejo cannot serve
    # @v4 artifacts).
    assert "render_copilot_fixtures" in workflow
    assert "--desktop artifacts/ui/manifest.json" in workflow
    assert "--android android/app/build/reports/device/manifest.json" in workflow


def test_ci_dual_surface_validation_does_not_depend_on_artifact_transport() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")

    # The standalone evidence job validated artifact downloads that Forgejo
    # can never deliver; the validator must live inside the Android job and
    # no job may gate on a `evidence` dependency.
    assert "\n  evidence:" not in workflow
    assert "Download desktop screenshot evidence" not in workflow
    assert "Download Android screenshot evidence" not in workflow
    agentic_gate = workflow.split("agentic-gate:", 1)[1]
    assert "- evidence" not in agentic_gate


def test_ci_artifact_steps_upload_on_forgejo() -> None:
    # upload-artifact@v4 / download-artifact@v4 (@actions/artifact v2) abort
    # with GHESNotSupportedError on every non-github.com host before even
    # contacting the server: the client's isGhes() reads GITHUB_SERVER_URL.
    # The Forgejo instance serves the artifact v4 API (probe run 504: manual
    # client upload exit 0), but act_runner does not propagate user step env
    # into JS-action processes (probe run 508: a run: step override is
    # honored while a JS action still sees the runner's own URL), so no env
    # override can neutralize the check in real artifact steps. The artifact
    # steps therefore use the vendored Gitea-compatible v4 fork as local
    # actions: local paths resolve on both gate hosts without mirroring, and
    # the fork drops the GHES abort. Steps stay continue-on-error so a
    # transient transport failure can never veto a green run.
    upload_action = ROOT / ".github" / "actions" / "gitea-upload-artifact"
    download_action = ROOT / ".github" / "actions" / "gitea-download-artifact"
    for action in (upload_action, download_action):
        assert (action / "action.yml").is_file(), f"{action} must be vendored"
        assert (action / "dist" / "index.js").is_file(), f"{action} must carry its compiled bundle"
        assert (action / "LICENSE").is_file(), f"{action} must keep the upstream license"
        assert (action / "README.md").is_file(), f"{action} must document its provenance"
    for label, action in (
        ("gitea-upload-artifact", upload_action),
        ("gitea-download-artifact", download_action),
    ):
        bundle = (action / "dist" / "index.js").read_text(encoding="utf-8", errors="replace")
        assert re.search(r"function isGhes\(\)\s*\{\s*return false;", bundle), (
            f"the vendored {label} bundle must patch isGhes() to permit non-github hosts"
        )
        assert "CreateArtifact" in bundle, f"the vendored {label} bundle must be the real v4 twirp client"
        gitattributes = (ROOT / ".gitattributes").read_text(encoding="utf-8")
        assert f"{action.relative_to(ROOT)}/dist/index.js -diff" in gitattributes, (
            f"{action.relative_to(ROOT)}/dist/index.js must be marked -diff in "
            ".gitattributes: the generated bundle carries whitespace-only lines "
            "that git diff --check rejects in CI's whitespace gate (run 523)"
        )
    for workflow_path in sorted((ROOT / ".github" / "workflows").glob("*.yml")):
        doc = yaml.safe_load(workflow_path.read_text(encoding="utf-8"))
        for job_name, job in (doc.get("jobs") or {}).items():
            steps = job.get("steps") or []
            checked_out = False
            for step in steps:
                uses = str(step.get("uses", ""))
                if "actions/checkout@" in uses:
                    checked_out = True
                if "upload-artifact" not in uses and "download-artifact" not in uses:
                    continue
                label = f"{workflow_path.name}:{job_name}: {uses}"
                assert uses in (
                    "./.github/actions/gitea-upload-artifact",
                    "./.github/actions/gitea-download-artifact",
                ), (
                    f"{label}: must use the vendored Forgejo-compatible fork; "
                    "upstream @v4 aborts on Forgejo and a step env override "
                    "never reaches JS-action processes"
                )
                assert checked_out, (
                    f"{label}: local actions only resolve after actions/checkout "
                    "runs earlier in the job"
                )
                assert "GITHUB_SERVER_URL" not in (step.get("env") or {}), (
                    f"{label}: the env override is dead (act_runner drops step "
                    "env for JS actions); do not resurrect it"
                )
                assert step.get("continue-on-error") is True, (
                    f"{label}: must stay continue-on-error; a diagnostic upload "
                    "failure must never veto a green run"
                )


def test_ci_runs_one_heavy_instance_per_change() -> None:
    # A pushed PR branch fires both the push event and the PR synchronize
    # event with different concurrency groups, which duplicated every
    # suite and self-contended the shared runner (the transient test-job
    # failures of 2026-11-28). Branch CI is covered by the PR run; master
    # keeps direct push runs. The planner tier (plan, fast-gates,
    # prolog-gates) is gated to PR||master; the heavy jobs (pytest
    # shards, daemon-lifecycle security scripts) are merge-only on top of
    # the planner's selection.
    workflow = WORKFLOW.read_text(encoding="utf-8")
    pr_or_master = (
        "github.event_name == 'pull_request' || github.ref == 'refs/heads/master'"
    )
    merge_only = "github.event_name == 'push' && github.ref == 'refs/heads/master'"
    for job in ("plan", "fast-gates", "prolog-gates"):
        assert pr_or_master in _job_block(workflow, job), (
            f"{job} must stay gated to PR runs and master pushes"
        )
    for job in ("pytest", "integration-scripts"):
        block = _job_block(workflow, job)
        assert merge_only in block, f"{job} must run only when a merge lands on master"
        assert pr_or_master not in block, (
            f"{job} must not run per-PR iteration anymore"
        )


def _job_block(workflow: str, name: str) -> str:
    start = workflow.index(f"\n  {name}:")
    rest = workflow[start + len(f"\n  {name}:"):]
    nxt = re.search(r"\n  [A-Za-z][\w-]*:", rest)
    return rest[: nxt.start()] if nxt else rest


def test_ci_jobs_fit_runner_time_budget() -> None:
    # Jobs are claimed by whichever runner offers the matching label (a
    # remote build runner as of 2026-11-30, plus the local arh runners),
    # and the Forgejo instance caps any job at ~3h by default regardless
    # of runner config, making a workflow timeout-minutes above that cap
    # inert. A killed job cannot run its if:failure() report step. Every
    # job in every workflow must pin a timeout below the wall.
    for workflow_path in (WORKFLOW, NIGHTLY):
        workflow = workflow_path.read_text(encoding="utf-8")
        timeouts = [int(value) for value in re.findall(r"timeout-minutes: (\d+)", workflow)]
        assert timeouts, f"{workflow_path.name} must pin explicit timeout-minutes"
        assert max(timeouts) <= 175, (
            f"{workflow_path.name} jobs must stay under the runner's 3h hard "
            f"kill; found {max(timeouts)}"
        )
    test_job = WORKFLOW.read_text(encoding="utf-8")
    assert "bash scripts/test-all.sh" not in test_job, (
        "the push tier must run the fast gate, not the full battery"
    )


def test_android_interop_fixtures_allow_cold_nix_readiness() -> None:
    # On the shared runner the fixture's nix develop can still be copying
    # store paths from cache.nixos.org when a ~60s window closes; readiness
    # loops must give cold starts several minutes.
    for script in ("scripts/test-android.sh", "scripts/test-android-emulator-install.sh"):
        text = (ROOT / script).read_text(encoding="utf-8")
        assert "seq 1 7200" in text
        assert "seq 1 1200\n" not in text


def test_zara1_protocol_gates_tolerate_slow_runners() -> None:
    # The outer wall on the focused ZARA/1 pytest subsets must leave room for
    # the 2-vCPU shared runner under concurrent load; true deadlocks stay
    # bounded by faulthandler_timeout=15, which dumps stacks per hung test.
    for script in ("scripts/test-zara1-protocol.sh", "scripts/test-zara1-tool-approvals.sh"):
        text = (ROOT / script).read_text(encoding="utf-8")
        assert "timeout 900s python -m pytest" in text
        assert "timeout 120s" not in text
        assert "-o faulthandler_timeout=15" in text


def test_ci_refreshes_android_command_line_tools_before_emulator_provisioning() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")

    assert 'android_cli_tools_build="15859902"' in workflow
    assert 'android_cli_tools_sha256="4e4c464f145a7512b57d088ac6c278c03c9eea610886b35a5e0804e74eedf583"' in workflow
    assert 'commandlinetools-linux-${android_cli_tools_build}_latest.zip' in workflow
    assert "sha256sum --check" in workflow
    assert 'rm -rf "$sdk_root/cmdline-tools/latest"' in workflow
    assert 'sdkmanager_bin="$sdk_root/cmdline-tools/latest/bin/sdkmanager"' in workflow
    assert 'sdkmanager_bin" --sdk_root="$sdk_root" --install emulator --channel=0' in workflow


def test_ci_targets_the_emulator_by_explicit_serial() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")
    emulator_smoke = (ROOT / "scripts/test-android-emulator-install.sh").read_text(encoding="utf-8")

    # The emulator is booted by the runner-neutral boot script and its
    # payload addresses the device by the fixed serial; no discovery.
    assert "bash scripts/android-emulator-boot.sh" in workflow
    assert 'bash scripts/test-android-emulator-install.sh "emulator-5554" "$SOURCE_SHA"' in workflow
    assert 'adb -s "$serial" wait-for-device' in emulator_smoke
    assert 'adb -s "$serial" get-state' in emulator_smoke
    assert 'adb -s "$serial" install -r' in emulator_smoke
    assert "adb devices | awk" not in workflow
    assert "adb devices | awk" not in emulator_smoke


def test_ci_adds_independent_deep_regression_matrix() -> None:
    workflow = NIGHTLY.read_text(encoding="utf-8")

    assert "deep-regression:" in workflow
    assert "PYTHONHASHSEED" in workflow
    assert "PYTHONASYNCIODEBUG" in workflow
    assert "31337" in workflow


def test_ci_checks_out_exact_reviewed_source_and_success_gates_candidate_apks() -> None:
    push = WORKFLOW.read_text(encoding="utf-8")
    nightly = NIGHTLY.read_text(encoding="utf-8")
    exact_ref = "ref: ${{ github.event.pull_request.head.sha || github.sha }}"

    # Every push-tier job and every nightly job checks out the exact
    # reviewed source; candidate APK uploads stay success-gated in the
    # nightly Android gate.
    assert push.count(exact_ref) >= 3
    assert nightly.count(exact_ref) >= 6
    assert "Verify exact source checkout" in push
    assert "Verify exact source checkout" in nightly
    assert "name: Upload exact-SHA phone debug APK\n        if: success()" in nightly
    assert "name: Upload Wear debug APK\n        if: success()" in nightly


def test_android_acceptance_dismisses_only_pixel_launcher_anr(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    launcher_anr = module.ET.fromstring(
        '<node text="Pixel Launcher isn\'t responding" bounds="[10,10][90,90]" />'
    )
    wait = module.ET.fromstring('<node text="Wait" bounds="[20,30][80,70]" />')
    adb_calls: list[tuple[str, ...]] = []

    monkeypatch.setattr(
        device,
        "find_contains",
        lambda fragment: launcher_anr
        if fragment == "Pixel Launcher isn't responding"
        else None,
    )
    monkeypatch.setattr(device, "find", lambda label: wait if label == "Wait" else None)
    monkeypatch.setattr(
        device,
        "adb",
        lambda *arguments, **kwargs: adb_calls.append(arguments) or "",
    )
    monkeypatch.setattr(module.time, "sleep", lambda _seconds: None)

    assert device.dismiss_pixel_launcher_anr() is True
    assert adb_calls == [("shell", "input", "tap", "50", "50")]

    monkeypatch.setattr(device, "find_contains", lambda _fragment: None)
    adb_calls.clear()
    assert device.dismiss_pixel_launcher_anr() is False
    assert adb_calls == []


def test_android_acceptance_dismisses_release_notes_before_surface_assertion(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    release_notes = module.ET.fromstring(
        '<node text="What\'s new in Zara 0.2.2-alpha" bounds="[10,10][500,90]" />'
    )
    continue_button = module.ET.fromstring(
        '<node text="Continue" bounds="[500,1500][700,1600]" />'
    )
    adb_calls: list[tuple[str, ...]] = []

    monkeypatch.setattr(
        device,
        "find_contains",
        lambda fragment: release_notes if fragment == "What's new in Zara " else None,
    )
    monkeypatch.setattr(
        device,
        "find",
        lambda label: continue_button if label == "Continue" else None,
    )
    monkeypatch.setattr(
        device,
        "adb",
        lambda *arguments, **kwargs: adb_calls.append(arguments) or "",
    )
    monkeypatch.setattr(module.time, "sleep", lambda _seconds: None)

    assert device.dismiss_release_notes() is True
    assert adb_calls == [("shell", "input", "tap", "600", "1550")]

    monkeypatch.setattr(device, "find_contains", lambda _fragment: None)
    adb_calls.clear()
    assert device.dismiss_release_notes() is False
    assert adb_calls == []


def test_android_acceptance_waits_for_delayed_release_notes_button_semantics(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    release_notes = module.ET.fromstring(
        '<node text="What\'s new in Zara 0.2.2-alpha" bounds="[10,10][500,90]" />'
    )
    continue_button = module.ET.fromstring(
        '<node text="Continue" bounds="[500,1500][700,1600]" />'
    )
    attempts = {"continue": 0}
    adb_calls: list[tuple[str, ...]] = []

    monkeypatch.setattr(
        device,
        "find_contains",
        lambda fragment: release_notes if fragment == "What's new in Zara " else None,
    )

    def delayed_find(label: str):
        if label != "Continue":
            return None
        attempts["continue"] += 1
        return continue_button if attempts["continue"] >= 3 else None

    monkeypatch.setattr(device, "find", delayed_find)
    monkeypatch.setattr(
        device,
        "adb",
        lambda *arguments, **kwargs: adb_calls.append(arguments) or "",
    )
    monkeypatch.setattr(module.time, "sleep", lambda _seconds: None)

    assert device.dismiss_release_notes(timeout=1.0) is True
    assert attempts["continue"] == 3
    assert adb_calls == [("shell", "input", "tap", "600", "1550")]


def test_android_acceptance_release_notes_button_timeout_still_fails_closed(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    release_notes = module.ET.fromstring(
        '<node text="What\'s new in Zara 0.2.2-alpha" bounds="[10,10][500,90]" />'
    )
    monotonic_values = iter((0.0, 0.0, 0.5, 1.1))

    monkeypatch.setattr(
        device,
        "find_contains",
        lambda fragment: release_notes if fragment == "What's new in Zara " else None,
    )
    monkeypatch.setattr(device, "find", lambda _label: None)
    monkeypatch.setattr(module.time, "monotonic", lambda: next(monotonic_values))
    monkeypatch.setattr(module.time, "sleep", lambda _seconds: None)

    with pytest.raises(AssertionError, match="did not expose Continue"):
        device.dismiss_release_notes(timeout=1.0)


def test_android_acceptance_launch_surface_clears_launcher_anr_and_release_notes_before_waiting(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    events: list[str] = []

    monkeypatch.setattr(device, "adb", lambda *args, **kwargs: events.append("launch") or "")
    monkeypatch.setattr(
        device,
        "dismiss_pixel_launcher_anr",
        lambda: events.append("dismiss-launcher-anr") or False,
    )
    monkeypatch.setattr(
        device,
        "dismiss_release_notes",
        lambda: events.append("dismiss-release-notes") or True,
    )
    monkeypatch.setattr(
        device,
        "await_label",
        lambda label: events.append(f"await:{label}"),
    )

    device.launch_surface("ai.zara.app/.MainActivity", "Chat")

    assert events == [
        "launch",
        "dismiss-launcher-anr",
        "dismiss-release-notes",
        "await:Chat",
    ]


def test_android_acceptance_recreate_relaunches_saved_launcher_task(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
) -> None:
    module = _load_device_acceptance_module()
    device = module.Device("emulator-5554", tmp_path)
    adb_calls: list[tuple[str, ...]] = []

    monkeypatch.setattr(
        device,
        "adb",
        lambda *arguments, **kwargs: adb_calls.append(arguments) or "",
    )
    monkeypatch.setattr(module.time, "sleep", lambda _seconds: None)

    device.recreate()

    assert adb_calls == [
        ("shell", "input", "keyevent", "3"),
        ("shell", "am", "kill", "ai.zara.app"),
        (
            "shell",
            "am",
            "start",
            "-W",
            "-a",
            "android.intent.action.MAIN",
            "-c",
            "android.intent.category.LAUNCHER",
            "-f",
            "0x10200000",
            "-n",
            "ai.zara.app/.MainActivity",
        ),
    ]


def test_android_acceptance_rejects_claimed_sha_mismatch(monkeypatch: pytest.MonkeyPatch) -> None:
    module = _load_device_acceptance_module()
    actual_source_sha = "a" * 40
    claimed_source_sha = "b" * 40
    monkeypatch.setattr(
        module.subprocess,
        "check_output",
        lambda *args, **kwargs: actual_source_sha,
    )

    with pytest.raises(RuntimeError, match="does not match the checked-out repository"):
        module.verified_source_sha(claimed_source_sha)
