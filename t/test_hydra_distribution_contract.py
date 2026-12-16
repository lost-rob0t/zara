"""Contract for the hydra build + package mirror distribution.

Zara's Android APKs are built by the StarIntel Hydra control plane, not by
Forgejo Actions. The root flake exposes a hydraJobs surface (packages,
checks, and the signed Android APK fleet) that the ``zara`` (latest master)
and ``zara-release`` (promoted release versions) flake jobsets build; the
results are published by the pkgs.starintel.actor mirror and the
zara.starintel.actor hub. This file pins the repository side of that
handover:

- the flake job surface hydra needs,
- the fixture interpreter escape hatch the android gate needs inside a
  Hydra build (no nested ``nix develop``),
- the release workflow that mints releases and promotes ``refs/heads/release``
  (the ref the hydra release jobset follows),
- the retirement of the android-latest Actions workflow, and
- the docs that describe the three APK distribution channels.
"""

from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WORKFLOWS = ROOT / ".github" / "workflows"
FLAKE = (ROOT / "flake.nix").read_text()
ANDROID_FLAKE = (ROOT / "android" / "flake.nix").read_text()
GATE = (ROOT / "scripts" / "test-android.sh").read_text()
RELEASE = WORKFLOWS / "release.yml"


def test_root_flake_exposes_hydra_jobs_surface():
    assert "hydraJobs = {" in FLAKE, "the root flake must expose a hydraJobs output"
    assert '"x86_64-linux" = {' in FLAKE
    assert 'packages = removeAttrs perSystemOutputs."x86_64-linux".packages [ "default" ]' in FLAKE
    assert (
        'checks = removeAttrs perSystemOutputs."x86_64-linux".checks '
        '[ "pytest-0" "pytest-1" "pytest-2" "pytest-3" "pytest-4" "pytest-5" ]'
    ) in FLAKE
    assert "android-apks = " in FLAKE
    # Hydra on source-build has no aarch64 builder; a silently queued
    # aarch64 fleet would be unbuilt noise forever.
    assert "aarch64" not in FLAKE.split("hydraJobs = {", 1)[1].split("};", 1)[0]


def test_root_flake_builds_the_signed_apk_fleet_as_a_derivation():
    assert "zara-android-apks = " in FLAKE
    # The derivation consumes the release signing keystore from a host
    # secret path; the keystore itself must never enter the flake or the
    # store. One key signs both fleets (#639).
    assert 'ZARA_ANDROID_RELEASE_KEYSTORE = "/var/lib/zara-android/zara-android-release.keystore"' in FLAKE
    assert "ZARA_ANDROID_DEBUG_KEYSTORE" not in FLAKE
    assert "__noChroot = true;" in FLAKE
    # The dist layout + signer verification live in the assembly script the
    # derivation runs after the gate.
    assert "scripts/build-android-apks.sh" in FLAKE
    assert "bash scripts/test-android.sh" in FLAKE


def test_android_gate_runs_fixtures_without_nested_nix_when_asked():
    # Hydra builds cannot nest ``nix develop``; the gate must accept a
    # caller-provided interpreter and keep the devshell default.
    assert "ZARA_ANDROID_PYTHON" in GATE
    assert "nix develop" in GATE
    for fixture in (
        "stock_zara_server_fixture.py",
        "remote_recovery_fixture.py",
    ):
        call_site = GATE.split(fixture, 1)[0]
        assert "ZARA_ANDROID_PYTHON" in call_site or "run_fixture_python" in call_site, fixture


def test_android_and_root_flakes_pin_the_same_trealla_revision():
    android_rev = "treallaRevision = " + ANDROID_FLAKE.split("treallaRevision = ", 1)[1].split(";", 1)[0]
    root_rev = "treallaRevision = " + FLAKE.split("treallaRevision = ", 1)[1].split(";", 1)[0]
    assert android_rev == root_rev, "trealla pin drifted between android and root flakes"


def test_release_workflow_mints_releases_and_promotes_the_release_branch():
    workflow = RELEASE.read_text()
    # Version-context validation stays the authority for publication.
    assert "scripts/version-context.py" in workflow
    # Forgejo act runners have no gh CLI; minting calls the Forgejo API.
    assert 'repos/${GITHUB_REPOSITORY}/releases"' in workflow
    assert "Release tag refused: current source is not promoted to release.target" in workflow
    # The hydra release jobset follows refs/heads/release; CI promotes it to
    # the exact release commit so only new release versions are built.
    assert "refs/heads/release" in workflow
    assert "promote" in workflow
    # CI no longer compiles Android APKs; the hydra zara-release jobset and
    # the mirror publisher own the artifacts.
    assert "assembleDebug" not in workflow
    assert "nix develop ./android -c bash scripts/test-android" not in workflow


def test_android_latest_workflow_is_retired():
    assert not (WORKFLOWS / "android-latest.yml").exists(), (
        "android-latest.yml moved to the hydra master jobset + mirror publisher"
    )


def test_no_workflow_builds_apks_anymore():
    exempt = {
        # nightly keeps its diagnostic debug-APK evidence battery.
        "nightly.yml",
        # org-android-ui.yml builds one org APK for on-device UI
        # acceptance instrumentation; it is not a distribution channel.
        "org-android-ui.yml",
    }
    for path in WORKFLOWS.glob("*.yml"):
        if path.name in exempt:
            continue
        text = path.read_text()
        assert "assembleDebug" not in text, f"{path.name} still builds APKs"
        assert "ZARA_ANDROID_DEBUG_KEYSTORE_B64" not in text, f"{path.name} still consumes the retired signing secret"


def test_hydra_distribution_is_documented():
    wiki = (ROOT / "wiki" / "hydra-package-mirror.org").read_text()
    for channel in ("pkgs.starintel.actor", "zara.starintel.actor", "F-Droid", "android-latest"):
        assert channel in wiki, f"wiki must document the {channel} distribution channel"
    changelog = (ROOT / "CHANGELOG.md").read_text()
    assert "hydra" in changelog.lower(), "CHANGELOG must carry the hydra distribution change"


def test_mirror_edge_consistency_is_documented():
    wiki = (ROOT / "wiki" / "hydra-package-mirror.org").read_text()
    section = " ".join(wiki.split("* Edge consistency", 1)[1].split("\n*", 1)[0].split())
    assert "no-cache" in section
    assert "revalidat" in section
    assert "Last-Modified" in section
    assert "fails its unit" in section
    assert "APK bodies are not probed" in section
    assert "mtime 1" in section
    assert "starintel-labs/starintel-infra" in section
    assert "rewrites the client header to the zone's Browser Cache TTL" in section
    assert "Cache-Control: max-age=14400" in section
    assert "set to Respect Existing Headers" in section
