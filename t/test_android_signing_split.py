"""Contract for the fleet signing identity (Forgejo #639; supersedes the
#566 debug-key split by operator decision 2026-12-16).

One distribution identity, enforced end to end:

- the dedicated long-lived release keystore signs BOTH build types: the
  release fleet (stable channel, F-Droid repository, Forgejo v* release
  pages; canonical application ids, label "Zara") and the rolling
  android-latest debug fleet (``.debug`` suffixed application ids, label
  "Zara Debug") so the operator's devices update in place and the
  rolling fleet installs side-by-side under the same signer.
- Keystore-less environments (CI/PR evidence) keep building: the debug
  build type binds the release config only when the release keystore is
  provisioned, else it falls back to the plugin default.
- The retired debug keystore (4dd2af2a...) must not come back as wiring
  or a pin. The lost pre-mint GitHub-era key (a4d8d02c...) is lost and
  must never come back as a pin either.

Neither keystore enters git or the Nix store; CI builds no APKs and must
keep working without either key.
"""

from __future__ import annotations

import pathlib
import re

ROOT = pathlib.Path(__file__).resolve().parents[1]
ANDROID = ROOT / "android"

RELEASE_CERT = "154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8"
RETIRED_DEBUG_CERT = "4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9"

APP_MODULES = {
    "app": "ai.zara.app",
    "code-editor": "ai.zara.code.editor",
    "llm-serve": "ai.zara.llmserve",
    "termux-bridge": "ai.zara.termux.bridge",
    "wear-app": "ai.zara.app",
    "wear-voice": "ai.zara.wear.voice",
    "org-app": "ai.zara.org.app",
    "org-editor": "ai.zara.org.editor",
    "org-todo": "ai.zara.org.todo",
    "org-reminder": "ai.zara.org.reminder",
    "org-timer": "ai.zara.org.timer",
    "org-roam": "ai.zara.org.roam",
    "org-graph": "ai.zara.org.graph",
    "org-home": "ai.zara.org.home",
}

FLEET_SUFFIX_BLOCK = (
    'val fleetIdSuffix = (providers.gradleProperty("zaraFleetIdSuffix").orNull '
    "?: providers.environmentVariable(\"ZARA_FLEET_ID_SUFFIX\").orNull).orEmpty"
)


def gradle(module: str) -> str:
    return (ANDROID / module / "build.gradle.kts").read_text()


def manifest(module: str) -> str:
    return (ANDROID / module / "src/main/AndroidManifest.xml").read_text()


# --- slice 1: release signing identity ----------------------------------------


def test_every_app_module_signs_release_with_the_dedicated_release_keystore() -> None:
    for module in APP_MODULES:
        build = gradle(module)
        assert 'providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE")' in build, module
        assert (
            'providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE_PASSWORD")' in build
        ), module
        signing_block = build.split("signingConfigs {", 1)[1]
        assert 'create("release")' in signing_block, module
        assert "signingConfig = signingConfigs.getByName(\"release\")" in build, module
        assert 'keyAlias = "zara-release"' in build, module


def test_release_keystore_absence_keeps_local_and_ci_builds_working() -> None:
    # The release signing config is created only when the keystore env var is
    # present, so the keystore-less CI/PR evidence path never breaks; the
    # dist assembly below fails closed instead.
    for module in APP_MODULES:
        build = gradle(module)
        assert "if (releaseSigningKeystore != null)" in build, module


def test_debug_fleet_signs_with_the_release_keystore_when_provisioned() -> None:
    # Operator decision 2026-12-16 (#639): ONE key signs every fleet. The
    # debug build type binds the release signing config only when the
    # release keystore is provisioned; keystore-less CI falls back to the
    # plugin default so the evidence battery keeps working.
    for module in APP_MODULES:
        build = gradle(module)
        signing_block = build.split("buildTypes {", 1)[1]
        assert "debug {" in signing_block, module
        assert 'signingConfig = signingConfigs.getByName("release")' in signing_block, module
        # The retired debug keystore wiring is gone from every module.
        assert "debugSigningKeystore" not in build, module


def test_signer_checker_pins_the_release_certificate_for_both_channels() -> None:
    checker = (ROOT / "scripts/check-android-apk-signer.sh").read_text()
    assert RELEASE_CERT in checker
    assert RETIRED_DEBUG_CERT not in checker
    # The lost pre-mint key may be named in prose but must never be a pin.
    assert 'expected_cert="a4d8d02c' not in checker
    assert 'signer" != "a4d8d02c' not in checker
    # The channel decides the pin (release and debug share the release key
    # since #639); an unknown channel must abort.
    for token in ("release|debug)", "*)"):
        assert token in checker


def test_dist_script_lays_out_release_and_rolling_with_the_shared_pin() -> None:
    dist = (ROOT / "scripts/build-android-apks.sh").read_text()
    assert "dist/release" in dist
    assert "dist/rolling" in dist
    assert RELEASE_CERT in dist
    assert RETIRED_DEBUG_CERT not in dist
    assert 'release_cert="a4d8d02c' not in dist
    assert 'debug_cert="a4d8d02c' not in dist
    assert "signer_release=" in dist and "signer_rolling=" in dist
    assert "rolling_assets=" in dist
    # Rolling assets rename <name>-<version>.apk to <name>-latest.apk.
    assert "-latest.apk" in dist


def test_flake_derivation_provisions_only_the_release_keystore() -> None:
    flake = (ROOT / "flake.nix").read_text()
    assert 'ZARA_ANDROID_DEBUG_KEYSTORE = "/var/lib/zara-android/zara-android-debug.keystore"' not in flake
    assert 'ZARA_ANDROID_RELEASE_KEYSTORE = "/var/lib/zara-android/zara-android-release.keystore"' in flake
    assert "/var/lib/zara-android/zara-android-release.env" in flake


def test_fleet_suffix_applies_only_to_the_rolling_fleet_and_dist() -> None:
    # Regression (2026-12-13, hydra eval 193): exporting ZARA_FLEET_ID_SUFFIX
    # derivation-wide suffixed the RELEASE fleet too (defaultConfig applies
    # it to every build type), so the stable/F-Droid APKs failed their
    # canonical-id verification. The suffix must reach exactly the rolling
    # debug builds (test-android.sh exports it in the rolling block) and the
    # dist assembly, never the release builds.
    flake = (ROOT / "flake.nix").read_text()
    assert 'ZARA_FLEET_ID_SUFFIX = ".debug";' not in flake
    assert "ZARA_FLEET_ID_SUFFIX=.debug DIST_OUT=$out bash scripts/build-android-apks.sh" in flake


# --- slice 2: fleet identity ---------------------------------------------------


def test_every_app_module_reads_the_fleet_suffix_and_applies_it_to_the_application_id() -> None:
    for module, application_id in APP_MODULES.items():
        build = gradle(module)
        assert 'providers.gradleProperty("zaraFleetIdSuffix")' in build, module
        assert (
            f'applicationId = "{application_id}" + fleetIdSuffix' in build
        ), module


def test_debug_fleet_carries_the_zara_debug_label_and_canonical_fleet_stays_zara() -> None:
    for module in APP_MODULES:
        build = gradle(module)
        assert 'manifestPlaceholders["zaraApplicationLabel"]' in build, module
        # Every fleet app's debug label is its canonical label + " Debug".
        assert "fleetIdSuffix.isEmpty()" in build, module
        assert 'Debug"' in build, module
        application = manifest(module)
        assert 'android:label="${zaraApplicationLabel}"' in application, module
    assert '"Zara Debug"' in gradle("app")
    assert '"Zara Debug"' in gradle("wear-app")


def test_local_ai_permission_is_fleet_suffixed_not_shared() -> None:
    # Two packages declaring one custom permission name collide (first
    # installer wins), so each fleet declares its own permission derived
    # from its phone application id.
    phone = gradle("app")
    assert 'manifestPlaceholders["zaraLocalAiPermission"]' in phone
    assert "permission.LOCAL_AI" in phone
    app_manifest = manifest("app")
    assert "<permission" in app_manifest
    assert 'android:name="${zaraLocalAiPermission}"' in app_manifest
    assert 'android:permission="${zaraLocalAiPermission}"' in app_manifest
    assert 'android:name="${zaraLocalAiPermission}" />' in app_manifest
    llm = manifest("llm-serve")
    assert '<uses-permission android:name="${zaraLocalAiPermission}" />' in llm

def test_android_gate_expects_the_suffixed_local_ai_permission() -> None:
    # The gate reads real aapt2 output, so under ZARA_FLEET_ID_SUFFIX=.debug
    # the served permission name is ai.zara.app.debug.permission.LOCAL_AI.
    gate = (ROOT / "scripts/test-android.sh").read_text()
    assert 'grep -Fq "ai.zara.app${suffix}.permission.LOCAL_AI" <<<"$llm_serve_permissions"' in gate
    assert 'grep -Fq "ai.zara.app${suffix}.permission.LOCAL_AI" <<<"$adversary_permissions"' in gate


def test_fleet_identity_constants_are_generated_and_consumed() -> None:
    app_build = gradle("app")
    assert "GenerateFleetIdentity" in app_build
    assert "ai.zara.fleet" in app_build
    protocol = (
        ANDROID
        / "app/src/main/java/ai/zara/app/localai/LocalAiRemoteProtocol.kt"
    ).read_text()
    assert "FleetIdentity.PHONE_APPLICATION_ID" in protocol
    assert 'const val HOST_PACKAGE = "ai.zara.app"' not in protocol
    assert "FleetIdentity.LOCAL_AI_PERMISSION" in protocol
    assert 'const val PERMISSION = "ai.zara.app.permission.LOCAL_AI"' not in protocol
    activity = (
        ANDROID / "app/src/main/java/ai/zara/app/MainActivity.kt"
    ).read_text()
    assert "FleetIdentity.COMPANION_APPLICATION_ID" in activity
    assert 'LOCAL_COMPANION_PACKAGE = "ai.zara.llmserve"' not in activity


def test_org_home_authority_is_fleet_derived() -> None:
    org_storage_build = (ANDROID / "org-storage/build.gradle.kts").read_text()
    assert "GenerateFleetIdentity" in org_storage_build
    org_home = (
        ANDROID / "org-storage/src/main/java/ai/zara/org/storage/OrgHome.kt"
    ).read_text()
    assert "FleetIdentity.ORG_HOME_AUTHORITY" in org_home
    assert 'const val AUTHORITY = "ai.zara.org.sync.home"' not in org_home
    assert "FleetIdentity.ORG_HOME_PERMISSION" in org_home
    for module in ("org-app", "org-editor", "org-todo", "org-reminder",
                   "org-timer", "org-roam", "org-graph", "org-home"):
        mf = manifest(module)
        assert 'android:authorities="${zaraOrgHomeAuthority}"' in mf, module
        assert 'android:name="${zaraOrgHomePermission}"' in mf, module


def test_watch_installer_selects_the_channel_matching_the_running_variant() -> None:
    repo = (
        ANDROID / "app/src/main/java/ai/zara/app/watch/WearApkRepository.kt"
    ).read_text()
    assert "FleetIdentity.IS_DEBUG_FLEET" in repo
    assert "zara.starintel.actor" in repo
    assert "apk/stable/current.manifest.txt" in repo
    assert "apk/latest/zara-wear-latest.apk" in repo
    assert "github.com/lost-rob0t" not in repo


# --- slice 3: updater channels --------------------------------------------------


def test_updater_reads_forgejo_releases_and_the_hub_rolling_manifest() -> None:
    manager = (
        ANDROID / "app/src/main/java/ai/zara/app/update/AndroidUpdateManager.kt"
    ).read_text()
    assert "git.starintel.actor/api/v1/repos/nsaspy/zara/releases" in manager
    assert "https://zara.starintel.actor/apk/latest/zara-latest.manifest.txt" in manager
    assert "api.github.com" not in manager
    assert "github.com" not in manager


def test_update_security_trusts_exactly_the_starintel_hosts() -> None:
    security = (
        ANDROID / "app/src/main/java/ai/zara/app/update/UpdateSecurity.kt"
    ).read_text()
    hosts = security.split("trustedUpdateHosts", 1)[1].split(")", 1)[0]
    assert "git.starintel.actor" in hosts
    assert "zara.starintel.actor" in hosts
    assert "github" not in hosts


def test_update_catalog_parses_the_publisher_aggregate_rolling_manifest() -> None:
    catalog = (
        ANDROID / "app/src/main/java/ai/zara/app/update/UpdateCatalog.kt"
    ).read_text()
    # The hub aggregate manifest carries assets= and no phone_sha256; the
    # rolling candidate resolves the phone APK from assets and its checksum
    # from the adjacent .sha256 sidecar.
    assert 'getValue("assets")' in catalog
    assert "phone_sha256" not in catalog
    assert "sha256Reader" in catalog
    assert "zara-latest.apk.sha256" in catalog


def test_updater_offers_only_channels_the_running_variant_can_install() -> None:
    manager = (
        ANDROID / "app/src/main/java/ai/zara/app/update/AndroidUpdateManager.kt"
    ).read_text()
    assert "FleetIdentity.IS_DEBUG_FLEET" in manager
    # A debug-fleet app must never select the versioned channel and vice versa.
    assert "installableChannels" in manager or "visibleChannels" in manager


def test_version_context_is_promoted_to_053() -> None:
    properties = (ROOT / "version.properties").read_text()
    values = dict(
        line.split("=", 1)
        for line in properties.splitlines()
        if "=" in line and not line.startswith("#")
    )
    assert values["zara.version"] == "0.5.3"
    assert values["android.versionCode"] == "11"
    assert values["release.target"] == "0.5.3"
    assert values["release.targetAndroidVersionCode"] == "11"
