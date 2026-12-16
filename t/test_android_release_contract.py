from pathlib import Path
import re


ROOT = Path(__file__).resolve().parents[1]


def test_ci_names_phone_apk_artifact_with_exact_source_sha():
    # The Android gate (and its artifacts) live in nightly.yml since the
    # tiering change; the exact-source-sha provenance contract is unchanged.
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()

    assert "zara-android-debug-${{ github.event.pull_request.head.sha || github.sha }}" in workflow
    assert "zara-android-debug-${SOURCE_SHA}.apk" in workflow
    assert "source_sha=${SOURCE_SHA}" in workflow


def test_android_release_candidate_apk_uploads_require_green_gate():
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()
    android_job = workflow.split("\n  android:\n", 1)[1]

    for upload_name in (
        "Upload exact-SHA phone debug APK",
        "Upload Code Editor debug APK",
        "Upload LLM Serve debug APK",
        "Upload Wear debug APK",
    ):
        step = android_job.split(f"      - name: {upload_name}\n", 1)[1].split("\n      - name:", 1)[0]
        assert "if: success()" in step
        assert "if: always()" not in step


def test_each_master_push_builds_and_rolls_direct_latest_apks():
    # The rolling android-latest channel moved to the StarIntel Hydra master
    # jobset plus the pkgs.starintel.actor mirror publisher: CI no longer
    # builds the fleet APKs on every master push. The workflow must be gone.
    assert not (ROOT / ".github/workflows/android-latest.yml").exists()


def test_release_manifest_contract_delegates_assets_to_the_mirror_publisher():
    workflow = (ROOT / ".github/workflows/release.yml").read_text()

    # CI mints the immutable expectation manifest the mirror publisher
    # verifies against the hydra zara-release build.
    assert "zara-android-${VERSION}.apk" in workflow
    assert "code_editor_apk=zara-code-editor-${VERSION}.apk" in workflow
    assert "llm_serve_apk=zara-llm-serve-${VERSION}.apk" in workflow
    assert 'extra_modules=("termux-bridge" "wear" "wear-voice")' in workflow
    assert "source_sha=${GITHUB_SHA}" in workflow
    assert "version_name=${VERSION}" in workflow
    assert "version_code=${VERSION_CODE}" in workflow
    assert "channel=versioned" in workflow
    # CI builds no APKs: no gradle, no keystore secret, no android gate.
    assert "assembleDebug" not in workflow
    assert "ZARA_ANDROID_DEBUG_KEYSTORE_B64" not in workflow
    assert "scripts/test-android" not in workflow


def test_repo_documents_the_semver_release_skill():
    agents = (ROOT / "AGENTS.md").read_text()
    skill = (ROOT / "skills/zara-android-release/SKILL.md").read_text()

    assert "$zara-android-release" in agents
    assert "exact candidate SHA" in skill
    assert "versionCode" in skill
    assert "Never move or overwrite a release tag" in skill
    assert "android-latest" in skill
    assert "zara.starintel.actor mirror" in skill


def test_code_editor_rolling_build_signs_with_the_release_key():
    build = (ROOT / "android/code-editor/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE")' in build
    assert 'signingConfigs' in build
    assert "androiddebugkey" not in build
    assert "ZARA_ANDROID_DEBUG_KEYSTORE" not in build


def test_android_gate_validates_code_editor_apk_structure_and_signature():
    gate = (ROOT / "scripts/test-android.sh").read_text()

    assert 'check-android-apk-installable.sh" "$code_apk" "ai.zara.code.editor${suffix}"' in gate


def test_ci_installs_and_launches_code_editor_on_emulator():
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()
    smoke = (ROOT / "scripts/test-android-emulator-install.sh").read_text()

    assert 'bash scripts/test-android-emulator-install.sh "emulator-5554" "$SOURCE_SHA"' in workflow
    assert 'adb -s "$serial" install -r "$code_apk"' in smoke
    assert 'cmd package path ai.zara.code.editor' in smoke
    assert 'am start -W -n ai.zara.code.editor/.MainActivity' in smoke
    assert 'pidof ai.zara.code.editor' in smoke


def test_android_latest_reports_build_failures_to_issue_383():
    # android-latest.yml was retired with the hydra handover; its issue-383
    # reporting contract is gone with the workflow it lived in.
    assert not (ROOT / ".github/workflows/android-latest.yml").exists()


def test_android_latest_caps_gradle_memory_like_the_proven_gate():
    # Run 479's ceilings dump measured the android job container at a
    # hard 2 GiB cgroup (memory.max 2147483648) with memory.peak at the
    # wall — a 1536m daemon plus workers alone crossed it during Kotlin
    # compilation (runs 444/454/461/474/479). Gradle sizing is now owned
    # per-phase by the gate script against that measured budget: 768m
    # compile-only and app-family assembly, org fleet split 4+4 plus
    # wear and llm-serve assembly at 512m, every assemble daemon on
    # SerialGC heap-shrink ratios, 768m fixture-free tests, 512m per
    # interop phase with a single live fixture, one test JVM at a
    # time. Run 572 proved the exported daemon heap reaches gradle yet
    # the wall still killed the daemon at the first Kotlin compile, so
    # Kotlin compiles in-process via gradle.properties (a GRADLE_OPTS
    # -D never reaches the Kotlin plugin and the unbounded compile
    # daemon it defaulted to was the real consumer). Runs 635/638
    # (#383) then died at :llm-serve:packageDebug with the peak 1.2 MB
    # over the wall: a cold runner's single-invocation assemble phase
    # touches the ceiling (measured 2147495936 in a local MemoryMax=2G
    # repro of the honest gate flow), no heap cap fixes it (768m and
    # 1g both die at the wall), so the fleet is split into per-fleet
    # single-use assemble daemons, and the silent gradle.properties
    # fallback can no longer exceed the 768m ceiling (run 511's
    # quoting regression fell back to -Xmx2g that way).
    gate = (ROOT / "scripts/test-android.sh").read_text()
    properties = (ROOT / "android/gradle.properties").read_text()

    assert "kotlin.compiler.execution.strategy=in-process" in properties
    assert not re.search(r"^kotlin\.daemon\.jvmargs", properties, re.M)
    assert not re.search(r'^export GRADLE_OPTS="[^"]*kotlin', gate, re.M)

    assert 'export GRADLE_OPTS="-Dorg.gradle.jvmargs=\'-Xmx768m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30\' -Dorg.gradle.workers.max=1' in gate
    # Six canonical phases plus the hydra-only channel fleets (rage/566):
    # five release-fleet and five rolling-fleet phases at the 512m sizing.
    assert gate.count('export GRADLE_OPTS="-Dorg.gradle.jvmargs=\'-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30\' -Dorg.gradle.workers.max=1') == 16
    assert gate.count("-Dorg.gradle.workers.max=2") == 0

    # Every assemble task ships in a per-fleet invocation: the phone
    # app, then code+termux, then the org fleet in two halves, then
    # wear, then llm-serve debug, then its adversary probe — each in a
    # gradle invocation of its own — followed by the release fleet and
    # the suffixed rolling fleet in the same per-fleet order.
    app_pos = gate.index(":app:assembleDebug")
    code_termux_pos = gate.index(":code-editor:assembleDebug")
    org_pos = gate.index(":org-app:assembleDebug")
    org_b_pos = gate.index(":org-timer:assembleDebug")
    wear_pos = gate.index(":wear-app:assembleDebug")
    llm_pos = gate.index(":llm-serve:assembleDebug")
    assert app_pos < code_termux_pos < org_pos < org_b_pos < wear_pos < llm_pos
    release_pos = gate.index(":app:assembleRelease")
    release_code_pos = gate.index(":code-editor:assembleRelease")
    release_org_pos = gate.index(":org-app:assembleRelease")
    release_org_b_pos = gate.index(":org-timer:assembleRelease")
    release_wear_pos = gate.index(":wear-app:assembleRelease")
    release_llm_pos = gate.index(":llm-serve:assembleRelease")
    assert llm_pos < release_pos < release_code_pos < release_org_pos < release_org_b_pos < release_wear_pos < release_llm_pos
    rolling_pos = gate.index(":app:assembleDebug", release_llm_pos)
    rolling_code_pos = gate.index(":code-editor:assembleDebug", release_llm_pos)
    rolling_org_pos = gate.index(":org-app:assembleDebug", release_llm_pos)
    rolling_org_b_pos = gate.index(":org-timer:assembleDebug", release_llm_pos)
    rolling_wear_pos = gate.index(":wear-app:assembleDebug", release_llm_pos)
    rolling_llm_pos = gate.index(":llm-serve:assembleDebug", release_llm_pos)
    assert release_llm_pos < rolling_pos < rolling_code_pos < rolling_org_pos < rolling_org_b_pos < rolling_wear_pos < rolling_llm_pos
    invocations_before = [
        gate[:pos].count("if ! gradle --no-daemon \\")
        + gate[:pos].count("if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \\")
        for pos in (app_pos, code_termux_pos, org_pos, org_b_pos, wear_pos, llm_pos)
    ]
    assert invocations_before == [2, 3, 4, 5, 6, 7]
    release_invocations_before = [
        gate[:pos].count("if ! gradle --no-daemon \\")
        + gate[:pos].count("if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \\")
        for pos in (release_pos, release_code_pos, release_org_pos, release_org_b_pos, release_wear_pos, release_llm_pos)
    ]
    assert release_invocations_before == [12, 13, 14, 15, 16, 17]
    rolling_invocations_before = [
        gate[:pos].count("if ! gradle --no-daemon \\")
        + gate[:pos].count("if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \\")
        for pos in (rolling_pos, rolling_code_pos, rolling_org_pos, rolling_org_b_pos, rolling_wear_pos, rolling_llm_pos)
    ]
    assert rolling_invocations_before == [18, 19, 20, 21, 22, 23]

    # The silent gradle.properties fallback stays at the proven-safe
    # ceiling.
    assert re.search(r"^org\.gradle\.jvmargs=-Xmx1g(?:\s|$)", properties, re.M)

    # The hydra handover: no workflow builds APKs anymore, so no
    # workflow may re-impose a global heap either; gradle sizing lives
    # in the gate script alone.
    release = (ROOT / ".github/workflows/release.yml").read_text()
    assert "GRADLE_OPTS" not in release, "CI no longer builds APKs; gradle sizing lives in the gate script"


def test_release_workflow_does_not_depend_on_the_gh_cli():
    # Live-observed on Forgejo (run 17548): the act runner has no `gh`
    # binary, so a `gh release create` mint fails after validation with
    # exit 127. All release minting must go through the Forgejo API.
    workflow = (ROOT / ".github/workflows/release.yml").read_text()
    assert not re.search(r"\bgh\s+(release|api)\b", workflow), (
        "release workflow must not shell out to the gh CLI (absent on Forgejo act runners)"
    )
    assert 'api_base="${api_base%/api/v1}/api/v1"' in workflow and "repos/${GITHUB_REPOSITORY}" in workflow, (
        "release minting must call the Forgejo API directly"
    )


def test_llm_serve_release_uses_the_release_signing_identity():
    build = (ROOT / "android/llm-serve/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE")' in build
    assert 'applicationId = "ai.zara.llmserve" + fleetIdSuffix' in build
    assert 'signingConfigs' in build
    assert "ZARA_ANDROID_DEBUG_KEYSTORE" not in build
    assert "androiddebugkey" not in build


def test_android_gate_validates_llm_serve_apk_structure():
    gate = (ROOT / "scripts/test-android.sh").read_text()

    assert ':llm-serve:testDebugUnitTest' in gate
    assert ':llm-serve:assembleDebug' in gate
    assert 'check-android-apk-installable.sh" "$llm_serve_apk" "ai.zara.llmserve${suffix}"' in gate


def test_android_latest_verifies_llm_serve_stable_signer_before_publish():
    # The pre-publish signer verification now lives in the android gate's
    # signature-boundary evidence and in the dist assembly script's
    # fixed-digest check — not in a workflow.
    gate = (ROOT / "scripts/test-android.sh").read_text()
    assert "llm_serve_signer" in gate
    dist = (ROOT / "scripts/build-android-apks.sh").read_text()
    signer_check = (ROOT / "scripts/check-android-apk-signer.sh").read_text()
    # Operator decision 2026-12-16 (#639): ONE key — the release digest is
    # the only pin; the retired debug digest must not come back.
    update_key = "154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8"
    retired = "4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9"
    assert update_key in dist, "dist assembly must pin the release signer digest"
    assert update_key in signer_check, "signer checker must pin the release digest"
    assert retired not in dist and retired not in signer_check
    # The lost pre-mint GitHub-era key must never come back as the pin.
    for text, name in ((dist, "build-android-apks.sh"), (signer_check, "check-android-apk-signer.sh")):
        assert 'expected_cert="a4d8d02c' not in text and 'signer" != "a4d8d02c' not in text, name


def test_wear_voice_rolling_build_signs_with_the_release_key():
    build = (ROOT / "android/wear-voice/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE")' in build
    assert 'signingConfigs' in build
    assert 'create("release")' in build
    assert 'require(keyFile.isFile)' in build
    assert 'storeFile = keyFile' in build
    assert "getByName(\"debug\")" not in build
    assert "androiddebugkey" not in build
